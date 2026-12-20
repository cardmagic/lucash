//! The `__lucash_type` builtin: it attaches a type to a variable that
//! `local`, `declare`, `typeset`, or `readonly` declared on the same line.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions, ShellValue, ShellVariable,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
    env::ShellEnvironment,
};

use crate::{
    place::{Place, fail},
    type_alias, typed_value,
};

const USAGE: &str = "usage: __lucash_type KIND NAME TYPE FILE LINE [value]";

/// The last word that tells the builtin that the declaration has a value of
/// text, not an array in parentheses.
const VALUE_MARKER: &str = "value";

/// Attaches a type to a variable and checks its value.
pub struct TypeDeclaration {
    kind: String,
    name: String,
    type_text: String,
    file: String,
    line: String,
    text_value: bool,
}

impl ParseArgs for TypeDeclaration {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: attaches a lucash type to a variable"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let mut words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let text_value = words.len() == 6;
        if text_value && words.pop().as_deref() != Some(VALUE_MARKER) {
            return Err(UsageError::new(USAGE));
        }
        let [kind, name, type_text, file, line] =
            <[String; 5]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            kind,
            name,
            type_text,
            file,
            line,
            text_value,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for TypeDeclaration {
    type Error = brush_core::Error;

    fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.attach(&mut context))
    }
}

impl TypeDeclaration {
    fn attach<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let place = Place {
            file: &self.file,
            line: &self.line,
        };
        let type_text = match type_alias::resolve(context.shell, &self.type_text) {
            Ok(resolved) => resolved.to_string(),
            Err(message) => return fail(context, &place, &message),
        };
        let tag = typed_value::tag(&self.name, &type_text);
        if self.text_value {
            keep_assigned_text(context.shell.env_mut(), &self.name)?;
        }
        let Some((scope, variable)) = context.shell.env_mut().get_mut(&self.name) else {
            return Ok(ExecutionResult::new(0));
        };
        if let Err(message) = typed_value::check(&tag, variable.value()) {
            if self.kind != "readonly" {
                context.shell.env_mut().unset(&self.name)?;
            }
            return fail(context, &place, &message);
        }
        let Some(form) = typed_value::converted_form(&type_text, variable.value()) else {
            variable.set_lucash_type(Some(tag));
            return Ok(ExecutionResult::new(0));
        };
        let mut converted = converted_variable(variable, form);
        converted.set_lucash_type(Some(tag));
        context
            .shell
            .env_mut()
            .add(self.name.clone(), converted, scope)?;
        Ok(ExecutionResult::new(0))
    }
}

/// Returns a variable with the converted value and the flags of the old
/// variable.
fn converted_variable(old: &ShellVariable, value: ShellValue) -> ShellVariable {
    let mut variable = ShellVariable::new(value);
    if old.is_exported() {
        variable.export();
    }
    if old.is_readonly() {
        variable.set_readonly();
    }
    variable
}

/// Makes an array variable a text variable with the text of element 0. When
/// a declaration with a value of text runs again on an array, bash assigns
/// the text to element 0, so that element holds the new value.
fn keep_assigned_text(
    environment: &mut ShellEnvironment,
    name: &str,
) -> Result<(), brush_core::Error> {
    let Some((scope, variable)) = environment.get_mut(name) else {
        return Ok(());
    };
    let text = match variable.value() {
        ShellValue::IndexedArray(elements) => elements.get(&0).cloned(),
        ShellValue::AssociativeArray(entries) => entries.get("0").cloned(),
        ShellValue::Unset(_) | ShellValue::String(_) | ShellValue::Dynamic { .. } => return Ok(()),
    };
    let replaced = converted_variable(variable, ShellValue::String(text.unwrap_or_default()));
    environment.add(name, replaced, scope)
}
