//! The `__lucash_type` builtin: it attaches a type to a variable that
//! `local`, `declare`, `typeset`, or `readonly` declared on the same line.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions, ShellValue, ShellVariable,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::{
    place::{Place, fail},
    type_alias, typed_value,
};

const USAGE: &str = "usage: __lucash_type KIND NAME TYPE FILE LINE";

/// Attaches a type to a variable and checks its value.
pub struct TypeDeclaration {
    kind: String,
    name: String,
    type_text: String,
    file: String,
    line: String,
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
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [kind, name, type_text, file, line] =
            <[String; 5]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            kind,
            name,
            type_text,
            file,
            line,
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
