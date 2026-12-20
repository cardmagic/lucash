//! The `__lucash_type` builtin: it attaches a type to a variable that
//! `local`, `declare`, `typeset`, or `readonly` declared on the same line,
//! or it checks and assigns the value that a prefix assignment gives it.

use std::{borrow::Cow, io::Write as _};

use brush_core::{
    ExecutionContext, ExecutionResult, Shell, ShellExtensions, ShellValue, ShellVariable,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
    env::{EnvironmentLookup, EnvironmentScope},
};
use lucash_syntax::VALUE_PREFIX;

use crate::{
    place::{Place, fail},
    type_alias, typed_value,
};

const USAGE: &str = "usage: __lucash_type KIND NAME TYPE FILE LINE [value]";

/// The last word that tells the builtin that a prefix assignment gives the
/// value of the declaration as text.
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
            return self.assign_text(context, &place, &type_text);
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

impl TypeDeclaration {
    /// Checks the value of a declaration from its prefix assignment, and
    /// then assigns the converted value with its type. A value of the wrong
    /// type does not land, so the variable keeps its old value and type. A
    /// variable of the same scope keeps its export, and a readonly one stays
    /// as it is, as with `declare`.
    fn assign_text<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
        place: &Place<'_>,
        type_text: &str,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let tag = typed_value::tag(&self.name, type_text);
        if self.kind == "local" && !context.shell.in_function() {
            writeln!(context.stderr(), "can only be used in a function")?;
            return Ok(ExecutionResult::general_error());
        }
        let (scope, existing) = self.existing(context.shell);
        if existing.as_ref().is_some_and(ShellVariable::is_readonly) {
            writeln!(
                context.stderr(),
                "error: {}: cannot mutate readonly variable",
                self.kind
            )?;
            return Ok(ExecutionResult::general_error());
        }
        let value = self.prefix_value(context.shell);
        if let Err(message) = typed_value::check(&tag, &value) {
            return fail(context, place, &message);
        }
        let form = typed_value::converted_form(type_text, &value).unwrap_or(value);
        let mut variable = match existing {
            Some(old) => converted_variable(&old, form),
            None => ShellVariable::new(form),
        };
        variable.set_lucash_type(Some(tag));
        context
            .shell
            .env_mut()
            .add(self.name.clone(), variable, scope)?;
        Ok(ExecutionResult::new(0))
    }
}

impl TypeDeclaration {
    /// Returns the scope of the declaration, and the variable with the name
    /// that this scope holds already.
    fn existing<SE: ShellExtensions>(
        &self,
        shell: &Shell<SE>,
    ) -> (EnvironmentScope, Option<ShellVariable>) {
        let (scope, lookup) = if shell.in_function() {
            (
                EnvironmentScope::Local,
                EnvironmentLookup::OnlyInCurrent(EnvironmentScope::Local),
            )
        } else {
            (EnvironmentScope::Global, EnvironmentLookup::OnlyInGlobal)
        };
        let existing = shell.env().get_using_policy(&self.name, lookup).cloned();
        (scope, existing)
    }

    /// Returns the value that the prefix assignment of the declaration gives.
    fn prefix_value<SE: ShellExtensions>(&self, shell: &Shell<SE>) -> ShellValue {
        let source = format!("{VALUE_PREFIX}{}", self.name);
        ShellValue::String(
            shell
                .env_str(&source)
                .map(Cow::into_owned)
                .unwrap_or_default(),
        )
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
