//! The `__lucash_declare` builtin.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions, ShellVariable,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
    env::EnvironmentScope,
};

use lucash_syntax::expression::Expression;

use crate::{
    conversion::{describe, from_text},
    place::{Place, fail},
    shell_run::{Evaluated, evaluate_in_shell},
    tags::Tag,
    type_check::accepts,
    value::Value,
};

const USAGE: &str = "usage: __lucash_declare KIND NAME TYPE EXPRESSION FILE LINE";

/// Declares a variable from a `const` or `var` declaration.
pub struct Declare {
    kind: String,
    name: String,
    type_text: String,
    expression: String,
    file: String,
    line: String,
}

impl ParseArgs for Declare {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: declares a lucash const or var"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [kind, name, type_text, expression, file, line] =
            <[String; 6]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            kind,
            name,
            type_text,
            expression,
            file,
            line,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Declare {
    type Error = brush_core::Error;

    async fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        let declare = match crate::type_alias::declared_text(context.shell, &self.type_text) {
            Ok(type_text) => Self { type_text, ..self },
            Err(message) => return fail(&context, &self.place(), &message),
        };
        let expression = match declare.parsed() {
            Ok(expression) => expression,
            Err(message) => return fail(&context, &declare.place(), &message),
        };
        let checked = match evaluate_in_shell(&mut context, &expression).await? {
            Evaluated::Value(value) => declare.checked(&expression, value),
            Evaluated::Failed(message) => Err(message),
            Evaluated::Stopped(result) => return Ok(result),
        };
        match checked {
            Ok(value) => declare.store(&mut context, &value),
            Err(message) => fail(&context, &declare.place(), &message),
        }
    }
}

impl Declare {
    fn place(&self) -> Place<'_> {
        Place {
            file: &self.file,
            line: &self.line,
        }
    }

    /// Parses the expression, and the type if the declaration has one, so
    /// that no command runs for a declaration that cannot hold its value.
    fn parsed(&self) -> Result<Expression, String> {
        if !self.type_text.is_empty() {
            lucash_syntax::types::parse(&self.type_text).map_err(|error| error.to_string())?;
        }
        lucash_syntax::expression::parse(&self.expression).map_err(|error| error.to_string())
    }

    /// Returns the value if it has the declared type. Text with an
    /// expansion converts to the type first (section 5.3), but a literal
    /// keeps its kind.
    fn checked(&self, expression: &Expression, value: Value) -> Result<Value, String> {
        let Ok(expected) = lucash_syntax::types::parse(&self.type_text) else {
            return Ok(value);
        };
        let noun = if expected == lucash_syntax::types::Type::Integer {
            expected.noun()
        } else {
            format!("a {}", self.type_text)
        };
        if let (Expression::Template(_), Value::Text(text)) = (expression, &value) {
            return from_text(&expected, text).ok_or_else(|| {
                let reason = describe(&expected, &value);
                format!("`{}` must be {noun}, but {reason}", self.name)
            });
        }
        if accepts(&expected, &value) {
            return Ok(value);
        }
        Err(format!(
            "`{}` must be {noun}, but the value is {}",
            self.name,
            value.kind()
        ))
    }

    /// Returns the type tag of the variable: the declared type, or else the
    /// type of the value.
    fn tag(&self, value: &Value) -> Option<String> {
        if !self.type_text.is_empty() {
            return Some(crate::typed_value::tag(&self.name, &self.type_text));
        }
        crate::inferred::infer(value).map(|type_text| Tag::inferred(&self.name, &type_text))
    }

    fn store<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
        value: &Value,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let mut variable = ShellVariable::new(value.to_shell_value());
        variable.set_lucash_type(self.tag(value));
        if self.kind == "const" {
            variable.set_readonly();
        }
        let scope = if context.shell.in_function() {
            EnvironmentScope::Local
        } else {
            EnvironmentScope::Global
        };
        context
            .shell
            .env_mut()
            .add(self.name.clone(), variable, scope)?;
        Ok(ExecutionResult::new(0))
    }
}
