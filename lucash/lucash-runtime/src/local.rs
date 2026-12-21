//! The `__lucash_local` builtin: binds the parameters of a typed function to
//! local variables. Unlike `local`, it binds a parameter also when a global
//! constant has the same name: a parameter is a variable of the function,
//! and the constant stays as it is outside the function.

use brush_core::parser::ast::{Assignment, AssignmentName, AssignmentValue};
use brush_core::{
    CommandArg, ExecutionContext, ExecutionResult, ShellExtensions, ShellValue, ShellVariable,
    builtins::{
        Builtin, ContentOptions, ContentType, DeclarationRole, Invocation, ParseArgs, UsageError,
    },
    env::EnvironmentScope,
};

/// Binds each parameter of a typed function to its argument.
pub struct Local {
    assignments: Vec<Assignment>,
}

impl ParseArgs for Local {
    const DECLARATION_ROLE: DeclarationRole = DeclarationRole::Utility;

    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: binds the parameters of a typed function"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let assignments = invocation.args().iter().map(|argument| match argument {
            CommandArg::Assignment(assignment) if binds_parameter(assignment) => {
                Ok(assignment.clone())
            }
            CommandArg::Assignment(_) | CommandArg::String(_) => Err(UsageError::new(format!(
                "__lucash_local: {argument}: not a parameter binding"
            ))),
        });
        Ok(Self {
            assignments: assignments.collect::<Result<_, _>>()?,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Local {
    type Error = brush_core::Error;

    fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.bind(&mut context))
    }
}

impl Local {
    fn bind<SE: ShellExtensions>(
        self,
        context: &mut ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        for assignment in self.assignments {
            let value = match assignment.value {
                AssignmentValue::Scalar(word) => ShellValue::String(word.value),
                AssignmentValue::Array(items) => ShellValue::indexed_array_from_strings(
                    items.into_iter().map(|(_, word)| word.value),
                ),
            };
            let name = assignment.name.base_name().to_owned();
            let variable = ShellVariable::new(value);
            context
                .shell
                .env_mut()
                .add(name, variable, EnvironmentScope::Local)?;
        }
        Ok(ExecutionResult::success())
    }
}

/// Returns whether an assignment binds a whole variable to a value, or to a list of values
/// with no keys, as the binding of a parameter does.
fn binds_parameter(assignment: &Assignment) -> bool {
    !assignment.append
        && matches!(assignment.name, AssignmentName::VariableName(_))
        && match &assignment.value {
            AssignmentValue::Scalar(_) => true,
            AssignmentValue::Array(items) => items.iter().all(|(key, _)| key.is_none()),
        }
}
