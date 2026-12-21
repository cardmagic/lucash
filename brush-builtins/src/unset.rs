use std::borrow::Cow;
use std::io::Write;

use brush_core::{ExecutionResult, Shell, builtins};
use brush_parser::word::Parameter;

/// Unset a variable.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct UnsetCommand {
    #[arg(flatten)]
    name_interpretation: UnsetNameInterpretation,

    /// Names of variables to unset.
    #[arg(positional)]
    names: Vec<String>,
}

// Only `-f` with `-v` is rejected, and at execution time: `-n` combines with either.
#[derive(winnow_args::Args)]
pub(crate) struct UnsetNameInterpretation {
    /// Treat each name as a shell function.
    #[arg(short = 'f')]
    shell_functions: bool,

    /// Treat each name as a shell variable.
    #[arg(short = 'v')]
    shell_variables: bool,

    /// Treat each name as a name reference.
    #[arg(short = 'n')]
    name_references: bool,
}

impl UnsetNameInterpretation {
    pub const fn unspecified(&self) -> bool {
        !self.shell_functions && !self.shell_variables && !self.name_references
    }
}

brush_winnow_args_adapter::impl_parse_args!(UnsetCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for UnsetCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        if self.name_interpretation.shell_functions && self.name_interpretation.shell_variables {
            writeln!(
                context.stderr(),
                "{}: cannot simultaneously unset a function and a variable",
                context.command_name
            )?;
            return Ok(ExecutionResult::general_error());
        }

        let unspecified = self.name_interpretation.unspecified();
        let mut failure = None;
        let mut result = ExecutionResult::success();

        #[expect(clippy::needless_continue)]
        for name in &self.names {
            if unspecified
                || self.name_interpretation.shell_variables
                || self.name_interpretation.name_references
            {
                // Try to parse the name as a parameter. If we can't, don't bail; it may not be a
                // valid variable name/parameter but could still be a function name.
                let parsed =
                    brush_parser::word::parse_parameter(name, &context.shell.parser_options());
                // Like bash, `unset -v` reports a name that is not a variable's.
                if self.name_interpretation.shell_variables
                    && matches!(
                        parsed,
                        Err(_) | Ok(Parameter::Positional(_) | Parameter::Special(_))
                    )
                {
                    if context.shell.options().posix_mode {
                        return Err(brush_core::ErrorKind::NotValidIdentifier(name.clone()).into());
                    }
                    writeln!(
                        context.stderr(),
                        "{}: `{name}': not a valid identifier",
                        context.command_name
                    )?;
                    result = ExecutionResult::general_error();
                    continue;
                }
                if let Ok(parameter) = parsed {
                    let result = match parameter {
                        brush_parser::word::Parameter::Positional(_) => continue,
                        brush_parser::word::Parameter::Special(_) => continue,
                        // Like bash, the variables of the call stack can't be unset.
                        Parameter::Named(name)
                            if matches!(
                                name.as_str(),
                                "BASH_ARGC" | "BASH_ARGV" | "BASH_LINENO" | "BASH_SOURCE"
                            ) =>
                        {
                            let command = &context.command_name;
                            writeln!(context.stderr(), "{command}: {name}: cannot unset")?;
                            result = ExecutionResult::general_error();
                            continue;
                        }
                        brush_parser::word::Parameter::Named(name)
                            if self.name_interpretation.name_references =>
                        {
                            unset_nameref(context.shell, name.as_str())
                        }
                        brush_parser::word::Parameter::Named(name) => {
                            unset_variable(context.shell, &context.params, &name).await
                        }
                        brush_parser::word::Parameter::NamedWithIndex { .. }
                            if self.name_interpretation.name_references =>
                        {
                            Ok(true)
                        }
                        brush_parser::word::Parameter::NamedWithIndex { name, index } => {
                            match refuse_readonly(context.shell, &name) {
                                Ok(()) => {
                                    unset_element(context.shell, &context.params, &name, &index)
                                        .await
                                }
                                Err(e) => Err(e),
                            }
                        }
                        brush_parser::word::Parameter::NamedWithAllIndices {
                            name: _,
                            concatenate: _,
                        } => continue,
                    };

                    match result {
                        Ok(true) => continue,
                        Ok(false) => (),
                        // Like bash, a name that can't be unset (a readonly one, say) doesn't stop
                        // the rest. The first such error is returned once they're done, so in
                        // POSIX mode it still ends the shell, as any special builtin's error does.
                        Err(e) => {
                            failure.get_or_insert(e);
                            continue;
                        }
                    }
                }
            }

            // TODO(unset): Deal with readonly functions
            if unspecified || self.name_interpretation.shell_functions {
                if context.shell.undefine_func(name) {
                    continue;
                }
            }
        }

        failure.map_or(Ok(result), Err)
    }
}

/// Unsets the variable `name`, or the array element that it refers to as a name reference.
async fn unset_variable(
    shell: &mut Shell<impl brush_core::ShellExtensions>,
    params: &brush_core::ExecutionParameters,
    name: &str,
) -> Result<bool, brush_core::Error> {
    shell.note_variable_assignment(name);
    let scalar =
        |array: &str| (shell.env().get(array)).is_some_and(|(_, var)| !var.value().is_array());
    match referred_element(shell, name) {
        // Like bash, an element of a scalar other than 0 names nothing to unset.
        Some((array, index)) if scalar(&array) && index != "0" => Ok(true),
        Some((array, _)) if scalar(&array) => shell.env_mut().unset(&array).map(|v| v.is_some()),
        Some((array, index)) => unset_element(shell, params, &array, &index).await,
        None => shell.env_mut().unset(name).map(|v| v.is_some()),
    }
}

/// Removes the element of `array` that the subscript `index` names, after the subscript is
/// expanded, as bash does.
async fn unset_element(
    shell: &mut Shell<impl brush_core::ShellExtensions>,
    params: &brush_core::ExecutionParameters,
    array: &str,
    index: &str,
) -> Result<bool, brush_core::Error> {
    let index = shell.basic_expand_string(params, index).await?;
    unset_array_index(shell, array, &index)
}

/// Returns the array and the subscript of the element that `name` refers to, when `name` is a
/// name reference to an array element.
fn referred_element(
    shell: &Shell<impl brush_core::ShellExtensions>,
    name: &str,
) -> Option<(String, String)> {
    let target = shell
        .env()
        .resolve_nameref(name, brush_core::env::EnvironmentLookup::Anywhere)
        .ok()??;
    let (array, index) = target.strip_suffix(']')?.split_once('[')?;
    Some((array.to_owned(), index.to_owned()))
}

/// Unsets a name reference itself, and not the variable it refers to. A variable that is
/// not a name reference stays.
fn unset_nameref(
    shell: &mut Shell<impl brush_core::ShellExtensions>,
    name: &str,
) -> Result<bool, brush_core::Error> {
    let is_nameref = shell
        .env()
        .get_unresolved(name)
        .is_some_and(|(_, var)| var.is_treated_as_nameref());
    if is_nameref {
        shell.env_mut().unset_unresolved(name)?;
    }
    Ok(true)
}

/// Fails for a readonly variable `name`. `unset_index` refuses a readonly array too, but only
/// after the subscript is expanded and evaluated; bash refuses it first, so that
/// `unset 'a[i++]'` leaves `i` alone.
fn refuse_readonly(
    shell: &Shell<impl brush_core::ShellExtensions>,
    name: &str,
) -> Result<(), brush_core::Error> {
    if (shell.env().get(name)).is_some_and(|(_, var)| var.is_readonly()) {
        return Err(brush_core::ErrorKind::ReadonlyVariable.into());
    }
    Ok(())
}

fn unset_array_index(
    shell: &mut Shell<impl brush_core::ShellExtensions>,
    name: &str,
    index: &str,
) -> Result<bool, brush_core::Error> {
    refuse_readonly(shell, name)?;

    // First check to see if it's an associative array.
    let is_assoc_array = shell
        .env()
        .get(name)
        .is_some_and(|(_, var)| var.value().is_associative_array());

    // Compute which index we should actually use. For indexed arrays, we need to evaluate
    // the index string as an arithmetic expression first.
    let index_to_use: Cow<'_, str> = if is_assoc_array {
        index.into()
    } else if matches!(index, "@" | "*") {
        let keys = (shell.env().get(name))
            .map(|(_, var)| var.value().element_keys(shell))
            .unwrap_or_default();
        for key in keys {
            shell.env_mut().unset_index(name, &key)?;
        }
        return Ok(true);
    } else {
        // First evaluate the index expression.
        let index_as_expr = brush_parser::arithmetic::parse(index)?;
        let evaluated_index = shell.eval_arithmetic(&index_as_expr)?;
        evaluated_index.to_string().into()
    };

    // Now we can try to unset, and return the result.
    shell.env_mut().unset_index(name, index_to_use.as_ref())
}
