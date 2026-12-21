use itertools::Itertools;
use std::io::Write;

use brush_core::{
    ExecutionResult, builtins,
    env::{self, EnvironmentScope},
    parser::ast,
    variables,
};

/// Add or update exported shell variables.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct ExportCommand {
    /// Use indexed arrays for assignments and filter listings to indexed arrays.
    #[arg(short = 'a')]
    make_indexed_array: bool,

    /// Use associative arrays for assignments.
    #[arg(short = 'A')]
    make_associative_array: bool,

    /// Names are treated as function names.
    #[arg(short = 'f')]
    names_are_functions: bool,

    /// Un-export the names.
    #[arg(short = 'n')]
    unexport: bool,

    /// Display all exported names.
    #[arg(short = 'p')]
    display_exported_names: bool,

    //
    // Declarations
    //
    // N.B. These are skipped by winnow-args, but filled in by `impl_parse_args!`.
    #[arg(skip)]
    declarations: Vec<brush_core::CommandArg>,
}

brush_winnow_args_adapter::impl_parse_args!(ExportCommand, declarations = declarations);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for ExportCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        mut context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        if self.declarations.is_empty() {
            let arrays = self.make_indexed_array || self.make_associative_array;
            if self.names_are_functions && !arrays {
                return display_exported_functions(&context);
            }
            // With `-f`, `-a` or `-A` selects functions that are arrays: none.
            if !self.names_are_functions {
                display_all_exported_vars(&context, |value| {
                    (!self.make_indexed_array || value.is_indexed_array())
                        && (!self.make_associative_array || value.is_associative_array())
                })?;
            }
            return Ok(ExecutionResult::success());
        }

        let mut result = ExecutionResult::success();
        for decl in &self.declarations {
            let current_result = self.process_decl(&mut context, decl).await?;
            if !current_result.is_success() {
                result = current_result;
            }
        }

        Ok(result)
    }
}

impl ExportCommand {
    async fn process_decl(
        &self,
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        decl: &brush_core::CommandArg,
    ) -> Result<ExecutionResult, brush_core::Error> {
        match decl {
            brush_core::CommandArg::String(s) => {
                let referenced = if self.names_are_functions {
                    None
                } else {
                    context
                        .shell
                        .env()
                        .resolve_nameref(s, env::EnvironmentLookup::Anywhere)?
                };
                let s = referenced.as_ref().unwrap_or(s);
                if referenced.is_some() && !env::valid_variable_name(s) {
                    let _ = Self::invalid_identifier(context, s)?;
                    return Ok(ExecutionResult::success());
                }

                // See if this is supposed to be a function name.
                if self.names_are_functions {
                    // Try to find the function already present; if we find it, then mark it
                    // exported.
                    if let Some(func) = context.shell.func_mut(s) {
                        if self.unexport {
                            func.unexport();
                        } else {
                            func.export();
                        }
                    } else {
                        let command = &context.command_name;
                        writeln!(context.stderr(), "{command}: {s}: not a function")?;
                        return Ok(ExecutionResult::general_error());
                    }
                }
                // A word that expanded into an assignment (`export ${v}=x`): the
                // parser can't see it as one, so it is split here, as bash does.
                else if let Some((name, value)) = s.split_once('=') {
                    let (name, append) = name
                        .strip_suffix('+')
                        .map_or((name, false), |name| (name, true));
                    if !env::valid_variable_name(name) {
                        // Bash names only `name[subscript]` of a subscripted assignment.
                        let subscripted = name
                            .strip_suffix(']')
                            .and_then(|name| name.split_once('['))
                            .is_some_and(|(base, _)| env::valid_variable_name(base));
                        return Self::invalid_identifier(
                            context,
                            if subscripted { name } else { s },
                        );
                    }

                    let value = variables::ShellValueLiteral::Scalar(value.to_owned());
                    return self.assign_and_mark(context, name, value, append).await;
                } else if !env::valid_variable_name(s) {
                    return Self::invalid_identifier(context, s);
                }
                // Try to find the variable already present; if we find it, then mark it
                // exported.
                else if let Some((_, variable)) = context.shell.env_mut().get_mut(s) {
                    if self.unexport {
                        variable.unexport();
                    } else {
                        variable.export();
                    }
                } else if !self.unexport {
                    // A bare name records the export attribute, not an array type,
                    // even with `-a`. Later assignments determine the value's type.
                    let mut variable = variables::ShellVariable::new(variables::ShellValue::Unset(
                        variables::ShellValueUnsetType::Untyped,
                    ));
                    variable.export();
                    context
                        .shell
                        .env_mut()
                        .add(s, variable, EnvironmentScope::Global)?;
                }
            }
            brush_core::CommandArg::Assignment(assignment) => {
                let name = match &assignment.name {
                    ast::AssignmentName::VariableName(name) => name,
                    ast::AssignmentName::ArrayElementName(name, index) => {
                        return Self::invalid_identifier(context, &format!("{name}[{index}]"));
                    }
                };

                let value = match &assignment.value {
                    ast::AssignmentValue::Scalar(s) => {
                        variables::ShellValueLiteral::Scalar(s.flatten())
                    }
                    ast::AssignmentValue::Array(a) => {
                        variables::ShellValueLiteral::Array(variables::ArrayLiteral::new(
                            a.iter()
                                .map(|(k, v)| (k.as_ref().map(|k| k.flatten()), v.flatten()))
                                .collect(),
                        ))
                    }
                };

                return self
                    .assign_and_mark(context, name, value, assignment.append)
                    .await;
            }
        }

        Ok(ExecutionResult::success())
    }

    /// Assigns the array element that the name reference `written` names, after the error and
    /// with the trace that bash gives, or reports `name` as invalid.
    async fn element(
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        (written, name): (&str, &str),
        value: &variables::ShellValueLiteral,
        append: bool,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let parts = name.strip_suffix(']').and_then(|n| n.split_once('['));
        let (Some((array, index)), variables::ShellValueLiteral::Scalar(text)) = (parts, value)
        else {
            return Self::invalid_identifier(context, name);
        };
        let _ = Self::invalid_identifier(context, name)?;
        trace_assignment(context, written, value, append).await;
        let shell = &mut *context.shell;
        let index = match shell.env().get(array) {
            Some((_, var)) if var.value().is_associative_array() => index.to_owned(),
            _ => shell
                .eval_arithmetic(&brush_parser::arithmetic::parse(index)?)?
                .to_string(),
        };
        let old = (shell.env().get(array)).and_then(|(_, var)| {
            var.value()
                .get_at(&index, shell)
                .ok()?
                .map(std::borrow::Cow::into_owned)
        });
        let text = old.filter(|_| append).unwrap_or_default() + text;
        let (lookup, scope) = (
            env::EnvironmentLookup::Anywhere,
            env::EnvironmentScope::Global,
        );
        shell.env_mut().update_or_add_array_element(
            array,
            index,
            text,
            |_| Ok(()),
            lookup,
            scope,
        )?;
        Ok(ExecutionResult::success())
    }

    /// Reports `word` as an invalid name, as bash does, and returns the failure.
    fn invalid_identifier(
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        word: &str,
    ) -> Result<ExecutionResult, brush_core::Error> {
        if context.shell.options().posix_mode && !context.params.suppress_errexit {
            return Err(brush_core::ErrorKind::NotValidIdentifier(word.to_owned()).into());
        }
        writeln!(
            context.stderr(),
            "{}: `{word}': not a valid identifier",
            context.command_name
        )?;
        Ok(ExecutionResult::general_error())
    }

    /// Assigns `value` to `name`, appending to it for `name+=value`, and marks
    /// the variable exported (or not, for `-n`). With `-a`, the variable is first
    /// converted to an indexed array, as `declare -a` does.
    async fn assign_and_mark(
        &self,
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        name: &str,
        value: variables::ShellValueLiteral,
        append: bool,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let lookup = env::EnvironmentLookup::Anywhere;
        let referenced = context.shell.env().resolve_nameref(name, lookup)?;
        let (written, name) = (name, referenced.as_deref().unwrap_or(name));
        if !env::valid_variable_name(name) {
            return Self::element(context, (written, name), &value, append).await;
        }
        trace_assignment(context, name, &value, append).await;

        // With `-a`, a value in parentheses is a compound value.
        let mut value = match value {
            variables::ShellValueLiteral::Scalar(text)
                if (self.make_indexed_array || self.make_associative_array)
                    && text.starts_with('(')
                    && text.ends_with(')') =>
            {
                let Some(literal) = context
                    .shell
                    .expand_compound_assignment_value(&context.params, &text)
                    .await?
                else {
                    writeln!(
                        context.stderr(),
                        "{}: {name}: syntax error in compound assignment `{text}'",
                        context.command_name
                    )?;
                    return Ok(ExecutionResult::general_error());
                };
                variables::ShellValueLiteral::Array(literal)
            }
            value => value,
        };
        if let variables::ShellValueLiteral::Array(literal) = &mut value
            && !self.make_associative_array
            && !context
                .shell
                .env()
                .get(name)
                .is_some_and(|(_, var)| var.value().is_associative_array() || var.is_readonly())
        {
            context
                .shell
                .evaluate_indexed_keys(&context.params, literal)
                .await?;
        }
        let integer = (context.shell.env().get(name))
            .filter(|(_, var)| var.is_treated_as_integer() && !var.is_readonly())
            .map(|(_, var)| self.make_associative_array || var.value().is_associative_array());
        if let Some(associative) = integer {
            if associative {
                value.pair_associative_words();
            }
            context.shell.evaluate_integer_values(&mut value)?;
        }
        let mut fresh = variables::ShellVariable::new(variables::ShellValue::Unset(
            variables::ShellValueUnsetType::Untyped,
        ));
        context.shell.note_variable_assignment(name);
        let existing = context.shell.env_mut().get_mut(name).map(|(_, v)| v);
        let is_new = existing.is_none();
        let var = existing.unwrap_or(&mut fresh);

        // Bash applies the export attribute even when the assignment fails.
        if self.unexport {
            var.unexport();
        } else {
            var.export();
        }

        let converted = if self.make_indexed_array {
            var.convert_to_indexed_array()
        } else if self.make_associative_array {
            var.convert_to_associative_array()
        } else {
            Ok(())
        };
        let result = converted.and_then(|()| var.assign(value, append));

        if is_new {
            context
                .shell
                .env_mut()
                .add(name, fresh, EnvironmentScope::Global)?;
        }

        let Err(error) = result else {
            return Ok(ExecutionResult::success());
        };
        let message = match error.kind() {
            brush_core::ErrorKind::ReadonlyVariable if !context.shell.options().posix_mode => {
                "readonly variable"
            }
            brush_core::ErrorKind::ConvertingAssociativeArrayToIndexedArray => {
                "cannot convert associative to indexed array"
            }
            _ => return Err(error),
        };
        // Bash names the builtin only when the `-a` conversion is what failed.
        if self.make_indexed_array {
            write!(context.stderr(), "{}: ", context.command_name)?;
        }
        writeln!(context.stderr(), "{name}: {message}")?;
        Ok(ExecutionResult::general_error())
    }
}

fn display_exported_functions(
    context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
) -> Result<ExecutionResult, brush_core::Error> {
    for (name, function) in context.shell.funcs().iter().sorted_by_key(|v| v.0) {
        if function.is_exported() {
            let (definition, flags) = (function.definition(), function.attribute_flags());
            writeln!(context.stdout(), "{definition}\ndeclare -{flags} {name}")?;
        }
    }
    Ok(ExecutionResult::success())
}

fn display_all_exported_vars(
    context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
    keep: impl Fn(&variables::ShellValue) -> bool,
) -> Result<(), brush_core::Error> {
    // Enumerate variables, sorted by key, in `declare -p` form.
    for (name, variable) in context.shell.env().iter().sorted_by_key(|v| v.0) {
        if !variable.is_exported() {
            continue;
        }
        // Resolve once: a dynamic value can change between reads.
        let value = variable.resolve_value(context.shell);
        if !keep(&value) {
            continue;
        }
        let flags = variable.attribute_flags_for_value(&value);
        let separator = if matches!(value, variables::ShellValue::Unset(_)) {
            ""
        } else {
            "="
        };
        writeln!(
            context.stdout(),
            "declare -{flags} {name}{separator}{}",
            value.format(variables::FormatStyle::DeclarePrint, context.shell)?
        )?;
    }

    Ok(())
}

/// Like bash, traces an assignment of `export` or `readonly` on its own line under `set -x`.
pub(crate) async fn trace_assignment(
    context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
    name: &str,
    value: &variables::ShellValueLiteral,
    append: bool,
) {
    if context.shell.options().print_commands_and_arguments
        && matches!(value, variables::ShellValueLiteral::Scalar(_))
    {
        let op = if append { "+=" } else { "=" };
        let line = format!("{name}{op}{value}");
        context.shell.trace_command(&context.params, line).await;
    }
}
