use std::{io::Write, path::PathBuf};

use brush_core::escape::{QuoteMode, quote_if_needed};
use brush_core::{ExecutionResult, builtins};

#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct HashCommand {
    /// Display paths in a format usable for input.
    #[arg(short = 'l')]
    display_as_usable_input: bool,

    /// Remove all entries.
    #[arg(short = 'r')]
    remove_all: bool,

    /// The path to associate with the names.
    #[arg(short = 'p', value_name = "PATH")]
    path_to_use: Option<PathBuf>,

    /// Remove entries associated with the given names.
    #[arg(short = 'd')]
    remove: bool,

    /// Display the paths associated with the names.
    #[arg(short = 't')]
    display_paths: bool,

    /// Names to process.
    #[arg(positional)]
    names: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(HashCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for HashCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        let mut result = ExecutionResult::success();
        let cmd = &context.command_name;

        // -d and -t need at least one name, and bash checks this before anything else.
        if (self.remove || self.display_paths) && self.names.is_empty() {
            let option = if self.remove { "-d" } else { "-t" };
            writeln!(
                context.stderr(),
                "{cmd}: {option}: option requires an argument"
            )?;
            return Ok(ExecutionResult::general_error());
        }

        if self.remove_all {
            context.shell.program_location_cache_mut().reset();
        } else if self.names.is_empty() && self.path_to_use.is_none() {
            return list_table(&context, self.display_as_usable_input);
        }

        if self.remove {
            for name in &self.names {
                if !context.shell.program_location_cache_mut().unset(name) {
                    writeln!(context.stderr(), "{cmd}: {name}: not found")?;
                    result = ExecutionResult::general_error();
                }
            }
        } else if self.display_paths {
            for name in &self.names {
                if let Some(path) = context.shell.program_location_cache().get(name) {
                    if self.display_as_usable_input {
                        writeln!(
                            context.stdout(),
                            "builtin hash -p {} {name}",
                            path.to_string_lossy()
                        )?;
                    } else {
                        let mut prefix = String::new();

                        if self.names.len() > 1 {
                            prefix.push_str(name.as_str());
                            prefix.push('\t');
                        }

                        writeln!(
                            context.stdout(),
                            "{prefix}{}",
                            path.to_string_lossy().as_ref()
                        )?;
                    }
                } else {
                    writeln!(context.stderr(), "{cmd}: {name}: not found")?;
                    result = ExecutionResult::general_error();
                }
            }
        } else if let Some(path) = &self.path_to_use {
            // The shell's working directory is its own state, not the process's, so a
            // relative path is resolved against it before it's inspected -- but reported as given.
            let is_dir = context.shell.absolute_path(path).is_dir();

            for name in &self.names {
                if is_dir {
                    writeln!(
                        context.stderr(),
                        "{cmd}: {}: Is a directory",
                        path.display()
                    )?;
                    result = ExecutionResult::general_error();
                    continue;
                }

                context
                    .shell
                    .program_location_cache_mut()
                    .set(name, path.clone());
            }
        } else {
            for name in &self.names {
                // Remove from the cache if already hashed.
                let _ = context.shell.program_location_cache_mut().unset(name);

                // Names with slashes are accepted silently
                if name.contains('/') {
                    continue;
                }

                if context.shell.funcs().get(name).is_some()
                    || context
                        .shell
                        .builtins()
                        .get(name)
                        .is_some_and(|builtin| builtin.is_enabled())
                {
                    continue;
                }

                // Hash the path
                if context
                    .shell
                    .find_first_executable_in_path_using_cache(name)
                    .is_none()
                {
                    writeln!(context.stderr(), "{cmd}: {name}: not found")?;
                    result = ExecutionResult::general_error();
                }
            }
        }

        Ok(result)
    }
}

/// Lists the table: each path with its hits, or with `reusable`, each name and path as
/// a `hash` command that adds them again.
fn list_table<SE: brush_core::ShellExtensions>(
    context: &brush_core::ExecutionContext<'_, SE>,
    reusable: bool,
) -> Result<ExecutionResult, brush_core::Error> {
    let entries = context.shell.program_location_cache().entries();
    let mut stdout = context.stdout();
    if entries.is_empty() {
        if !reusable {
            writeln!(stdout, "{}: hash table empty", context.command_name)?;
        }
        return Ok(ExecutionResult::success());
    }

    if !reusable {
        writeln!(stdout, "hits\tcommand")?;
    }
    for (name, entry) in entries {
        let path = entry.path().to_string_lossy();
        if reusable {
            let path = quote_if_needed(&path, QuoteMode::SingleQuote);
            let name = quote_if_needed(name, QuoteMode::SingleQuote);
            writeln!(stdout, "builtin hash -p {path} {name}")?;
        } else {
            writeln!(stdout, "{:4}\t{path}", entry.hits())?;
        }
    }
    Ok(ExecutionResult::success())
}
