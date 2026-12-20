use itertools::Itertools;
use std::io::Write;

use brush_core::{CommandArg, ExecutionResult, builtins, parser::ast};

use crate::write_alias_definition;

/// Manage aliases within the shell.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct AliasCommand {
    /// Print all defined aliases in a reusable format.
    #[arg(short = 'p')]
    print: bool,

    /// List of aliases to display or update.
    #[arg(positional, value_name = "name[=value]")]
    aliases: Vec<String>,

    /// The operands, as assignments. `impl_parse_args!` fills them in, and `aliases` only
    /// names them in the usage text.
    #[arg(skip)]
    declarations: Vec<CommandArg>,
}

brush_winnow_args_adapter::impl_parse_args!(AliasCommand, declarations = declarations);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for AliasCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        let mut exit_code = ExecutionResult::success();

        // In POSIX mode, bash leaves out the `alias` prefix unless -p is given.
        let reusable = self.print || !context.shell.options().posix_mode;

        if self.print || self.declarations.is_empty() {
            // Aliases are stored unordered; bash lists them sorted by name.
            for (name, value) in context.shell.aliases().iter().sorted() {
                write_alias_definition(context.stdout(), name, value, false, reusable)?;
            }
        } else {
            for alias in self.declarations {
                let alias = match alias {
                    CommandArg::Assignment(ast::Assignment {
                        name,
                        value: ast::AssignmentValue::Array(_),
                        ..
                    }) => name.to_string(),
                    alias => String::from(alias),
                };
                if let Some((name, unexpanded_value)) = alias.split_once('=')
                    && !name.is_empty()
                {
                    context
                        .shell
                        .aliases_mut()
                        .insert(name.to_owned(), unexpanded_value.to_owned());
                } else if let Some(value) = context.shell.aliases().get(&alias) {
                    write_alias_definition(context.stdout(), &alias, value, false, reusable)?;
                } else {
                    writeln!(
                        context.stderr(),
                        "{}: {alias}: not found",
                        context.command_name
                    )?;
                    exit_code = ExecutionResult::general_error();
                }
            }
        }

        Ok(exit_code)
    }
}
