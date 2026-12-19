//! The `__lucash_needs` builtin: the checks of the `needs` lines of a
//! file, before its first line runs. Without words, it returns the status
//! of the last command, so the line of a `needs` keeps `$?`.

use std::borrow::Cow;

use brush_core::{
    ExecutionContext, ExecutionControlFlow, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};
use lucash_lv::needs::{Need, Search};

use crate::place::{Place, fail};

const USAGE: &str = "usage: __lucash_needs [FILE [LINE COMMAND RANGE]...]";

/// Checks the `needs` lines of a file.
pub struct Needs {
    file: String,
    lines: Vec<NeedsLine>,
}

/// One `needs` line: its line number, the command, and the range or
/// empty text.
#[derive(Debug, PartialEq, Eq)]
pub struct NeedsLine {
    /// The line number.
    pub line: String,
    /// The command.
    pub name: String,
    /// The range, or empty text for any version.
    pub range: String,
}

impl Needs {
    /// Returns the `needs` lines of the invocation.
    pub fn lines(&self) -> &[NeedsLine] {
        &self.lines
    }
}

impl ParseArgs for Needs {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: checks the commands that a file needs"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let (file, rest) = words
            .split_first()
            .map_or((String::new(), &[][..]), |(file, rest)| {
                (file.clone(), rest)
            });
        let lines = rest
            .chunks(3)
            .map(|chunk| match chunk {
                [line, name, range] => Ok(NeedsLine {
                    line: line.clone(),
                    name: name.clone(),
                    range: range.clone(),
                }),
                _ => Err(UsageError::new(USAGE)),
            })
            .collect::<Result<_, _>>()?;
        Ok(Self { file, lines })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Needs {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.check(&context))
    }
}

impl Needs {
    /// Checks each line in order. The first failure stops a script. At an
    /// interactive prompt, it stops the file that `source` or `import`
    /// reads, and the shell keeps running.
    fn check<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let path = context
            .shell
            .env_str("PATH")
            .unwrap_or(Cow::Borrowed(""))
            .into_owned();
        let search = Search {
            path: &path,
            directory: context.shell.working_dir(),
        };
        let failure = self.lines().iter().find_map(|entry| {
            let need = Need {
                name: &entry.name,
                range: &entry.range,
            };
            need.check(&search).err().map(|message| (entry, message))
        });
        let Some((entry, message)) = failure else {
            let status = if self.file.is_empty() {
                context.shell.last_exit_status()
            } else {
                0
            };
            return Ok(ExecutionResult::new(status));
        };
        let place = Place {
            file: &self.file,
            line: &entry.line,
        };
        let mut result = fail(context, &place, &message)?;
        if context.shell.options().interactive && context.shell.in_sourced_script() {
            result.next_control_flow = ExecutionControlFlow::ReturnFromFunctionOrScript;
        }
        Ok(result)
    }
}
