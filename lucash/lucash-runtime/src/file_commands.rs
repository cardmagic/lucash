//! The builtins that lucash adds on WASI, where no program can start:
//! `mkdir`, `rmdir`, `rm`, `touch`, `mktemp`, `sleep`, and `pkill`. Each
//! relative path is relative to the folder of the shell.

use std::io::Write;
use std::marker::PhantomData;
use std::path::Path;

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{
        Builtin, ContentOptions, ContentType, Invocation, ParseArgs, Registration, UsageError,
    },
};

use crate::file_operations::{self, Removal};
use crate::temporary_command::MakeTemporary;
use crate::time_commands::{ProcessKill, Sleep};

/// A builtin that works on files: its name, its summary, and its work.
pub trait FileCommand: 'static {
    const NAME: &'static str;
    const SUMMARY: &'static str;

    /// Does the work, and returns the exit status.
    fn run<SE: ShellExtensions>(words: &[String], context: &ExecutionContext<'_, SE>) -> u8;
}

/// The words of a [`FileCommand`].
struct Words<C> {
    words: Vec<String>,
    command: PhantomData<fn() -> C>,
}

impl<C: FileCommand> ParseArgs for Words<C> {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: {}", C::SUMMARY))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words = invocation.args().iter().map(ToString::to_string).collect();
        Ok(Self {
            words,
            command: PhantomData,
        })
    }
}

impl<SE: ShellExtensions, C: FileCommand> Builtin<SE> for Words<C> {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(Ok(ExecutionResult::new(C::run(&self.words, &context))))
    }
}

/// Writes a line on standard error, and returns the status 1.
pub fn report<SE: ShellExtensions>(context: &ExecutionContext<'_, SE>, line: &str) -> u8 {
    drop(writeln!(context.stderr(), "{line}"));
    1
}

fn each_path<SE: ShellExtensions>(
    context: &ExecutionContext<'_, SE>,
    name: &str,
    paths: &[String],
    operation: impl Fn(&Path) -> Result<(), String>,
) -> u8 {
    if paths.is_empty() {
        return report(context, &format!("{name}: a path is missing"));
    }
    let mut status = 0;
    for path in paths {
        if let Err(message) = operation(&context.shell.absolute_path(path)) {
            status = report(context, &format!("{name}: {path}: {message}"));
        }
    }
    status
}

fn apply_flags(word: &str, removal: &mut Removal) -> Result<(), String> {
    for flag in word.chars().skip(1) {
        match flag {
            'f' => removal.force = true,
            'r' | 'R' => removal.recursive = true,
            other => return Err(format!("the option -{other} is not known")),
        }
    }
    Ok(())
}

/// Reads the words of `rm`: the flags `-f`, `-r`, and `-R`, alone or
/// joined, then the paths. Each word after `--` is a path.
pub fn parse_remove_words(words: &[String]) -> Result<(Removal, Vec<String>), String> {
    let mut removal = Removal::default();
    let mut paths = Vec::new();
    let mut options = true;
    for word in words {
        if options && word == "--" {
            options = false;
        } else if options && word.starts_with('-') && word != "-" {
            apply_flags(word, &mut removal)?;
        } else {
            paths.push(word.clone());
        }
    }
    Ok((removal, paths))
}

/// Reads the words of a command without options, such as `touch` and
/// `rmdir`. Each word is a path, and `--` ends the options, so a path after
/// it can start with `-`. An option before `--` is an error.
pub fn parse_paths(words: &[String]) -> Result<Vec<String>, String> {
    let mut paths = Vec::new();
    let mut options = true;
    for word in words {
        match (options, word.as_str()) {
            (true, "--") => options = false,
            (true, option) if option.starts_with('-') && option != "-" => {
                return Err(format!("unknown option \"{option}\""));
            }
            _ => paths.push(word.clone()),
        }
    }
    Ok(paths)
}

/// Runs `operation` on each path of a command without options, or reports
/// an option.
fn each_operand<SE: ShellExtensions>(
    context: &ExecutionContext<'_, SE>,
    name: &str,
    words: &[String],
    operation: impl Fn(&Path) -> Result<(), String>,
) -> u8 {
    match parse_paths(words) {
        Ok(paths) => each_path(context, name, &paths, operation),
        Err(message) => report(context, &format!("{name}: {message}")),
    }
}

/// The words of `mkdir`: `-p` for each missing parent, and the paths.
pub struct FolderRequest {
    /// `true` if `mkdir` makes each missing parent.
    pub parents: bool,
    /// The paths of the folders.
    pub paths: Vec<String>,
}

/// Reads the words of `mkdir`. A `-p` before `--` is the option, and each
/// word after `--` is a path, so `mkdir -- -p` makes a folder named `-p`.
/// Another option before `--` is an error.
pub fn parse_folder_words(words: &[String]) -> Result<FolderRequest, String> {
    let mut request = FolderRequest {
        parents: false,
        paths: Vec::new(),
    };
    let mut options = true;
    for word in words {
        match (options, word.as_str()) {
            (true, "--") => options = false,
            (true, "-p") => request.parents = true,
            (true, option) if option.starts_with('-') && option != "-" => {
                return Err(format!("unknown option \"{option}\""));
            }
            _ => request.paths.push(word.clone()),
        }
    }
    Ok(request)
}

struct MakeFolder;

impl FileCommand for MakeFolder {
    const NAME: &'static str = "mkdir";
    const SUMMARY: &'static str = "makes folders; -p makes each missing parent";

    fn run<SE: ShellExtensions>(words: &[String], context: &ExecutionContext<'_, SE>) -> u8 {
        let request = match parse_folder_words(words) {
            Ok(request) => request,
            Err(message) => return report(context, &format!("mkdir: {message}")),
        };
        if request.parents {
            return each_path(
                context,
                Self::NAME,
                &request.paths,
                file_operations::make_folder_and_parents,
            );
        }
        each_path(
            context,
            Self::NAME,
            &request.paths,
            file_operations::make_folder,
        )
    }
}

struct RemoveFolder;

impl FileCommand for RemoveFolder {
    const NAME: &'static str = "rmdir";
    const SUMMARY: &'static str = "removes empty folders";

    fn run<SE: ShellExtensions>(words: &[String], context: &ExecutionContext<'_, SE>) -> u8 {
        each_operand(context, Self::NAME, words, file_operations::remove_folder)
    }
}

struct Remove;

impl FileCommand for Remove {
    const NAME: &'static str = "rm";
    const SUMMARY: &'static str = "removes files; -r removes folders, and -f ignores missing paths";

    fn run<SE: ShellExtensions>(words: &[String], context: &ExecutionContext<'_, SE>) -> u8 {
        match parse_remove_words(words) {
            Ok((removal, paths)) if removal.force && paths.is_empty() => 0,
            Ok((removal, paths)) => each_path(context, Self::NAME, &paths, |path| {
                file_operations::remove(path, removal)
            }),
            Err(message) => report(context, &format!("rm: {message}")),
        }
    }
}

struct Touch;

impl FileCommand for Touch {
    const NAME: &'static str = "touch";
    const SUMMARY: &'static str = "makes empty files";

    fn run<SE: ShellExtensions>(words: &[String], context: &ExecutionContext<'_, SE>) -> u8 {
        each_operand(context, Self::NAME, words, file_operations::touch)
    }
}

const fn registration<SE: ShellExtensions, C: FileCommand>() -> (&'static str, Registration<SE>) {
    (C::NAME, Registration::of::<Words<C>>())
}

/// Returns the builtins that stand in for programs on WASI.
pub fn builtins<SE: ShellExtensions>() -> Vec<(&'static str, Registration<SE>)> {
    vec![
        registration::<SE, MakeFolder>(),
        registration::<SE, RemoveFolder>(),
        registration::<SE, Remove>(),
        registration::<SE, Touch>(),
        registration::<SE, MakeTemporary>(),
        ("sleep", Registration::of::<Sleep>()),
        ("pkill", Registration::of::<ProcessKill>()),
    ]
}
