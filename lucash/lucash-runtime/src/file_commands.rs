//! The builtins that lucash adds on WASI, where no program can start:
//! `mkdir`, `rmdir`, `rm`, `touch`, `mktemp`, `sleep`, and `pkill`. Each
//! relative path is relative to the folder of the shell.

use std::io::Write;
use std::marker::PhantomData;
use std::path::{Path, PathBuf};

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{
        Builtin, ContentOptions, ContentType, Invocation, ParseArgs, Registration, UsageError,
    },
};

use crate::file_operations::{self, Removal, Temporary};
use crate::time_commands::{ProcessKill, Sleep};

/// A builtin that works on files: its name, its summary, and its work.
trait FileCommand: 'static {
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

struct MakeFolder;

impl FileCommand for MakeFolder {
    const NAME: &'static str = "mkdir";
    const SUMMARY: &'static str = "makes folders; -p makes each missing parent";

    fn run<SE: ShellExtensions>(words: &[String], context: &ExecutionContext<'_, SE>) -> u8 {
        let parents = words.iter().any(|word| word == "-p");
        let paths: Vec<String> = words.iter().filter(|word| *word != "-p").cloned().collect();
        if parents {
            return each_path(
                context,
                Self::NAME,
                &paths,
                file_operations::make_folder_and_parents,
            );
        }
        each_path(context, Self::NAME, &paths, file_operations::make_folder)
    }
}

struct RemoveFolder;

impl FileCommand for RemoveFolder {
    const NAME: &'static str = "rmdir";
    const SUMMARY: &'static str = "removes empty folders";

    fn run<SE: ShellExtensions>(words: &[String], context: &ExecutionContext<'_, SE>) -> u8 {
        each_path(context, Self::NAME, words, file_operations::remove_folder)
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
        each_path(context, Self::NAME, words, file_operations::touch)
    }
}

struct MakeTemporary;

/// The words of `mktemp`: `-d` for a folder, `-p FOLDER` or `-t` for the
/// folder of the template, and the template.
struct TemporaryRequest {
    kind: Temporary,
    folder: Option<String>,
    template: Option<String>,
}

fn parse_temporary(words: &[String], tmpdir: &str) -> TemporaryRequest {
    let mut request = TemporaryRequest {
        kind: Temporary::File,
        folder: None,
        template: None,
    };
    let mut words = words.iter();
    while let Some(word) = words.next() {
        match word.as_str() {
            "-d" => request.kind = Temporary::Folder,
            "-p" => request.folder = words.next().cloned(),
            "-t" | "--tmpdir" => request.folder = Some(String::from(tmpdir)),
            "-q" => {}
            _ => request.template = Some(word.clone()),
        }
    }
    request
}

impl FileCommand for MakeTemporary {
    const NAME: &'static str = "mktemp";
    const SUMMARY: &'static str = "makes a new file, or a folder with -d, and prints its path";

    fn run<SE: ShellExtensions>(words: &[String], context: &ExecutionContext<'_, SE>) -> u8 {
        let tmpdir = context
            .shell
            .env_str("TMPDIR")
            .map_or_else(|| String::from("/tmp"), std::borrow::Cow::into_owned);
        let request = parse_temporary(words, &tmpdir);
        let template = match (&request.folder, request.template) {
            (Some(folder), Some(template)) => PathBuf::from(folder).join(template),
            (None, Some(template)) => context.shell.absolute_path(template),
            (_, None) => PathBuf::from(&tmpdir).join("tmp.XXXXXXXXXX"),
        };
        match file_operations::make_temporary(&template, request.kind) {
            Ok(path) => u8::from(writeln!(context.stdout(), "{}", path.display()).is_err()),
            Err(message) => report(context, &format!("mktemp: {message}")),
        }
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
