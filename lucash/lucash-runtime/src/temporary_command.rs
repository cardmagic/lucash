//! The `mktemp` builtin that lucash adds on WASI: it makes a new file, or
//! a folder with `-d`, and prints its path.

use std::io::Write;
use std::path::{Path, PathBuf};

use brush_core::{ExecutionContext, ShellExtensions};

use crate::file_commands::{FileCommand, report};
use crate::file_operations::{self, Temporary};

/// The `mktemp` builtin.
pub struct MakeTemporary;

/// The template of `mktemp` without one.
const DEFAULT_TEMPLATE: &str = "tmp.XXXXXXXXXX";

/// The words of `mktemp`: `-d` for a folder, `-p FOLDER` or `-t` for the
/// folder of the template, and the template.
pub struct TemporaryRequest {
    kind: Temporary,
    folder: Option<PathBuf>,
    template: Option<String>,
    /// `true` for `-q`: `mktemp` reports no failure to make the file or the
    /// folder.
    pub quiet: bool,
}

/// Reads the words of `mktemp`. `-t` puts the template in `tmpdir`, and
/// the word after `--` is the template. An unknown option, a second
/// template, and a template with a `/` after `-p` or `-t` are errors, so
/// the file stays in the folder of the option.
pub fn parse_temporary(words: &[String], tmpdir: &Path) -> Result<TemporaryRequest, String> {
    let mut request = TemporaryRequest {
        kind: Temporary::File,
        folder: None,
        template: None,
        quiet: false,
    };
    let mut words = words.iter();
    while let Some(word) = words.next() {
        match word.as_str() {
            "-d" => request.kind = Temporary::Folder,
            "-p" => {
                let folder = words
                    .next()
                    .ok_or_else(|| String::from("-p needs a folder"))?;
                request.folder = Some(PathBuf::from(folder));
            }
            "-t" | "--tmpdir" => request.folder = Some(tmpdir.to_path_buf()),
            "-q" => request.quiet = true,
            "--" => {
                for template in words.by_ref() {
                    request.set_template(template)?;
                }
            }
            option if option.starts_with('-') && option != "-" => {
                return Err(format!("unknown option \"{option}\""));
            }
            _ => request.set_template(word)?,
        }
    }
    let template_with_slash = request
        .template
        .as_deref()
        .is_some_and(|text| text.contains('/'));
    if request.folder.is_some() && template_with_slash {
        return Err(String::from("a template after -p or -t cannot hold a /"));
    }
    Ok(request)
}

impl TemporaryRequest {
    /// Keeps the template, or reports a second one.
    fn set_template(&mut self, word: &str) -> Result<(), String> {
        if self.template.is_some() {
            return Err(String::from("too many templates"));
        }
        self.template = Some(word.to_owned());
        Ok(())
    }
}

/// Returns the path of the template: the template in the folder of `-p` or
/// `-t`, else the template, else `tmp.XXXXXXXXXX` in that folder or in
/// `tmpdir`. `absolute` gives a relative path the folder of the shell.
pub fn temporary_template(
    request: &TemporaryRequest,
    tmpdir: &Path,
    absolute: impl Fn(&Path) -> PathBuf,
) -> PathBuf {
    let folder = request.folder.as_deref().map(&absolute);
    match (folder, request.template.as_deref()) {
        (Some(folder), Some(template)) => folder.join(template),
        (Some(folder), None) => folder.join(DEFAULT_TEMPLATE),
        (None, Some(template)) => absolute(Path::new(template)),
        (None, None) => absolute(tmpdir).join(DEFAULT_TEMPLATE),
    }
}

impl FileCommand for MakeTemporary {
    const NAME: &'static str = "mktemp";
    const SUMMARY: &'static str = "makes a new file, or a folder with -d, and prints its path";

    fn run<SE: ShellExtensions>(words: &[String], context: &ExecutionContext<'_, SE>) -> u8 {
        let tmpdir = lucash_lv::temporary::wasi_folder(
            context
                .shell
                .env_str("TMPDIR")
                .map(|value| std::ffi::OsString::from(value.as_ref())),
        );
        let request = match parse_temporary(words, &tmpdir) {
            Ok(request) => request,
            Err(message) => return report(context, &format!("mktemp: {message}")),
        };
        let template =
            temporary_template(&request, &tmpdir, |path| context.shell.absolute_path(path));
        match file_operations::make_temporary(&template, request.kind) {
            Ok(path) => u8::from(writeln!(context.stdout(), "{}", path.display()).is_err()),
            Err(_message) if request.quiet => 1,
            Err(message) => report(context, &format!("mktemp: {message}")),
        }
    }
}
