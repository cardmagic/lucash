//! Runs the source transform on each whole program before brush reads it.

use std::{io::Read, path::Path};

use super::source::{SourceText, source_transform};
use crate::{Shell, extensions::ShellExtensions, openfiles::OpenFile};

mod program;
mod text_file;

/// Reads a script file and runs the source transform on its whole text. The
/// shell then reads the result as it reads a file. Text that is not UTF-8
/// stays as it is. A directory stays as it is, so that the shell reports it.
pub(crate) fn transform_file<SE: ShellExtensions>(
    shell: &Shell<SE>,
    mut file: OpenFile,
    path: &Path,
) -> std::io::Result<OpenFile> {
    if source_transform().is_none() || file.is_dir() {
        return Ok(file);
    }
    let mut bytes = Vec::new();
    file.read_to_end(&mut bytes)?;
    let absolute = shell.absolute_path(path);
    let text = String::from_utf8(bytes).map_or_else(
        |error| String::from_utf8_lossy(error.as_bytes()).into_owned(),
        |text| transform_string(shell, text, Some(&absolute)),
    );
    Ok(text_file::TextFile::open(text))
}

/// Runs the source transform on a program, if a transform is set.
pub(crate) fn transform_string<SE: ShellExtensions>(
    shell: &Shell<SE>,
    text: String,
    path: Option<&Path>,
) -> String {
    let Some(transform) = source_transform() else {
        return text;
    };
    let interactive = shell.options().interactive;
    transform(&SourceText {
        text: &text,
        path,
        interactive,
    })
}
