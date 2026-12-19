//! Runs the source transform on the text that a shell parses.

use std::{io::Read, path::Path};

use super::source::{SourceText, source_transform};
use crate::{Shell, extensions::ShellExtensions};

/// Reads a program and runs the source transform on it. Text that is not
/// UTF-8 stays as it is.
pub(crate) fn transform_reader<SE: ShellExtensions, R: Read>(
    shell: &Shell<SE>,
    mut reader: R,
    path: Option<&Path>,
) -> Result<String, brush_parser::ParseError> {
    let mut bytes = Vec::new();
    reader
        .read_to_end(&mut bytes)
        .map_err(|error| brush_parser::ParseError::Tokenizing {
            inner: error.into(),
            position: None,
        })?;
    Ok(String::from_utf8(bytes).map_or_else(
        |error| String::from_utf8_lossy(error.as_bytes()).into_owned(),
        |text| transform_string(shell, text, path),
    ))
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
