//! Parsing for shell instances.

use std::io::Read;

use crate::{Shell, extensions, trace_categories};

impl<SE: extensions::ShellExtensions> Shell<SE> {
    /// Parses the given reader as a shell program, returning the resulting Abstract Syntax Tree
    /// for the program.
    pub fn parse<R: Read>(
        &self,
        reader: R,
    ) -> Result<brush_parser::ast::Program, brush_parser::ParseError> {
        if let Some(transform) = SOURCE_TRANSFORM.get() {
            let text = read_transformed(reader, *transform)?;
            return parse_string_impl(&text, &self.parser_options());
        }
        let mut parser = create_parser(reader, &self.parser_options());

        tracing::debug!(target: trace_categories::PARSE, "Parsing reader as program...");
        parser.parse_program()
    }

    /// Parses the given string as a shell program, returning the resulting Abstract Syntax Tree
    /// for the program.
    ///
    /// # Arguments
    ///
    /// * `s` - The string to parse as a program.
    pub fn parse_string<S: Into<String>>(
        &self,
        s: S,
    ) -> Result<brush_parser::ast::Program, brush_parser::ParseError> {
        let s: String = s.into();
        let s = match SOURCE_TRANSFORM.get() {
            Some(transform) => transform(&s),
            None => s,
        };
        parse_string_impl(&s, &self.parser_options())
    }

    /// Returns the options that should be used for parsing shell programs; reflects
    /// the current configuration state of the shell and may change over time.
    pub const fn parser_options(&self) -> brush_parser::ParserOptions {
        brush_parser::ParserOptions {
            enable_extended_globbing: self.options.extended_globbing,
            posix_mode: self.options.posix_mode,
            sh_mode: self.options.sh_mode,
            tilde_expansion_at_word_start: true,
            tilde_expansion_after_colon: false,
            parser_impl: self.parser_impl,
        }
    }
}

#[cached::macros::cached(
    max_size = 64,
    key = "(String, brush_parser::ParserOptions)",
    convert = r#"{ (s.to_owned(), parser_options.to_owned()) }"#
)]
fn parse_string_impl(
    s: &str,
    parser_options: &brush_parser::ParserOptions,
) -> Result<brush_parser::ast::Program, brush_parser::ParseError> {
    let mut parser = create_parser(s.as_bytes(), parser_options);

    tracing::debug!(target: trace_categories::PARSE, "Parsing string as program...");
    parser.parse_program()
}

/// Rewrites the text of a program before the parser reads it.
pub type SourceTransform = fn(&str) -> String;

static SOURCE_TRANSFORM: std::sync::OnceLock<SourceTransform> = std::sync::OnceLock::new();

/// Sets the transform that rewrites each program in this process before it is
/// parsed. Returns `false` if a transform was set before.
pub fn set_source_transform(transform: SourceTransform) -> bool {
    SOURCE_TRANSFORM.set(transform).is_ok()
}

fn read_transformed<R: Read>(
    mut reader: R,
    transform: SourceTransform,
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
        |text| transform(&text),
    ))
}

pub(super) fn create_parser<R: Read>(
    r: R,
    parser_options: &brush_parser::ParserOptions,
) -> brush_parser::Parser<std::io::BufReader<R>> {
    let reader = std::io::BufReader::new(r);
    brush_parser::Parser::new(reader, parser_options)
}
