//! The entry points that take the text of a program: each runs the source
//! transform on the whole text, then gives the result to brush.

use brush_parser::{ParseError, ast::Program};

use crate::{ExecutionParameters, ExecutionResult, Shell, error, extensions::ShellExtensions};

impl<SE: ShellExtensions> Shell<SE> {
    /// Parses the given reader as a shell program. The source transform runs on the whole
    /// text first.
    pub fn parse<R: std::io::Read>(&self, reader: R) -> Result<Program, ParseError> {
        if super::super::source::source_transform().is_none() {
            return self.parse_bash_reader(reader);
        }
        let text = std::io::read_to_string(reader).map_err(|error| ParseError::Tokenizing {
            inner: error.into(),
            position: None,
        })?;
        self.parse_string(text)
    }

    /// Parses the given string as a shell program, returning the resulting Abstract Syntax Tree
    /// for the program. The source transform runs on the string first.
    pub fn parse_string<S: Into<String>>(
        &self,
        s: S,
    ) -> Result<brush_parser::ast::Program, brush_parser::ParseError> {
        let text = super::transform_string(self, s.into(), None);
        self.parse_bash_string(text)
    }

    /// Executes the given string as a shell program, returning the resulting exit status. The
    /// source transform runs on the whole string first.
    pub async fn run_string<S: Into<String>>(
        &mut self,
        command: S,
        source_info: &crate::SourceInfo,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        let text = super::transform_string(self, command.into(), None);
        self.run_bash_string(text, source_info, params).await
    }
}
