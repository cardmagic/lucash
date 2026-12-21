//! Execution support for shell.

use std::collections::HashMap;
use std::io::{BufRead, BufReader, Write as _};
use std::path::Path;

use brush_parser::ast::{Program, SourceLocation};

use crate::{
    ExecutionControlFlow, ExecutionParameters, ExecutionResult, SourceInfo,
    arithmetic::Evaluatable as _, callstack, error, interp::Execute as _, openfiles,
};

impl<SE: crate::extensions::ShellExtensions> crate::Shell<SE> {
    /// Returns the default execution parameters for this shell.
    pub fn default_exec_params(&self) -> ExecutionParameters {
        let mut params = ExecutionParameters::default();

        params.set_default_process_group_policy(self.options.enable_job_control);

        params
    }

    pub(super) async fn source_if_exists(
        &mut self,
        path: impl AsRef<Path>,
        params: &ExecutionParameters,
    ) -> Result<bool, error::Error> {
        let path = path.as_ref();
        if path.exists() {
            // TODO(startup): an `exit` in a startup file should end the shell, but
            // `load_config` has no way to tell its caller to stop; until it does, the
            // file's result is dropped. Tracked by the compat case "exit in an rc file
            // ends the shell".
            let _ = self
                .source_script(path, std::iter::empty::<String>(), params)
                .await?;
            Ok(true)
        } else {
            tracing::debug!("skipping non-existent file: {}", path.display());
            Ok(false)
        }
    }

    /// Source the given file as a shell script, returning the execution result.
    ///
    /// # Arguments
    ///
    /// * `path` - The path to the file to source.
    /// * `args` - The arguments to pass to the script as positional parameters.
    /// * `params` - Execution parameters.
    pub async fn source_script<S: Into<String>, P: AsRef<Path>, I: Iterator<Item = S>>(
        &mut self,
        path: P,
        args: I,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        self.parse_and_execute_script_file(
            path.as_ref(),
            args,
            params,
            callstack::ScriptCallType::Source,
        )
        .await
    }

    /// Source an already parsed program, as [`Self::source_script`] sources a file: in a
    /// script's call frame, with `args` as its positional parameters. A library sourced by
    /// many scripts then needs parsing only once.
    ///
    /// Parsing is the caller's job. A parse error never reaches this function, so it is not
    /// reported as fatal the way [`Self::source_script`] reports one. The program also keeps
    /// the [`Self::parser_options`] it was parsed with (e.g., extended globbing), so a cache
    /// of parsed programs should be keyed on them and any aliases used when parsing.
    ///
    /// # Arguments
    ///
    /// * `program` - The parsed program to run.
    /// * `source_info` - Where the program came from, for its call frame and errors.
    /// * `args` - The arguments to pass to the script as positional parameters.
    /// * `params` - Execution parameters.
    pub async fn source_program<S: Into<String>, I: Iterator<Item = S>>(
        &mut self,
        program: &brush_parser::ast::Program,
        source_info: &crate::SourceInfo,
        args: I,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        let call_type = callstack::ScriptCallType::Source;
        let mut script = self.enter_script(call_type, source_info, args.map(Into::into));
        let result = script
            .run_parsed_result(Ok(program), source_info, params)
            .await?;
        script.finish_script(call_type, result, params).await
    }

    /// Parse and execute the given file as a shell script, returning the execution result.
    ///
    /// # Arguments
    ///
    /// * `path` - The path to the file to source.
    /// * `args` - The arguments to pass to the script as positional parameters.
    /// * `params` - Execution parameters.
    /// * `call_type` - The type of script call being made.
    async fn parse_and_execute_script_file<
        S: Into<String>,
        P: AsRef<Path>,
        I: Iterator<Item = S>,
    >(
        &mut self,
        path: P,
        args: I,
        params: &ExecutionParameters,
        call_type: callstack::ScriptCallType,
    ) -> Result<ExecutionResult, error::Error> {
        let path = path.as_ref();
        tracing::debug!("sourcing: {}", path.display());

        let mut options = std::fs::File::options();
        options.read(true);

        let opened_file: openfiles::OpenFile = self
            .open_file(&options, path, params)
            .map_err(|e| error::ErrorKind::FailedSourcingFile(path.to_owned(), e))?;
        let opened_file = crate::lucash::transform_file(self, opened_file, path)
            .map_err(|e| error::ErrorKind::FailedSourcingFile(path.to_owned(), e))?;

        if opened_file.is_dir() {
            return Err(error::ErrorKind::FailedSourcingFile(
                path.to_owned(),
                std::io::Error::from(std::io::ErrorKind::IsADirectory),
            )
            .into());
        }

        let source_info = crate::SourceInfo::from(path.to_owned());
        let mut script = self.enter_script(call_type, &source_info, args.map(Into::into));
        let result = script
            .run_reader(BufReader::new(opened_file), &source_info, params)
            .await?;
        script.finish_script(call_type, result, params).await
    }

    /// Ends a script in its call frame: a sourced script runs the RETURN trap, and a `return`
    /// that ended the script is used up at the script's boundary. All other control flow is
    /// preserved.
    async fn finish_script(
        &mut self,
        call_type: callstack::ScriptCallType,
        mut result: ExecutionResult,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        // A sourced script runs the RETURN trap as it ends, in its own frame.
        if matches!(call_type, callstack::ScriptCallType::Source) {
            result = self.run_return_trap(result, params).await?;
        }

        if matches!(
            result.next_control_flow,
            ExecutionControlFlow::ReturnFromFunctionOrScript
        ) {
            result.next_control_flow = ExecutionControlFlow::Normal;
        }

        Ok(result)
    }

    /// Executes the given string as a shell program, returning the resulting exit status.
    ///
    /// # Arguments
    ///
    /// * `command` - The command to execute.
    /// * `source_info` - Information about the source of the command text.
    /// * `params` - Execution parameters.
    pub(crate) async fn run_bash_string<S: Into<String>>(
        &mut self,
        command: S,
        source_info: &crate::SourceInfo,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        let command = command.into();
        Box::pin(self.run_reader(command.as_bytes(), source_info, params)).await
    }

    /// Runs a program from a reader one complete command at a time, as bash does: each
    /// command runs before the lines after it are parsed, so that it can change how they parse.
    async fn run_reader(
        &mut self,
        mut reader: impl BufRead + Send,
        source_info: &crate::SourceInfo,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        let mut text = String::new();
        if let Err(error) = reader.read_to_string(&mut text) {
            let parse_error = brush_parser::ParseError::Tokenizing {
                inner: error.into(),
                position: None,
            };
            return self
                .run_parsed_result::<Program>(Err(parse_error), source_info, params)
                .await;
        }
        let line_starts: Vec<usize> = std::iter::once(0)
            .chain(text.match_indices('\n').map(|(index, _)| index + 1))
            .collect();
        let mut result = ExecutionResult::success();
        let mut line_offset = 0;

        while let Some(rest) = line_starts
            .get(line_offset)
            .and_then(|start| text.get(*start..))
            .filter(|rest| !rest.is_empty())
        {
            if self.options.print_shell_input_lines {
                return self
                    .run_lines(rest, line_offset, result, source_info, params)
                    .await;
            }
            let (program, end) = match self.parse_input(rest, line_offset) {
                Ok(program) => (program, None),
                Err(error) => match self.parse_before_error(rest, line_offset, &error) {
                    Some((program, end)) => (program, Some(end)),
                    None => {
                        return self
                            .run_lines(rest, line_offset, result, source_info, params)
                            .await;
                    }
                },
            };
            let next;
            (result, next) = self
                .run_commands(program, result, source_info, params)
                .await?;
            match next.or(end) {
                Some(next) if result.is_normal_flow() => line_offset = next,
                _ => break,
            }
        }
        Ok(result)
    }

    /// Runs the complete commands of a program one at a time. After a command that changes how
    /// the shell parses, it returns the line offset of the next command, to parse it again.
    async fn run_commands(
        &mut self,
        program: Program,
        mut result: ExecutionResult,
        source_info: &crate::SourceInfo,
        params: &ExecutionParameters,
    ) -> Result<(ExecutionResult, Option<usize>), error::Error> {
        let mut commands = program.complete_commands.into_iter().peekable();
        while let Some(command) = commands.next() {
            let state = self.parse_state();
            let end_line = command.location().map(|location| location.end.line);
            let here_doc = command.to_string().contains("<<");
            let program = Program {
                complete_commands: vec![command],
            };
            result = self
                .run_parsed_result(Ok(program), source_info, params)
                .await?;
            if !result.is_normal_flow() {
                break;
            }
            let next = commands.peek().and_then(SourceLocation::location);
            if self.parse_state() != state
                && let Some(end) = end_line
                && next.as_ref().is_none_or(|next| next.start.line > end)
                && let Some(line) = (!here_doc)
                    .then_some(end)
                    .or_else(|| next.map(|n| n.start.line - 1))
            {
                return Ok((result, Some(line)));
            }
        }
        Ok((result, None))
    }

    /// Returns what decides how the shell parses its input, and whether it prints its input.
    fn parse_state(
        &self,
    ) -> (
        brush_parser::ParserOptions,
        Option<HashMap<String, String>>,
        bool,
    ) {
        let aliases = self.options.expand_aliases.then(|| self.aliases().clone());
        let verbose = self.options.print_shell_input_lines;
        (self.parser_options(), aliases, verbose)
    }

    /// Parses the lines of `rest` before the line of its syntax error, if they hold only
    /// complete commands. Also returns the line offset of the line of the error.
    fn parse_before_error(
        &self,
        rest: &str,
        line_offset: usize,
        error: &brush_parser::ParseError,
    ) -> Option<(Program, usize)> {
        let (brush_parser::ParseError::ParsingNear(position)
        | brush_parser::ParseError::Tokenizing {
            position: Some(position),
            ..
        }) = error
        else {
            return None;
        };
        let count = position
            .line
            .checked_sub(line_offset + 1)
            .filter(|count| *count > 0)?;
        let end = rest.match_indices('\n').nth(count - 1)?.0;
        let before = rest.get(..=end)?;
        if before.trim_end_matches('\n').ends_with('\\') {
            return None;
        }
        let program = self.parse_input(before, line_offset).ok()?;
        Some((program, line_offset + count))
    }

    /// Runs the rest of the input one line at a time: each time the lines read so far form
    /// complete commands, it runs them.
    async fn run_lines(
        &mut self,
        rest: &str,
        mut line_offset: usize,
        mut result: ExecutionResult,
        source_info: &crate::SourceInfo,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        let mut input = String::new();
        let mut lines = rest.split_inclusive('\n').peekable();
        while let Some(line) = lines.next() {
            if self.options.print_shell_input_lines {
                let newline = if line.ends_with('\n') { "" } else { "\n" };
                let _ = std::write!(params.stderr(self), "{line}{newline}");
            }
            input.push_str(line);
            let eof = lines.peek().is_none();
            let parsed = self.parse_input(&input, line_offset);
            if !eof
                && (is_incomplete(&parsed)
                    || (parsed.is_ok()
                        && input
                            .strip_suffix('\n')
                            .filter(|input| input.ends_with('\\'))
                            .is_some_and(|input| {
                                is_incomplete(&self.parse_input(input, line_offset))
                            })))
            {
                continue;
            }
            let parsed = self.end_open_here_docs(parsed, &input, line_offset, params);
            if !parsed
                .as_ref()
                .is_ok_and(|program| program.complete_commands.is_empty())
            {
                // A syntax error ends the input, also when it doesn't end the shell.
                let failed = parsed.is_err();
                result = self.run_parsed_result(parsed, source_info, params).await?;
                if failed || !result.is_normal_flow() {
                    break;
                }
            }

            line_offset += input.bytes().filter(|b| *b == b'\n').count();
            input.clear();
        }
        Ok(result)
    }

    /// Ends each here doc that the end of the input leaves open, with a warning, so that its
    /// command runs.
    fn end_open_here_docs(
        &self,
        parsed: Result<brush_parser::ast::Program, brush_parser::ParseError>,
        input: &str,
        line_offset: usize,
        params: &ExecutionParameters,
    ) -> Result<brush_parser::ast::Program, brush_parser::ParseError> {
        let Err(brush_parser::ParseError::Tokenizing {
            inner: brush_parser::TokenizerError::UnterminatedHereDocuments(tags, _),
            ..
        }) = &parsed
        else {
            return parsed;
        };
        let warning = std::format!("here-document delimited by end-of-file (wanted {tags})");
        let _ = std::writeln!(params.stderr(self), "warning: {warning}");
        let ends: Vec<_> = (tags.split(", ").map(|tag| tag.trim_matches('`')))
            .map(brush_parser::unquote_str)
            .collect();
        let text = input.strip_suffix('\n').unwrap_or(input);
        self.parse_input(&std::format!("{text}\n{}\n", ends.join("\n")), line_offset)
    }

    /// Executes the given command, provided to a shell executable on the command
    /// line (i.e., via `-c`).
    ///
    /// It is expected that the shell will not be used for any further execution
    /// after this command; this function will perform any necessary shell exit
    /// handling.
    ///
    /// # Arguments
    ///
    /// * `command` - The command to execute.
    pub async fn run_dash_c_command<S: Into<String>>(
        &mut self,
        command: S,
    ) -> Result<ExecutionResult, error::Error> {
        self.start_command_string_mode();

        // Execute the command string.
        let params = self.default_exec_params();
        let source_info = SourceInfo::from("-c");
        let mut result = self.run_string(command, &source_info, &params).await?;

        self.end_command_string_mode()?;

        // Give the shell a chance to run on-exit tasks. An `exit` there sets the shell's
        // status; a failure there doesn't change the command's outcome.
        if let Ok(Some(status)) = self.run_exit_trap().await {
            result.exit_code = status.into();
        }

        Ok(result)
    }

    /// Executes the given script file, returning the resulting exit status.
    ///
    /// It is expected that the shell will not be used for any further execution
    /// after this command; this function will perform any necessary shell exit
    /// handling.
    ///
    /// # Arguments
    ///
    /// * `script_path` - The path to the script file to execute.
    /// * `args` - The arguments to pass to the script as positional parameters.
    pub async fn run_script<S: Into<String>, P: AsRef<Path>, I: Iterator<Item = S>>(
        &mut self,
        script_path: P,
        args: I,
    ) -> Result<ExecutionResult, error::Error> {
        let params = self.default_exec_params();
        let mut result = self
            .parse_and_execute_script_file(
                script_path.as_ref(),
                args,
                &params,
                callstack::ScriptCallType::Run,
            )
            .await?;

        // Give the shell a chance to run on-exit tasks. An `exit` there sets the shell's
        // status; a failure there doesn't change the script's outcome.
        if let Ok(Some(status)) = self.run_exit_trap().await {
            result.exit_code = status.into();
        }

        Ok(result)
    }

    /// Runs a parsed program, or reports the syntax error that parsing it failed with, and
    /// reports any error that running it returns.
    ///
    /// # Arguments
    ///
    /// * `parse_result` - The parsed program, or the error parsing it failed with.
    /// * `source_info` - Where the program came from, for its errors.
    /// * `params` - Execution parameters.
    pub async fn run_parsed_result<P: std::borrow::Borrow<brush_parser::ast::Program>>(
        &mut self,
        parse_result: Result<P, brush_parser::ParseError>,
        source_info: &crate::SourceInfo,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        // If parsing succeeded, run the program. If there's a parse error, it's fatal (per spec).
        let result = match parse_result {
            Ok(prog) => prog.borrow().execute(self, params).await,
            Err(parse_err) => {
                let err = error::Error::from(error::ErrorKind::ParseError(
                    parse_err,
                    source_info.clone(),
                ));
                // Outside POSIX mode, a syntax error in a sourced file fails only the source.
                if (self.in_sourced_script() || self.call_stack.in_eval())
                    && !self.options.posix_mode
                {
                    Err(err)
                } else {
                    Err(err.into_fatal())
                }
            }
        };

        // Report any errors.
        match result {
            Ok(result) => Ok(result),
            Err(err) if err.is_input_aborted_by_interrupt() => Err(err),
            Err(err) => {
                let _ = self.display_error(&mut params.stderr(self), &err);

                let result = err.into_result(self);
                self.set_last_exit_status(result.exit_code.into());

                Ok(result)
            }
        }
    }

    /// Runs the string of an `eval`. Outside POSIX mode, a syntax error in it fails only the
    /// `eval`, with status 2.
    pub async fn run_eval_string(
        &mut self,
        command: String,
        source_info: &crate::SourceInfo,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        let mut shell = self.enter_eval();
        shell.run_string(command, source_info, params).await
    }

    /// Executes the given parsed shell program, returning the resulting exit status.
    ///
    /// # Arguments
    ///
    /// * `program` - The program to execute.
    /// * `params` - Execution parameters.
    pub async fn run_program(
        &mut self,
        program: brush_parser::ast::Program,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        program.execute(self, params).await
    }

    /// Evaluate the given arithmetic expression, returning the result.
    pub fn eval_arithmetic(
        &mut self,
        expr: &brush_parser::ast::ArithmeticExpr,
    ) -> Result<i64, error::Error> {
        Ok(expr.eval(self)?)
    }
}

const fn is_incomplete(
    parsed: &Result<brush_parser::ast::Program, brush_parser::ParseError>,
) -> bool {
    match parsed {
        Err(brush_parser::ParseError::ParsingAtEndOfInput) => true,
        Err(brush_parser::ParseError::Tokenizing { inner, .. }) => inner.is_incomplete(),
        _ => false,
    }
}
