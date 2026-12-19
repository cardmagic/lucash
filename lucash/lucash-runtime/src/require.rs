//! The `__lucash_require` builtin.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::{
    contract::{ClauseNames, ClauseSite, holds},
    place::{Place, fail},
};

const USAGE: &str =
    "usage: __lucash_require FUNCTION LINE CLAUSE FILE CALL_FILE CALL_LINE [NAME:TYPE]...";

/// Checks a `requires` clause before the body of its function runs.
pub struct Require {
    function: String,
    line: String,
    clause: String,
    file: String,
    call_file: String,
    call_line: String,
    parameters: Vec<String>,
}

impl ParseArgs for Require {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: checks a requires clause of a lucash function"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [
            function,
            line,
            clause,
            file,
            call_file,
            call_line,
            parameters @ ..,
        ] = words.as_slice()
        else {
            return Err(UsageError::new(USAGE));
        };
        Ok(Self {
            function: function.clone(),
            line: line.clone(),
            clause: clause.clone(),
            file: file.clone(),
            call_file: call_file.clone(),
            call_line: call_line.clone(),
            parameters: parameters.to_vec(),
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Require {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.check(&context))
    }
}

impl Require {
    fn check<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let names = ClauseNames::of_parameters(context.shell, &self.parameters);
        match holds(&self.clause, &names) {
            Ok(true) => Ok(ExecutionResult::new(0)),
            Ok(false) => fail(context, &self.call_place(), &self.broken()),
            Err(message) => {
                let site = self.site();
                fail(context, &site.place(), &site.cannot_check(&message))
            }
        }
    }

    /// Returns the error for a call that breaks the clause.
    pub fn broken(&self) -> String {
        let place = if self.call_file == self.file {
            format!("line {}", self.line)
        } else {
            format!("{}:{}", self.file, self.line)
        };
        format!(
            "call of `{}` breaks `requires {}` ({place})",
            self.function, self.clause
        )
    }

    /// Returns the place of the call. The error is at the call, because the
    /// caller is at fault.
    pub fn call_place(&self) -> Place<'_> {
        Place {
            file: &self.call_file,
            line: &self.call_line,
        }
    }

    fn site(&self) -> ClauseSite<'_> {
        ClauseSite {
            function: &self.function,
            kind: "requires",
            clause: &self.clause,
            file: &self.file,
            line: &self.line,
        }
    }
}
