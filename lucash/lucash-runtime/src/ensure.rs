//! The `__lucash_ensure` builtin.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::{
    contract::{ClauseNames, ClauseSite, holds},
    place::fail,
};

const USAGE: &str =
    "usage: __lucash_ensure FUNCTION STATUS RETURN_TYPE FILE [NAME:TYPE]... -- [LINE CLAUSE]...";

/// Checks the `ensures` clauses of a function after its body returns. If
/// each clause holds, it returns the status of the body.
pub struct Ensure {
    function: String,
    status: u8,
    return_type: String,
    file: String,
    parameters: Vec<String>,
    clauses: Vec<(String, String)>,
}

impl ParseArgs for Ensure {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: checks the ensures clauses of a lucash function"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let usage = || UsageError::new(USAGE);
        let [function, status, return_type, file, rest @ ..] = words.as_slice() else {
            return Err(usage());
        };
        let separator = rest
            .iter()
            .position(|word| word == "--")
            .ok_or_else(usage)?;
        let (parameters, clause_words) = rest.split_at(separator);
        Ok(Self {
            function: function.clone(),
            status: status.parse().map_err(|_error| usage())?,
            return_type: return_type.clone(),
            file: file.clone(),
            parameters: parameters.to_vec(),
            clauses: pairs(clause_words.get(1..).unwrap_or_default()).ok_or_else(usage)?,
        })
    }
}

/// Returns the words as pairs of a line and a clause, or `None` for an odd
/// number of words.
fn pairs(words: &[String]) -> Option<Vec<(String, String)>> {
    let (chunks, remainder) = words.as_chunks::<2>();
    remainder.is_empty().then(|| {
        chunks
            .iter()
            .map(|[line, clause]| (line.clone(), clause.clone()))
            .collect()
    })
}

impl<SE: ShellExtensions> Builtin<SE> for Ensure {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.check(&context))
    }
}

impl Ensure {
    fn check<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let output = context
            .shell
            .builtin_state::<crate::capture::CapturedOutput>()
            .map(|captured| captured.0.as_str());
        let return_type = crate::type_alias::resolved_text(context.shell, &self.return_type);
        let names = ClauseNames::of_parameters(context.shell, &self.parameters).with_outcome(
            &self.status.to_string(),
            &return_type,
            output,
        );
        for (line, clause) in &self.clauses {
            let site = ClauseSite {
                function: &self.function,
                kind: "ensures",
                clause,
                file: &self.file,
                line,
            };
            match holds(clause, &names) {
                Ok(true) => {}
                Ok(false) => return fail(context, &site.place(), &self.broken(&site)),
                Err(message) => return fail(context, &site.place(), &site.cannot_check(&message)),
            }
        }
        Ok(ExecutionResult::new(self.status))
    }

    /// Returns the error for a body that breaks the clause. The error is at
    /// the clause, because the function is at fault.
    fn broken(&self, site: &ClauseSite<'_>) -> String {
        format!(
            "`{}` breaks `ensures {}` (status {})",
            self.function, site.clause, self.status
        )
    }
}
