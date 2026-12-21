//! The `__lucash_ensure` builtin.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::{
    contract::{ClauseNames, ClauseSite, holds},
    place::{Place, fail},
};

const USAGE: &str =
    "usage: __lucash_ensure FUNCTION RETURN_TYPE FILE [NAME:TYPE]... -- [LINE CLAUSE]...";

/// Checks the `ensures` clauses of a function after its body returns. If
/// each clause holds, it returns the status of the body.
pub struct Ensure {
    function: String,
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
        let [function, return_type, file, rest @ ..] = words.as_slice() else {
            return Err(usage());
        };
        let separator = rest
            .iter()
            .position(|word| word == "--")
            .ok_or_else(usage)?;
        let (parameters, clause_words) = rest.split_at(separator);
        Ok(Self {
            function: function.clone(),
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
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        let outcome = context
            .state_mut::<crate::run_body::Pending>()
            .take(&self.function);
        std::future::ready(outcome.map_or_else(
            || self.unavailable(&context, "no matching body outcome"),
            |outcome| {
                let mut result = self.check(&context, &outcome)?;
                if matches!(outcome.flow, brush_core::ExecutionControlFlow::ExitShell) {
                    result.next_control_flow = outcome.flow;
                }
                Ok(result)
            },
        ))
    }
}

impl Ensure {
    fn check<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
        outcome: &crate::run_body::Outcome,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let output = match &outcome.output {
            Ok(value) => value.as_deref(),
            Err(error) => return self.unavailable(context, error),
        };
        let return_type = crate::type_alias::resolved_text(context.shell, &self.return_type);
        let names = ClauseNames::of_parameters(context.shell, &self.parameters).with_outcome(
            &outcome.status.to_string(),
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
                Ok(false) => {
                    return fail(context, &site.place(), &self.broken(&site, outcome.status));
                }
                Err(message) => return fail(context, &site.place(), &site.cannot_check(&message)),
            }
        }
        let mut result = ExecutionResult::new(outcome.status);
        result.next_control_flow = outcome.flow;
        Ok(result)
    }

    fn unavailable<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
        error: &str,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let line = self.clauses.first().map_or("1", |(line, _)| line.as_str());
        let place = Place {
            file: &self.file,
            line,
        };
        fail(context, &place, &format!("`{}` {error}", self.function))
    }

    /// Returns the error for a body that breaks the clause. The error is at
    /// the clause, because the function is at fault.
    fn broken(&self, site: &ClauseSite<'_>, status: u8) -> String {
        format!(
            "`{}` breaks `ensures {}` (status {})",
            self.function, site.clause, status
        )
    }
}
