//! Opt-in checks for Bash validators and strong contracts.

use crate::{
    Diagnostic, Level, Script, basic,
    calls::Found,
    located_contract::LocatedContract,
    verify_calls,
    verify_encode::{Checked, Names, Sort, encode, parse},
    verify_paths::{self, Path},
    verify_solver::{Answer, Solver},
    verify_subset,
};
use lucash_syntax::contract::{Clause, ClauseKind, Contract};

pub fn below_strong(file: &str, solver: Option<&mut Solver>) -> Vec<Diagnostic> {
    solver
        .into_iter()
        .map(|_| {
            Diagnostic::in_file(file, "verification skipped: needs # typed: strong".into())
                .into_note()
        })
        .collect()
}

fn shadowed(imports: &[lucash_syntax::TypedFunction], found: &Found<'_>, level: Level) -> bool {
    let helper = |name: &str| {
        if level != Level::Strong {
            return matches!(name, "[" | "test" | "return");
        }
        matches!(name, "return" | "local")
            || (name.starts_with("__lucash_")
                && !name.starts_with(lucash_syntax::contract::BODY_PREFIX)
                && !name.starts_with(lucash_syntax::BLOCK_PREFIX)
                && !name.contains('.'))
    };
    found
        .functions
        .iter()
        .any(|definition| helper(&definition.fname.value))
        || imports.iter().any(|function| helper(&function.name))
}

pub fn check(
    script: &Script<'_>,
    (found, program): (&Found<'_>, &brush_parser::ast::Program),
    level: Level,
    solver: &mut Solver,
) -> Vec<Diagnostic> {
    let mut imported = crate::modules::imported_functions(script, found);
    imported.extend(crate::wasm_imports::collect(script, found).functions);
    if shadowed(&imported, found, level) {
        return vec![
            Diagnostic::in_file(
                script.name,
                "verification skipped: a function shadows a shell helper".into(),
            )
            .into_note(),
        ];
    }
    if level != Level::Strong {
        return crate::verify_bash::check(script, found, solver);
    }
    if solver.unavailable {
        return Vec::new();
    }
    let (aliases, _) = crate::aliases::collect(script, found);
    let contracts = basic::source_contracts(script, found, &imported, &aliases);
    let (mut diagnostics, columns) = functions(script, found, (&aliases, &contracts), solver);
    if !solver.unavailable {
        diagnostics.extend(verify_calls::top_level(
            script.name,
            program,
            &contracts,
            solver,
        ));
    }
    if solver.unavailable {
        diagnostics.push(
            Diagnostic::in_file(
                script.name,
                "verification skipped: z3 not found or unavailable".into(),
            )
            .into_note(),
        );
    } else {
        verify_calls::skips(script.name, found, &contracts, &mut diagnostics);
    }
    columns.restore_columns(diagnostics)
}

fn functions(
    script: &Script<'_>,
    found: &Found<'_>,
    (aliases, contracts): (&crate::aliases::Aliases, &[LocatedContract]),
    solver: &mut Solver,
) -> (Vec<Diagnostic>, verify_calls::Columns) {
    let signatures = lucash_syntax::typed_functions(script.source);
    let mut diagnostics = Vec::new();
    let (callers, columns) = verify_calls::callers(script.source);
    for (contract, prefix_length) in callers {
        if solver.unavailable {
            break;
        }
        let contract = crate::modules::in_aliases(aliases, contract);
        let extracted = verify_subset::body((&contract, prefix_length), found, &signatures)
            .and_then(|body| verify_paths::extract(&contract, &body));
        match extracted {
            Ok(paths) => {
                diagnostics.extend(proofs((script.name, &contract), &paths, contracts, solver));
            }
            Err(reason) if contract.has_ensures() => {
                diagnostics.push(skipped(script.name, &contract, reason));
            }
            Err(_) => {}
        }
    }
    (diagnostics, columns)
}

fn skipped(file: &str, contract: &Contract, reason: &str) -> Diagnostic {
    Diagnostic::at(
        file,
        contract.line,
        1,
        format!("verification skipped for `{}`: {reason}", contract.name),
    )
    .into_note()
}

fn proofs(
    (file, contract): (&str, &Contract),
    paths: &[Path],
    contracts: &[LocatedContract],
    solver: &mut Solver,
) -> Vec<Diagnostic> {
    let mut reports = verify_calls::check(file, paths, contracts, solver);
    let reason = paths.iter().find_map(|path| {
        path.skipped.or_else(|| {
            path.call
                .as_ref()
                .map(|_| "body contains a call or external command")
        })
    });
    if let Some(reason) = reason {
        if contract.has_ensures() {
            reports.push(skipped(file, contract, reason));
        }
        return reports;
    }
    for clause in contract
        .clauses
        .iter()
        .filter(|clause| clause.kind == ClauseKind::Ensures)
    {
        let answer = prove(paths, clause, solver);
        if solver.unavailable {
            break;
        }
        let target = format!("`ensures {}` of `{}`", clause.expression, contract.name);
        reports.push(report(file, (clause.line, clause.column), &target, &answer));
    }
    reports
}

fn prove(paths: &[Path], clause: &Clause, solver: &mut Solver) -> Checked<Answer> {
    combine(
        paths
            .iter()
            .map(|path| query(path, &path.names, clause, solver)),
    )
}

pub fn combine(answers: impl Iterator<Item = Checked<Answer>>) -> Checked<Answer> {
    let mut outcome = Ok(Answer::Proven);
    for answer in answers {
        match answer {
            Ok(Answer::Refuted(_)) => return answer,
            Ok(Answer::Proven) => {}
            Ok(Answer::Unknown) | Err(_) => {
                if outcome.is_ok() {
                    outcome = answer;
                }
            }
        }
    }
    outcome
}

pub fn query(path: &Path, names: &Names, clause: &Clause, solver: &mut Solver) -> Checked<Answer> {
    let mut query = path.assertions.clone();
    let predicate = encode(&parse(&clause.expression)?, names, &mut query)?.require(Sort::Bool)?;
    Ok(solver.check(&format!("{query}(assert (not {predicate}))"), &path.names))
}

pub fn report(
    file: &str,
    (line, column): (usize, usize),
    target: &str,
    answer: &Checked<Answer>,
) -> Diagnostic {
    let at = |message| Diagnostic::at(file, line, column, message);
    match answer {
        Ok(Answer::Proven) => at(format!(
            "proven {target} (exact reals, excluding runtime rounding and overflow)"
        ))
        .into_note(),
        Ok(Answer::Refuted(model)) if model.is_empty() => {
            at(format!("cannot prove {target} (exact reals)"))
        }
        Ok(Answer::Refuted(model)) => at(format!(
            "cannot prove {target} (exact reals); counterexample: {model}"
        )),
        Ok(Answer::Unknown) => at(format!(
            "verification skipped for {target}: inconclusive solver response"
        ))
        .into_note(),
        Err(reason) => at(format!("verification skipped for {target}: {reason}")).into_note(),
    }
}

#[cfg(test)]
mod tests {
    use super::{Answer, combine};

    #[test]
    fn keep_the_first_error_until_a_counterexample_is_found() {
        let skipped = [
            Ok(Answer::Unknown),
            Err("first"),
            Err("second"),
            Ok(Answer::Unknown),
        ];
        assert_eq!(combine(skipped.into_iter()), Err("first"));
        let failure = [Err("first"), Ok(Answer::Refuted("x=1".to_owned()))];
        assert_eq!(
            combine(failure.into_iter()),
            Ok(Answer::Refuted("x=1".to_owned()))
        );
    }
}
