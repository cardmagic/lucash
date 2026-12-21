//! Opt-in proof obligations for strong files.

use crate::{
    Diagnostic, Level, Script,
    calls::Found,
    verify_encode::{Checked, Sort, encode, parse},
    verify_paths::{self, Path},
    verify_solver::{Answer, Solver},
    verify_subset,
};
use lucash_syntax::contract::{Clause, ClauseKind, Contract, contracts};

pub fn below_strong(file: &str, solver: Option<&mut Solver>) -> Vec<Diagnostic> {
    solver
        .into_iter()
        .map(|_| {
            Diagnostic::in_file(file, "verification skipped: needs # typed: strong".into())
                .into_note()
        })
        .collect()
}

fn shadowed(script: &Script<'_>, found: &Found<'_>) -> bool {
    let helper = |name: &str| {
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
        || crate::modules::imported_functions(script, found)
            .iter()
            .any(|function| helper(&function.name))
}

pub fn check(
    script: &Script<'_>,
    found: &Found<'_>,
    level: Level,
    solver: &mut Solver,
) -> Vec<Diagnostic> {
    if level != Level::Strong {
        return below_strong(script.name, Some(solver));
    }
    if shadowed(script, found) {
        return vec![
            Diagnostic::in_file(
                script.name,
                "verification skipped: a function shadows a shell helper".into(),
            )
            .into_note(),
        ];
    }
    let (aliases, _) = crate::aliases::collect(script, found);
    let signatures = lucash_syntax::typed_functions(script.source);
    let mut diagnostics = Vec::new();
    for contract in contracts(script.source)
        .into_iter()
        .filter(Contract::has_ensures)
    {
        if solver.unavailable {
            break;
        }
        let contract = crate::modules::in_aliases(&aliases, contract);
        match function(&contract, (found, &signatures), solver, script.name) {
            Ok(reports) => diagnostics.extend(reports),
            Err(reason) => diagnostics.push(
                Diagnostic::at(
                    script.name,
                    contract.line,
                    1,
                    format!("verification skipped for `{}`: {reason}", contract.name),
                )
                .into_note(),
            ),
        }
    }
    diagnostics
}

fn function(
    contract: &Contract,
    (found, signatures): (&Found<'_>, &[lucash_syntax::TypedFunction]),
    solver: &mut Solver,
    file: &str,
) -> Checked<Vec<Diagnostic>> {
    let body = verify_subset::body(contract, found, signatures)?;
    let paths = verify_paths::extract(contract, &body)?;
    let mut reports = Vec::new();
    for clause in contract
        .clauses
        .iter()
        .filter(|clause| clause.kind == ClauseKind::Ensures)
    {
        let answer = prove(&paths, clause, solver);
        if solver.unavailable {
            reports.push(
                Diagnostic::in_file(
                    file,
                    "verification skipped: z3 not found or unavailable".into(),
                )
                .into_note(),
            );
            break;
        }
        reports.push(report(file, contract, clause, &answer));
    }
    Ok(reports)
}

fn prove(paths: &[Path], clause: &Clause, solver: &mut Solver) -> Checked<Answer> {
    let expression = parse(&clause.expression)?;
    let mut answer = Answer::Proven;
    for path in paths {
        let predicate = encode(&expression, &path.names)?.require(Sort::Bool)?;
        let query = format!("{}(assert (not {predicate}))", path.assertions);
        match solver.check(&query) {
            Answer::Refuted => return Ok(Answer::Refuted),
            Answer::Unknown => answer = Answer::Unknown,
            Answer::Proven => {}
        }
    }
    Ok(answer)
}

fn report(
    file: &str,
    contract: &Contract,
    clause: &Clause,
    answer: &Checked<Answer>,
) -> Diagnostic {
    let at = |message| Diagnostic::at(file, clause.line, clause.column, message);
    let target = format!("`ensures {}` of `{}`", clause.expression, contract.name);
    match answer {
        Ok(Answer::Proven) => at(format!(
            "proven {target} (exact reals, excluding runtime rounding and overflow)"
        ))
        .into_note(),
        Ok(Answer::Refuted) => at(format!("cannot prove {target}")),
        Ok(Answer::Unknown) => at(format!(
            "verification skipped for {target}: inconclusive solver response"
        ))
        .into_note(),
        Err(reason) => at(format!("verification skipped for {target}: {reason}")).into_note(),
    }
}
