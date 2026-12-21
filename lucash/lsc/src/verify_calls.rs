//! Caller obligations use the path up to a call. A callee may change shell state.

use crate::{
    Diagnostic,
    located_contract::LocatedContract,
    verify,
    verify_domain::{Domain, domain},
    verify_encode::{Checked, Names, Sort, encode},
    verify_paths::{Path, argument},
    verify_solver::{Answer, Solver},
};
use lucash_syntax::contract::{Clause, ClauseKind, Contract, Opening, contracts};
use std::collections::BTreeMap;

#[derive(Clone)]
pub enum Argument {
    Expression(lucash_syntax::expression::Expression),
    Word(String),
}

#[derive(Clone)]
pub struct Call {
    pub line: usize,
    pub column: usize,
    pub name: String,
    pub arguments: Vec<Argument>,
}

#[derive(Default)]
pub struct Columns(BTreeMap<(usize, usize), usize>);

impl Columns {
    fn record(&mut self, line: usize, (mut translated, mut original): (usize, usize), body: &str) {
        if translated != original {
            self.0.insert((line, translated), original);
        }
        let mut copied = 0;
        for edit in lucash_syntax::typed_local_edits(body) {
            let Some(before) = body.get(copied..edit.start) else {
                break;
            };
            let Some(replaced) = body.get(edit.start..edit.end) else {
                break;
            };
            let unchanged = before.chars().count();
            original += unchanged + replaced.chars().count();
            translated += unchanged + edit.text.chars().count();
            self.0.insert((line, translated), original);
            copied = edit.end;
        }
    }

    pub fn restore_columns(&self, diagnostics: Vec<Diagnostic>) -> Vec<Diagnostic> {
        diagnostics
            .into_iter()
            .map(|report| self.original(report))
            .collect()
    }

    fn original(&self, report: Diagnostic) -> Diagnostic {
        if let Some((line, column)) = report.position()
            && let Some((&(_, translated), &original)) =
                self.0.range((line, 0)..(line, column)).next_back()
        {
            return report.moved_to(line, original + (column - translated));
        }
        report
    }
}

pub fn callers(source: &str) -> (Vec<(Contract, usize)>, Columns) {
    let mut columns = Columns::default();
    let mut functions = contracts(source)
        .into_iter()
        .map(|contract| (contract, usize::MAX))
        .collect::<Vec<_>>();
    for (line, text) in source.lines().enumerate() {
        if !text.contains("function ") {
            columns.record(line + 1, (0, 0), text);
            continue;
        }
        let Some((head, mut signature)) = text.match_indices('{').find_map(|(index, _)| {
            let prefix = text.get(..index)?;
            let signature = contracts(prefix.trim_end()).into_iter().next()?;
            Some((prefix, signature))
        }) else {
            continue;
        };
        signature.line = line + 1;
        signature.opening = Opening::Line(line + 1);
        let prefix = lucash_syntax::translate(&format!("{head}{{"));
        let translated = prefix.trim_end().chars().count();
        let body = text.get(head.len() + 1..).unwrap_or_default();
        columns.record(signature.line, (translated, head.chars().count() + 1), body);
        functions.push((signature, translated));
    }
    (functions, columns)
}

pub fn top_level(
    file: &str,
    program: &brush_parser::ast::Program,
    contracts: &[LocatedContract],
    solver: &mut Solver,
) -> Vec<Diagnostic> {
    let body = crate::verify_subset::top_level(program);
    let Ok(paths) = crate::verify_paths::walk(vec![Path::default()], &body) else {
        return Vec::new();
    };
    check(file, &paths, contracts, solver)
}

pub fn skips(
    file: &str,
    found: &crate::calls::Found<'_>,
    contracts: &[LocatedContract],
    reports: &mut Vec<Diagnostic>,
) {
    let checked: std::collections::BTreeSet<_> =
        reports.iter().filter_map(Diagnostic::position).collect();
    for command in &found.commands {
        let Some(name) = &command.word_or_name else {
            continue;
        };
        let Some(location) = &name.loc else { continue };
        let start = &location.start;
        if checked.contains(&(start.line, start.column)) {
            continue;
        }
        let called = match crate::verify_subset::simple_statement(command) {
            Ok(crate::verify_subset::Statement::Call(call)) => call.name,
            _ => name.value.trim_end_matches('\r').to_owned(),
        };
        if contracts.iter().any(|callee| {
            callee.contract.name == called
                && callee
                    .contract
                    .clauses
                    .iter()
                    .any(|clause| clause.kind == ClauseKind::Requires)
        }) {
            reports.push(
                Diagnostic::at(
                    file,
                    start.line,
                    start.column,
                    format!(
                        "verification skipped for call of `{called}`: outside a supported pure path"
                    ),
                )
                .into_note(),
            );
        }
    }
}

fn grouped(paths: &[Path]) -> BTreeMap<(usize, usize), (&Call, Vec<&Path>)> {
    let mut calls = BTreeMap::new();
    for path in paths {
        if let Some(call) = &path.call {
            calls
                .entry((call.line, call.column))
                .or_insert_with(|| (call, Vec::new()))
                .1
                .push(path);
        }
    }
    calls
}

pub fn check(
    file: &str,
    paths: &[Path],
    contracts: &[LocatedContract],
    solver: &mut Solver,
) -> Vec<Diagnostic> {
    let mut reports = Vec::new();
    for (position, (call, states)) in grouped(paths) {
        let Some(callee) = contracts
            .iter()
            .find(|located| located.contract.name == call.name)
        else {
            continue;
        };
        let partial = paths.iter().any(|path| path.missed.contains(&position));
        for clause in callee
            .contract
            .clauses
            .iter()
            .filter(|clause| clause.kind == ClauseKind::Requires)
        {
            let answer = call.prove(&states, (&callee.contract, clause), solver);
            if solver.unavailable {
                return reports;
            }
            let target = format!(
                "`requires {}` at call of `{}` ({})",
                clause.expression,
                call.name,
                callee.location(clause)
            );
            if partial {
                let skipped = Err("an earlier effect or unsupported statement on another path");
                reports.push(verify::report(file, position, &target, &skipped));
            }
            if !partial || matches!(answer, Ok(Answer::Refuted(_))) {
                reports.push(verify::report(file, position, &target, &answer));
            }
        }
    }
    reports
}

impl Call {
    fn prove(
        &self,
        paths: &[&Path],
        (callee, clause): (&Contract, &Clause),
        solver: &mut Solver,
    ) -> Checked<Answer> {
        verify::combine(paths.iter().map(|path| {
            let mut state = (**path).clone();
            let names = self.bind(callee, &mut state, solver)?;
            verify::query(&state, &names, clause, solver)
        }))
    }

    fn bind(&self, callee: &Contract, path: &mut Path, solver: &mut Solver) -> Checked<Names> {
        if self.arguments.len() != callee.parameters.len() {
            return Err("call arity");
        }
        let mut names = Names::new();
        for (parameter, word) in callee.parameters.iter().zip(&self.arguments) {
            if parameter.rest || parameter.default.is_some() {
                return Err("rest or default argument");
            }
            let domain = domain(&parameter.type_name)?;
            let value = word.bind(path, domain.sort)?;
            if domain.integer && !value.integer {
                return Err(domain.error());
            }
            check_domain(path, &value.text, &domain, solver)?;
            names.insert(parameter.name.clone(), value);
        }
        Ok(names)
    }
}

fn check_domain(path: &Path, term: &str, domain: &Domain, solver: &mut Solver) -> Checked<()> {
    let Some(constraint) = domain.constraint(term) else {
        return Ok(());
    };
    let query = format!("{}(assert (not {constraint}))", path.assertions);
    if solver.check(&query, &Names::new()) != Answer::Proven {
        return Err(domain.error());
    }
    Ok(())
}

impl Argument {
    fn bind(&self, path: &mut Path, sort: Sort) -> Checked<crate::verify_encode::Term> {
        let value = match self {
            Self::Word(text) => return argument(text, sort, &path.names),
            Self::Expression(value) => value,
        };
        let term = encode(value, &path.names, &mut path.assertions)?;
        if term.sort != sort || sort == Sort::Null {
            return Err("argument conversion");
        }
        Ok(term)
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn restores_columns_after_inline_declarations() {
        for line in [
            "function test(n: number): boolean { local x: string = \"é\"; need 1; local y: number = 1; need 2; }",
            "    local x: string = \"é\"; need 1; local y: number = 1; need 2",
        ] {
            let (_, columns) = super::callers(line);
            let translated = lucash_syntax::translate(line);
            for call in ["need 1", "need 2"] {
                let column = |source: &str| source.split_once(call).unwrap().0.chars().count() + 1;
                let report =
                    crate::Diagnostic::at("test.lsh", 1, column(&translated), String::new());
                assert_eq!(columns.original(report).position(), Some((1, column(line))));
            }
        }
    }
}
