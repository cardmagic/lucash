//! Caller obligations use the path up to a call. A callee may change shell state.

use crate::{
    Diagnostic,
    located_contract::LocatedContract,
    verify,
    verify_encode::{Checked, Names, Sort, domain, encode},
    verify_paths::{Path, argument, membership},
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
pub struct Headers(BTreeMap<usize, (usize, usize)>);

impl Headers {
    pub fn restore_columns(&self, diagnostics: Vec<Diagnostic>) -> Vec<Diagnostic> {
        diagnostics
            .into_iter()
            .map(|report| self.original(report))
            .collect()
    }

    fn original(&self, report: Diagnostic) -> Diagnostic {
        if let Some((line, column)) = report.position()
            && let Some(&(translated, original)) = self.0.get(&line)
            && column > translated
        {
            return report.moved_to(line, original + (column - translated));
        }
        report
    }
}

pub fn callers(source: &str) -> (Vec<(Contract, usize)>, Headers) {
    let mut headers = Headers::default();
    let mut functions = contracts(source)
        .into_iter()
        .map(|contract| (contract, usize::MAX))
        .collect::<Vec<_>>();
    for (line, text) in source.lines().enumerate() {
        if !text.contains("function ") {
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
        headers
            .0
            .insert(signature.line, (translated, head.chars().count() + 1));
        functions.push((signature, translated));
    }
    (functions, headers)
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
            let (sort, choices) = domain(&parameter.type_name)?;
            let value = word.bind(path, sort)?;
            check_domain(path, &value.text, &choices, solver)?;
            names.insert(parameter.name.clone(), value);
        }
        Ok(names)
    }
}

fn check_domain(path: &Path, term: &str, choices: &[String], solver: &mut Solver) -> Checked<()> {
    if choices.iter().any(|choice| choice == term) {
        return Ok(());
    }
    let Some(constraint) = membership(term, choices) else {
        return Ok(());
    };
    let query = format!("{}(assert (not {constraint}))", path.assertions);
    if solver.check(&query, &Names::new()) != Answer::Proven {
        return Err("argument not proven to belong to literal domain");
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
