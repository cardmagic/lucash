use brush_parser::ast::{
    CaseClauseCommand, CaseItemPostAction, Command, CommandPrefixOrSuffixItem, CompoundCommand,
    CompoundList, FunctionDefinition, IoFileRedirectKind, IoFileRedirectTarget, IoRedirect,
    SimpleCommand,
};

use crate::{
    Diagnostic, Script,
    calls::Found,
    verify_encode::{Names, Sort, Term},
    verify_solver::{Answer, Solver},
    verify_subset::{command, words},
};

pub fn check(script: &Script<'_>, found: &Found<'_>, solver: &mut Solver) -> Vec<Diagnostic> {
    let mut checks = validators(script.name, found, solver);
    if checks.is_empty() || !lucash_syntax::typed_functions(script.source).is_empty() {
        checks.extend(crate::verify::below_strong(script.name, Some(solver)));
    }
    checks
}

fn validators(file: &str, found: &Found<'_>, solver: &mut Solver) -> Vec<Diagnostic> {
    let mut diagnostics = Vec::new();
    if found
        .functions
        .iter()
        .any(|function| matches!(function.fname.value.as_str(), "[" | "test" | "return"))
    {
        return diagnostics;
    }
    for function in &found.functions {
        if solver.unavailable {
            break;
        }
        let Some(validator) = Validator::extract(function) else {
            continue;
        };
        let names = Names::from([
            ("rejected".into(), Term::new(Sort::Text, "original")),
            ("accepted".into(), Term::new(Sort::Text, "padded")),
        ]);
        let answer = solver.check(&validator.query(), &names);
        if solver.unavailable {
            diagnostics.push(
                Diagnostic::in_file(
                    file,
                    "verification skipped: z3 not found or unavailable".into(),
                )
                .into_note(),
            );
            break;
        }
        diagnostics.push(validator.diagnostic(file, &function.fname.value, answer));
    }
    diagnostics
}

struct Validator {
    line: usize,
    column: usize,
    excluded: Vec<String>,
    comparison: String,
}

impl Validator {
    fn extract(function: &FunctionDefinition) -> Option<Self> {
        let CompoundCommand::BraceGroup(group) = &function.body.0 else {
            return None;
        };
        if function.body.1.is_some() {
            return None;
        }
        let (last, prefix) = group.list.0.split_last()?;
        let Command::Compound(CompoundCommand::CaseClause(case), None) = command(last).ok()? else {
            return None;
        };
        let subject = parameter(&case.value.value)?;
        match prefix {
            [] => {}
            [guard] if rejects_empty(command(guard).ok()?, subject) => {}
            _ => return None,
        }
        let (fallback, _) = case.cases.split_last()?;
        let [pattern] = fallback.patterns.as_slice() else {
            return None;
        };
        if pattern.value != "*" || !matches!(fallback.post_action, CaseItemPostAction::ExitCase) {
            return None;
        }
        let test = single(fallback.cmd.as_ref()?)?;
        let position = &test.word_or_name.as_ref()?.loc.as_ref()?.start;
        Some(Self {
            line: position.line,
            column: position.column,
            excluded: exclusions(case)?,
            comparison: comparison(test, subject)?,
        })
    }

    fn query(&self) -> String {
        let exclusions = self
            .excluded
            .iter()
            .map(|digits| format!("(distinct spelling \"{digits}\")"))
            .collect::<Vec<_>>()
            .join(" ");
        format!(
            r#"(declare-const original String)
(define-fun padded () String (str.++ "0" original))
(define-fun number () Int (str.to_int original))
(assert (<= 1 (str.len original) 8))
(assert (>= number 0))
(define-fun accepts ((spelling String)) Bool (and {} {exclusions}))
(assert (not (accepts original)))
(assert (accepts padded))"#,
            self.comparison
        )
    }

    fn diagnostic(&self, file: &str, function: &str, answer: Answer) -> Diagnostic {
        let at = |message| Diagnostic::at(file, self.line, self.column, message);
        match answer {
            Answer::Refuted(values) => at(format!(
                "adding a leading zero changes rejection to acceptance in `{function}` (counterexample: {values})"
            )),
            Answer::Proven => at(format!(
                "proven: `{function}` still rejects the input after adding one leading zero (1 to 8 decimal digits)"
            ))
            .into_note(),
            Answer::Unknown => at(format!(
                "verification skipped for `{function}`: inconclusive numeric validation check"
            ))
            .into_note(),
        }
    }
}

fn parameter(raw: &str) -> Option<&str> {
    let reference = raw.strip_prefix("\"$")?.strip_suffix('"')?;
    let name = reference
        .strip_prefix('{')
        .and_then(|inner| inner.strip_suffix('}'))
        .unwrap_or(reference);
    matches!(name.as_bytes(), [b'1'..=b'9']).then_some(name)
}

fn single(list: &CompoundList) -> Option<&SimpleCommand> {
    let [item] = list.0.as_slice() else {
        return None;
    };
    let Command::Simple(simple) = command(item).ok()? else {
        return None;
    };
    Some(simple)
}

fn rejects(list: &CompoundList) -> Option<()> {
    let (name, arguments) = words(single(list)?).ok()?;
    let [status] = arguments.as_slice() else {
        return None;
    };
    (name == "return" && status.parse::<u8>().ok()? > 0).then_some(())
}

fn rejects_empty(guard: &Command, subject: &str) -> bool {
    let Command::Compound(CompoundCommand::IfClause(branch), None) = guard else {
        return false;
    };
    let condition = single(&branch.condition).and_then(|simple| words(simple).ok());
    branch.elses.is_none() && rejects(&branch.then).is_some() && condition.is_some_and(|(name, args)| {
        matches!((name, args.as_slice()), ("[", ["-z", word, "]"]) | ("test", ["-z", word]) if parameter(word) == Some(subject))
    })
}

fn exclusions(case: &CaseClauseCommand) -> Option<Vec<String>> {
    let (_, guards) = case.cases.split_last()?;
    let mut digits_only = false;
    let mut literals = Vec::new();
    for guard in guards {
        if !matches!(guard.post_action, CaseItemPostAction::ExitCase) {
            return None;
        }
        rejects(guard.cmd.as_ref()?)?;
        for pattern in &guard.patterns {
            match pattern.value.as_str() {
                "*[!0-9]*" | "*[!0123456789]*" => digits_only = true,
                "-*" | "''" | "\"\"" => {}
                digits if decimal(digits) => literals.push(digits.to_owned()),
                _ => return None,
            }
        }
    }
    digits_only.then_some(literals)
}

fn decimal(text: &str) -> bool {
    (1..=9).contains(&text.len()) && text.bytes().all(|byte| byte.is_ascii_digit())
}

fn test_words(command: &SimpleCommand) -> Option<Vec<&str>> {
    use CommandPrefixOrSuffixItem::{IoRedirect as Redirect, Word as Argument};
    if command.prefix.is_some() {
        return None;
    }
    let items = command.suffix.as_ref()?.0.as_slice();
    let items = match items {
        [
            args @ ..,
            Redirect(IoRedirect::File(
                Some(2),
                IoFileRedirectKind::Write,
                IoFileRedirectTarget::Filename(path),
            )),
        ] if path.value == "/dev/null" => args,
        _ => items,
    };
    items
        .iter()
        .map(|item| match item {
            Argument(word) => Some(word.value.as_str()),
            Redirect(_)
            | CommandPrefixOrSuffixItem::AssignmentWord(..)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .collect()
}

fn comparison(command: &SimpleCommand, subject: &str) -> Option<String> {
    let name = command.word_or_name.as_ref()?.value.as_str();
    let arguments = test_words(command)?;
    let (left, operator, right) = match (name, arguments.as_slice()) {
        ("[", [left, operator, right, "]"]) | ("test", [left, operator, right]) => {
            (*left, *operator, *right)
        }
        _ => return None,
    };
    if parameter(left)? != subject {
        return None;
    }
    let relation = match operator {
        "-eq" => "=",
        "-ne" => "distinct",
        "-gt" => ">",
        "-ge" => ">=",
        "-lt" => "<",
        "-le" => "<=",
        _ => return None,
    };
    let bound = if parameter(right) == Some(subject) {
        "number".to_owned()
    } else if decimal(right) {
        right.parse::<u32>().ok()?.to_string()
    } else {
        return None;
    };
    Some(format!("({relation} number {bound})"))
}
