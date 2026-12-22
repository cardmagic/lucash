//! Read the translated command tree, rejecting shell effects and unmodeled control flow.

use crate::{
    calls::Found,
    verify_calls::Argument,
    verify_encode::{Checked, parse},
};
use brush_parser::ast::{
    AssignmentName, AssignmentValue, Command, CommandPrefixOrSuffixItem, CompoundCommand,
    CompoundList, CompoundListItem, IfClauseCommand, SeparatorOperator, SimpleCommand,
    SourceLocation,
};
use lucash_syntax::{
    contract::{BODY_PREFIX, Contract, Opening},
    expression::Expression,
};

pub enum Statement {
    Declare {
        name: String,
        kind: String,
        annotation: String,
        value: Expression,
    },
    Assign(String, String),
    Branch(Expression, Vec<Self>, Vec<Self>),
    Return(u8),
    Unsupported(&'static str),
    Call(crate::verify_calls::Call),
}

pub fn body(
    (contract, prefix_length): (&Contract, usize),
    found: &Found<'_>,
    signatures: &[lucash_syntax::TypedFunction],
) -> Checked<Vec<Statement>> {
    if signatures
        .iter()
        .any(|signature| signature.name == contract.name && signature.takes_empty.contains(&true))
    {
        return Err("optional parameter or default");
    }
    let Opening::Line(opening) = contract.opening else {
        return Err("no body");
    };
    let (prefix, line) = if contract.has_ensures() {
        (BODY_PREFIX, opening)
    } else {
        ("", contract.line)
    };
    let definition = found
        .functions
        .iter()
        .find(|definition| {
            definition.fname.value.strip_prefix(prefix) == Some(&contract.name)
                && definition
                    .fname
                    .loc
                    .as_ref()
                    .is_some_and(|span| span.start.line == line)
        })
        .ok_or("no matching body")?;
    let CompoundCommand::BraceGroup(group) = &definition.body.0 else {
        return Err("unsupported body");
    };
    if definition.body.1.is_some() {
        return Err("redirect");
    }
    Ok(statements(&group.list, opening, prefix_length))
}

fn statements(list: &CompoundList, opening: usize, prefix_length: usize) -> Vec<Statement> {
    list.0
        .iter()
        .filter(|item| {
            item.location().is_none_or(|span| {
                span.start.line > opening
                    || (span.start.line == opening && span.start.column > prefix_length)
            })
        })
        .map(statement)
        .collect()
}

pub const fn command(item: &CompoundListItem) -> Checked<&Command> {
    let CompoundListItem(list, SeparatorOperator::Sequence) = item else {
        return Err("background command");
    };
    let pipeline = &list.first;
    let [single] = pipeline.seq.as_slice() else {
        return Err("pipeline");
    };
    if pipeline.bang || pipeline.timed.is_some() || !list.additional.is_empty() {
        return Err("shell control flow");
    }
    Ok(single)
}

pub fn top_level(program: &brush_parser::ast::Program) -> Vec<Statement> {
    let mut body = Vec::new();
    for item in program.complete_commands.iter().flat_map(|list| &list.0) {
        match command(item) {
            Ok(Command::Function(_)) => continue,
            Ok(Command::Simple(simple))
                if words(simple).is_ok_and(|(name, _)| {
                    matches!(
                        name,
                        "__lucash_signature_define"
                            | "__lucash_export"
                            | "__lucash_type_alias"
                            | "__lucash_needs"
                    ) || (body.is_empty() && name == "__lucash_import")
                }) =>
            {
                continue;
            }
            _ => {}
        }
        body.push(statement(item));
    }
    body
}

fn statement(item: &CompoundListItem) -> Statement {
    supported(item).unwrap_or_else(Statement::Unsupported)
}

fn supported(item: &CompoundListItem) -> Checked<Statement> {
    match command(item)? {
        Command::Simple(simple) => simple_statement(simple),
        Command::Compound(CompoundCommand::IfClause(branch), None) => conditional(branch),
        Command::Compound(..) | Command::Function(_) => Err("unsupported command or loop"),
    }
}

fn conditional(branch: &IfClauseCommand) -> Checked<Statement> {
    let mut otherwise = Vec::new();
    for alternative in branch.elses.iter().flatten().rev() {
        let body = alternative.body.0.iter().map(statement).collect();
        otherwise = if let Some(test) = &alternative.condition {
            vec![Statement::Branch(condition(test)?, body, otherwise)]
        } else {
            body
        };
    }
    let then = branch.then.0.iter().map(statement).collect();
    Ok(Statement::Branch(
        condition(&branch.condition)?,
        then,
        otherwise,
    ))
}

fn condition(list: &CompoundList) -> Checked<Expression> {
    let [item] = list.0.as_slice() else {
        return Err("compound test");
    };
    let Command::Simple(simple) = command(item)? else {
        return Err("shell test");
    };
    let (name, arguments) = words(simple)?;
    let [test, _, _] = arguments.as_slice() else {
        return Err("shell test");
    };
    if name != "__lucash_condition" {
        return Err("shell test");
    }
    parse(&brush_parser::unquote_str(test))
}

pub fn words(simple: &SimpleCommand) -> Checked<(&str, Vec<&str>)> {
    if simple.prefix.is_some() {
        return Err("command prefix");
    }
    let name = simple.word_or_name.as_ref().ok_or("missing command")?;
    let arguments = simple
        .suffix
        .iter()
        .flat_map(|suffix| &suffix.0)
        .map(|item| {
            let CommandPrefixOrSuffixItem::Word(word) = item else {
                return Err("redirect or expansion");
            };
            Ok(word.value.trim_end_matches('\r'))
        })
        .collect::<Checked<_>>()?;
    Ok((name.value.trim_end_matches('\r'), arguments))
}

pub fn simple_statement(simple: &SimpleCommand) -> Checked<Statement> {
    if simple.word_or_name.is_none() {
        return assignment(simple);
    }
    let (command_name, words) = words(simple)?;
    match (command_name, words.as_slice()) {
        ("return", [code]) if code.bytes().all(|byte| byte.is_ascii_digit()) => Ok(
            Statement::Return(code.parse().map_err(|_| "invalid return status")?),
        ),
        ("__lucash_declare", [kind, target, annotation, value, _, _]) => {
            let value = parse(&brush_parser::unquote_str(value))?;
            if let Expression::FunctionCall { name, arguments } = value {
                return call(
                    simple,
                    name,
                    arguments.into_iter().map(Argument::Expression).collect(),
                );
            }
            Ok(Statement::Declare {
                name: (*target).to_owned(),
                kind: (*kind).to_owned(),
                annotation: brush_parser::unquote_str(annotation),
                value,
            })
        }
        _ => call(
            simple,
            command_name.to_owned(),
            words
                .into_iter()
                .map(|word| Argument::Word(word.to_owned()))
                .collect(),
        ),
    }
}

fn call(simple: &SimpleCommand, name: String, arguments: Vec<Argument>) -> Checked<Statement> {
    let start = &simple
        .word_or_name
        .as_ref()
        .and_then(|word| word.loc.as_ref())
        .ok_or("missing location")?
        .start;
    Ok(Statement::Call(crate::verify_calls::Call {
        name,
        line: start.line,
        column: start.column,
        arguments,
    }))
}

fn assignment(simple: &SimpleCommand) -> Checked<Statement> {
    let prefix = simple.prefix.as_ref().ok_or("missing assignment")?;
    let [CommandPrefixOrSuffixItem::AssignmentWord(assign, _)] = prefix.0.as_slice() else {
        return Err("compound assignment");
    };
    if simple.suffix.is_some() || assign.append {
        return Err("compound assignment");
    }
    let AssignmentName::VariableName(name) = &assign.name else {
        return Err("array assignment");
    };
    let AssignmentValue::Scalar(word) = &assign.value else {
        return Err("array value");
    };
    Ok(Statement::Assign(name.clone(), word.value.clone()))
}
