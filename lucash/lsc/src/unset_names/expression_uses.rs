//! The reads of names in lucash expressions: the value of each `const` and
//! `var`, and each `if`, `else if`, and `while` condition. A contract
//! clause has its own check of names. A name in a command of a template,
//! such as `"$(ping "$host")"`, is a bash read.

use std::collections::BTreeMap;

use lucash_syntax::expression::{self, Expression, TemplatePart};

use super::{
    name_uses::{Form, Place, Read, Uses},
    word_uses::substitution_uses,
};
use crate::{
    calls::{Found, LastPipe},
    contract_names::free_names,
    strict_reads::is_environment_name,
};

/// Returns the reads in the lucash expressions of a script, each at the
/// place of its name in the source. The value of a `const` or `var` with a
/// type declares each environment variable that it reads, as the value of
/// a typed `local` does. A value or a condition that lsc cannot parse makes
/// the uses unreadable.
pub fn expression_uses(found: &Found<'_>, source: &str, pipeline: LastPipe) -> Uses {
    let lines: Vec<&str> = source.lines().collect();
    let mut uses = Uses::with(pipeline);
    for value in declared_values(found) {
        let Ok(parsed) = expression::parse(&value.text) else {
            uses.unreadable = true;
            continue;
        };
        {
            let start = value_start(&lines, &value);
            expression_reads(&parsed, (&value.text, start), &mut uses);
            let inputs = free_names(&parsed, &[])
                .into_iter()
                .filter(|name| value.typed && is_environment_name(name));
            for name in inputs {
                uses.set(&name);
            }
        }
    }
    for site in lucash_syntax::conditions(source) {
        let Ok(parsed) = expression::parse(&site.expression) else {
            uses.unreadable = true;
            continue;
        };
        let start = Start::Exact(Place {
            line: site.line,
            column: site.column,
        });
        expression_reads(&parsed, (&site.expression, start), &mut uses);
    }
    uses
}

/// Where the text of an expression starts in the source.
#[derive(Clone, Copy)]
enum Start {
    /// The first character of the text.
    Exact(Place),
    /// A place before the text on its first line, such as the start of
    /// the declaration.
    Near(Place),
}

/// Returns where the value of a declaration starts: the last place of its
/// first line in the line of the declaration, because the value ends the
/// line.
fn value_start(lines: &[&str], value: &Value) -> Start {
    let line = lines.get(value.place.line.saturating_sub(1)).copied();
    let first = value.text.lines().next().unwrap_or_default();
    let before = line
        .filter(|_line| !first.trim().is_empty())
        .and_then(|line| line.rfind(first).and_then(|start| line.get(..start)));
    before.map_or(Start::Near(value.place), |before| {
        Start::Exact(Place {
            line: value.place.line,
            column: before.chars().count() + 1,
        })
    })
}

/// The value of a `const` or `var`.
struct Value {
    /// The start of the declaration.
    place: Place,
    /// The text of the expression.
    text: String,
    /// `true` if the declaration has a type.
    typed: bool,
}

/// Returns the value of each `const` and `var`:
/// `__lucash_declare KIND NAME TYPE VALUE …`.
fn declared_values(found: &Found<'_>) -> Vec<Value> {
    found
        .commands
        .iter()
        .filter_map(|command| {
            let name = command.word_or_name.as_ref()?;
            if name.value != "__lucash_declare" {
                return None;
            }
            let start = &name.loc.as_ref()?.start;
            let mut words = crate::arguments(command).skip(2);
            let type_text = brush_parser::unquote_str(&words.next()?.value);
            let value = words.next()?;
            Some(Value {
                place: Place {
                    line: start.line,
                    column: start.column,
                },
                text: brush_parser::unquote_str(&value.value),
                typed: !type_text.is_empty(),
            })
        })
        .collect()
}

fn expression_reads(expression: &Expression, (text, start): (&str, Start), uses: &mut Uses) {
    let names = free_names(expression, &[]);
    let offsets = name_places(text, &names);
    let mut seen: BTreeMap<&str, usize> = BTreeMap::new();
    for (name, offset) in names.iter().zip(offsets) {
        let skip = seen.entry(name).or_default();
        let read = match (start, offset) {
            (Start::Exact(place), Some(offset)) => Read {
                name: name.clone(),
                place: place.after(&text.chars().take(offset).collect::<String>()),
                form: Form::Expression,
                skip: 0,
            },
            (Start::Exact(place) | Start::Near(place), _) => Read {
                name: name.clone(),
                place,
                form: Form::Expression,
                skip: *skip,
            },
        };
        *skip += 1;
        uses.reads.push(read);
    }
    command_reads(expression, (text, start), uses);
}

/// Adds the uses of each command in the templates of an expression, at the
/// place of the command text. Each command starts after the command before
/// it, so two commands with the same text get two places. The places are in
/// the source, not in the translated bash, so each read has the form of a
/// read in an expression.
fn command_reads(expression: &Expression, (text, start): (&str, Start), uses: &mut Uses) {
    let mut from = 0;
    for command in commands(expression) {
        let found = match start {
            Start::Exact(place) => text
                .get(from..)
                .and_then(|rest| rest.find(command))
                .map(|found| (place, from + found)),
            Start::Near(_) => None,
        };
        let (Start::Exact(near) | Start::Near(near)) = start;
        let place = found.map_or(near, |(place, index)| {
            from = index + command.len();
            place.after(text.get(..index).unwrap_or_default())
        });
        let mut inner = Uses::with(uses.pipeline);
        substitution_uses(command, place, &mut inner);
        for read in &mut inner.reads {
            read.form = Form::Expression;
        }
        uses.extend(inner);
    }
}

/// Returns the offset in the text of each free name, in order. The parser
/// gives the place of each name that the expression reads, also of an
/// arrow parameter in its body, so each free name takes the next place
/// with its name.
fn name_places(text: &str, names: &[String]) -> Vec<Option<usize>> {
    let characters: Vec<char> = text.chars().collect();
    let offsets = expression::name_offsets(text).unwrap_or_default();
    let mut next = 0;
    names
        .iter()
        .map(|name| {
            let (index, offset) = offsets
                .iter()
                .enumerate()
                .skip(next)
                .find(|(_index, offset)| name_at(&characters, **offset) == *name)?;
            next = index + 1;
            Some(*offset)
        })
        .collect()
}

/// Returns the name that starts at an offset of the text.
fn name_at(characters: &[char], offset: usize) -> String {
    characters
        .iter()
        .skip(offset)
        .take_while(|character| **character == '_' || character.is_ascii_alphanumeric())
        .collect()
}

/// Returns the text of each command in the templates of an expression, in
/// source order.
fn commands(expression: &Expression) -> Vec<&str> {
    let Expression::Template(parts) = expression else {
        return expression
            .children()
            .into_iter()
            .flat_map(commands)
            .collect();
    };
    parts
        .iter()
        .flat_map(|part| match part {
            TemplatePart::Command(command) => vec![command.as_str()],
            TemplatePart::Expression(inner) => commands(inner),
            TemplatePart::Text(_) | TemplatePart::Name(_) => Vec::new(),
        })
        .collect()
}
