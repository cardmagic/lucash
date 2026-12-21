//! The reads of names in lucash expressions: the value of each `const` and
//! `var`, and each `if`, `else if`, and `while` condition. A contract
//! clause has its own check of names. A name in a command of a template,
//! such as `"$(ping "$host")"`, is a bash read.

use lucash_syntax::expression::{self, Expression, TemplatePart};

use super::{
    name_uses::{Form, Place, Uses},
    word_uses::substitution_uses,
};
use crate::{calls::Found, contract_names::free_names, strict_reads::is_environment_name};

/// Returns the reads in the lucash expressions of a script. The place of
/// each read is the start of its declaration or condition in the source.
/// The value of a `const` or `var` with a type declares each environment
/// variable that it reads, as the value of a typed `local` does.
pub fn expression_uses(found: &Found<'_>, source: &str) -> Uses {
    let mut uses = Uses::default();
    for value in declared_values(found) {
        if let Ok(parsed) = expression::parse(&value.text) {
            expression_reads(&parsed, value.place, &mut uses);
            let inputs = free_names(&parsed, &[])
                .into_iter()
                .filter(|name| value.typed && is_environment_name(name));
            for name in inputs {
                uses.set(&name);
            }
        }
    }
    for site in lucash_syntax::conditions(source) {
        if let Ok(parsed) = expression::parse(&site.expression) {
            let place = Place {
                line: site.line,
                column: site.column,
            };
            expression_reads(&parsed, place, &mut uses);
        }
    }
    uses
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

fn expression_reads(expression: &Expression, place: Place, uses: &mut Uses) {
    for name in free_names(expression, &[]) {
        uses.read(&name, place, Form::Expression);
    }
    for command in commands(expression) {
        substitution_uses(command, place, uses);
    }
}

/// Returns the text of each command in the templates of an expression.
fn commands(expression: &Expression) -> Vec<&str> {
    let mut found: Vec<&str> = Vec::new();
    if let Expression::Template(parts) = expression {
        found.extend(parts.iter().filter_map(|part| match part {
            TemplatePart::Command(command) => Some(command.as_str()),
            TemplatePart::Text(_) | TemplatePart::Name(_) | TemplatePart::Expression(_) => None,
        }));
    }
    found.extend(expression.children().into_iter().flat_map(commands));
    found
}
