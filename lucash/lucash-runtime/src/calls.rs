//! Calls of shell functions and commands in expressions:
//! `name(arguments)`.

use lucash_syntax::expression::Expression;

use crate::{
    effects::Effect,
    evaluate::{EvaluationError, Names, evaluate},
    value::Value,
};

/// Returns the value of a call: the names run it with the words of the
/// arguments.
pub fn call(
    name: &str,
    arguments: &[Expression],
    names: &dyn Names,
) -> Result<Value, EvaluationError> {
    let mut words = Vec::new();
    for argument in arguments {
        words.extend(words_of(&evaluate(argument, names)?));
    }
    names.outcome(&Effect::Call {
        name: name.to_owned(),
        words,
    })
}

/// Returns the words of a value, as `"${name[@]}"` gives them: one word for
/// a scalar, one for each element of an array or value of a record, and no
/// word for `null`.
fn words_of(value: &Value) -> Vec<String> {
    match value {
        Value::Null => Vec::new(),
        Value::Array(elements) => elements.iter().map(Value::element_text).collect(),
        Value::Record(entries) => entries
            .iter()
            .map(|(_key, entry)| entry.element_text())
            .collect(),
        Value::Text(_) | Value::Number(_) | Value::Boolean(_) => vec![value.element_text()],
    }
}
