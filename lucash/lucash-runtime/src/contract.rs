//! The names and the checks of contract clauses.

use brush_core::{Shell, ShellExtensions};
use lucash_syntax::types::{self, Type, is_number};

use crate::{
    evaluate::{Names, evaluate},
    place::Place,
    value::Value,
};

/// The names that a clause can use, with their values.
#[derive(Default)]
pub struct ClauseNames {
    values: Vec<(String, Value)>,
}

impl ClauseNames {
    /// Reads each parameter from the shell and converts its value to the
    /// type of the parameter. Each word is `name:type`.
    pub fn of_parameters<SE: ShellExtensions>(shell: &Shell<SE>, words: &[String]) -> Self {
        let values = words
            .iter()
            .filter_map(|word| {
                let (name, type_text) = word.split_once(':')?;
                let (_scope, variable) = shell.env().get(name)?;
                let value = Value::from_shell_value(variable.value())?;
                Some((name.to_owned(), convert(type_text, value)))
            })
            .collect();
        Self { values }
    }

    /// Puts `status` and `result` in front of the parameters. For the return
    /// type `boolean`, `result` is `true` if the status is 0. For another
    /// return type, `result` is the output of the body without its last
    /// newlines, as `$( … )` gives it, converted to the return type.
    pub fn with_outcome(self, status: &str, return_type: &str, output: Option<&str>) -> Self {
        let mut values = vec![(String::from("status"), Value::Number(status.to_owned()))];
        if return_type == "boolean" {
            values.push((String::from("result"), Value::Boolean(status == "0")));
        } else if let Some(output) = output {
            let text = Value::Text(output.trim_end_matches('\n').to_owned());
            values.push((String::from("result"), convert(return_type, text)));
        }
        values.extend(self.values);
        Self { values }
    }
}

impl Names for ClauseNames {
    fn value_of(&self, name: &str) -> Option<Value> {
        self.values
            .iter()
            .find(|(known, _value)| known == name)
            .map(|(_name, value)| value.clone())
    }
}

/// A clause of a function, and the place of the clause.
pub struct ClauseSite<'site> {
    /// The name of the function.
    pub function: &'site str,
    /// `requires` or `ensures`.
    pub kind: &'site str,
    /// The text of the expression.
    pub clause: &'site str,
    /// The file of the function.
    pub file: &'site str,
    /// The line of the clause.
    pub line: &'site str,
}

impl ClauseSite<'_> {
    /// Returns the error for a clause that lucash cannot evaluate.
    pub fn cannot_check(&self, message: &str) -> String {
        format!(
            "`{}` cannot check `{} {}`: {message}",
            self.function, self.kind, self.clause
        )
    }

    /// Returns the place of the clause.
    pub const fn place(&self) -> Place<'_> {
        Place {
            file: self.file,
            line: self.line,
        }
    }
}

/// Returns `Ok(true)` if the clause holds for the names. The value of a
/// clause must be a boolean.
pub fn holds(clause: &str, names: &dyn Names) -> Result<bool, String> {
    let expression = lucash_syntax::expression::parse(clause).map_err(|error| error.to_string())?;
    let value = evaluate(&expression, names).map_err(|error| error.to_string())?;
    match value {
        Value::Boolean(flag) => Ok(flag),
        Value::Text(_) | Value::Number(_) | Value::Null | Value::Array(_) | Value::Record(_) => {
            Err(format!("the clause gives {}, not a boolean", value.kind()))
        }
    }
}

/// Converts a value from the shell to its declared type. A value that does
/// not match the type, or a type that lucash does not know, keeps the value.
pub fn convert(type_text: &str, value: Value) -> Value {
    match types::parse(type_text) {
        Ok(declared) => convert_to(&declared, value),
        Err(_error) => value,
    }
}

fn convert_to(declared: &Type, value: Value) -> Value {
    match (declared, value) {
        (Type::Number, Value::Text(text)) if is_number(&text) => Value::Number(text),
        (Type::Boolean, Value::Text(text)) if text == "true" || text == "false" => {
            Value::Boolean(text == "true")
        }
        (Type::Array(element), Value::Array(elements)) => Value::Array(
            elements
                .into_iter()
                .map(|element_value| convert_to(element, element_value))
                .collect(),
        ),
        (Type::Record(_key, value_type), Value::Record(entries)) => Value::Record(
            entries
                .into_iter()
                .map(|(key, entry_value)| (key, convert_to(value_type, entry_value)))
                .collect(),
        ),
        (_declared, value) => value,
    }
}
