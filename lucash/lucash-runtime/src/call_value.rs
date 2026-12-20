//! The value of a call from its output: the conversion to the return type
//! of the function (section 2.1).

use crate::{contract::convert, shell_run::Evaluated, type_check::accepts, value::Value};

/// Returns the output of a call, converted to the return type. Output that
/// the type does not accept is an error, because the output comes from
/// outside the expression.
pub fn converted(name: &str, return_type: &str, output: &str) -> Evaluated {
    let text = Value::Text(output.to_owned());
    if return_type.is_empty() {
        return Evaluated::Value(text);
    }
    let value = convert(return_type, text);
    match lucash_syntax::types::parse(return_type) {
        Ok(expected) if !accepts(&expected, &value) => Evaluated::Failed(format!(
            "`{name}` must give a {return_type}, but its output \"{output}\" is not a {return_type}"
        )),
        Ok(_) | Err(_) => Evaluated::Value(value),
    }
}
