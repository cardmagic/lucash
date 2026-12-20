//! The check of a new value of a typed variable. The type tag of a variable
//! is `name:type`. Brush calls [`check`] at each assignment to a variable
//! with a tag, also from `read`, `mapfile`, and `printf -v`.

use brush_core::ShellValue;
use lucash_syntax::types;

use crate::{
    conversion::{describe, from_shell, noun, shell_form},
    value::Value,
};

/// Returns the type tag of a variable.
pub fn tag(name: &str, type_text: &str) -> String {
    format!("{name}:{type_text}")
}

/// Checks a value against a type tag. A type that lucash does not know, and
/// a value that is not set, pass.
pub fn check(tag: &str, value: &ShellValue) -> Result<(), String> {
    let Some((name, type_text)) = tag.split_once(':') else {
        return Ok(());
    };
    let (Ok(expected), Some(value)) = (types::parse(type_text), Value::from_shell_value(value))
    else {
        return Ok(());
    };
    if from_shell(&expected, &value).is_some() {
        return Ok(());
    }
    Err(format!(
        "`{name}` must be {}, but {}",
        noun(&expected),
        describe(&expected, &value)
    ))
}

/// Returns the bash value of the first value of a typed variable after its
/// conversion, if that differs from the value.
///
/// JSON text for an array or a record becomes a bash array, and `null`
/// becomes empty text.
pub fn converted_form(type_text: &str, value: &ShellValue) -> Option<ShellValue> {
    let expected = types::parse(type_text).ok()?;
    let original = Value::from_shell_value(value)?;
    let converted = from_shell(&expected, &original)?;
    shell_form(&original, &converted)
}
