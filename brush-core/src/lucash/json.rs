//! The JSON text of a variable, for `${name@J}`.

use std::sync::OnceLock;

use crate::{
    Shell,
    extensions::ShellExtensions,
    variables::{ShellValue, ShellVariable},
};

/// Returns the JSON text of a value with its lucash type tag. With an
/// index, it returns the JSON text of that element.
pub type JsonText =
    fn(tag: Option<&str>, value: Option<&ShellValue>, index: Option<&str>) -> String;

static JSON_TEXT: OnceLock<JsonText> = OnceLock::new();

/// Sets the JSON text of this process, and turns on `${name@J}` in the
/// parser. Returns `false` if one was set before.
pub fn set_json_text(json_text: JsonText) -> bool {
    brush_parser::lucash::enable_json_transform();
    JSON_TEXT.set(json_text).is_ok()
}

/// Returns the JSON text of a variable, or of its element at the index.
pub(crate) fn json_text(
    shell: &Shell<impl ShellExtensions>,
    variable: Option<&ShellVariable>,
    index: Option<&str>,
) -> String {
    let value = variable.map(|variable| variable.resolve_value(shell));
    let tag = variable.and_then(ShellVariable::lucash_type);
    JSON_TEXT.get().map_or_else(String::new, |json_text| {
        json_text(tag, value.as_ref(), index)
    })
}
