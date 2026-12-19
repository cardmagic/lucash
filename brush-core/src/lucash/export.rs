//! The environment text of an exported lucash array or record.

use super::json::json_text;
use crate::{
    Shell,
    extensions::ShellExtensions,
    variables::{ShellValue, ShellVariable},
};

/// Returns the JSON text that a child process gets for an exported array
/// with a lucash type tag. Bash exports no array, so an array without a tag
/// keeps that rule.
pub(crate) fn exported_json(
    shell: &Shell<impl ShellExtensions>,
    variable: &ShellVariable,
) -> Option<String> {
    variable.lucash_type()?;
    let array = matches!(
        variable.value(),
        ShellValue::IndexedArray(_) | ShellValue::AssociativeArray(_)
    );
    array.then(|| json_text(shell, Some(variable), None))
}
