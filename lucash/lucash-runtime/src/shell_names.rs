//! Names that resolve to the variables of a shell.

use brush_core::{Shell, ShellExtensions, ShellValue};

use crate::{evaluate::Names, value::Value};

/// Resolves each name to the shell variable with that name.
pub struct ShellNames<'shell, SE: ShellExtensions> {
    shell: &'shell Shell<SE>,
}

impl<'shell, SE: ShellExtensions> ShellNames<'shell, SE> {
    /// Resolves names in the shell.
    pub const fn new(shell: &'shell Shell<SE>) -> Self {
        Self { shell }
    }
}

impl<SE: ShellExtensions> Names for ShellNames<'_, SE> {
    fn value_of(&self, name: &str) -> Option<Value> {
        let (_scope, variable) = self.shell.env().get(name)?;
        typed_read(variable.lucash_type(), variable.value())
    }
}

/// Returns the lucash value of a bash value. A variable with a type tag
/// gives a value of its type, so `count: number` gives a number. A value
/// that does not match its type stays text.
pub fn typed_read(tag: Option<&str>, value: &ShellValue) -> Option<Value> {
    let value = Value::from_shell_value(value)?;
    let Some((_name, type_text)) = tag.and_then(|tag| tag.split_once(':')) else {
        return Some(value);
    };
    Some(crate::contract::convert(type_text, value))
}
