//! Names that resolve to the variables of a shell.

use brush_core::{Shell, ShellExtensions};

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
        Value::from_shell_value(variable.value())
    }
}
