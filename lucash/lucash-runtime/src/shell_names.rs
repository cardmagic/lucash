//! Names that resolve to the variables of a shell.

use brush_core::{Shell, ShellExtensions};

use crate::{evaluate::Names, value::Value};

/// Resolves each name to the shell variable with that name, or else to a
/// value that an import binds. The type tag of the variable gives the kind
/// of each value.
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
        let Some((_scope, variable)) = self.shell.env().get(name) else {
            return crate::modules::value(self.shell, name);
        };
        crate::tags::read(variable.lucash_type(), variable.value())
    }
}
