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
        if !name.is_empty() && name.bytes().all(|byte| byte.is_ascii_digit()) {
            return positional(self.shell, name);
        }
        let Some((_scope, variable)) = self.shell.env().get(name) else {
            return crate::modules::value(self.shell, name);
        };
        crate::tags::read(variable.lucash_type(), variable.value())
    }
}

/// Reads the shell's active argument frame, with zero naming the script.
fn positional<SE: ShellExtensions>(shell: &Shell<SE>, name: &str) -> Option<Value> {
    let index = name.parse::<usize>().ok()?;
    let value = if index == 0 {
        shell.current_shell_name()?.into_owned()
    } else {
        shell.current_shell_args().get(index - 1)?.clone()
    };
    Some(Value::Text(value))
}
