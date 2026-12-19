//! The hook for the function names of lucash modules.

use crate::{Shell, ShellExtensions};

/// Decides the function names of lucash modules. The lucash runtime puts it
/// in the builtin state of a shell. A `brush` shell has none.
#[derive(Clone)]
pub struct FunctionHooks<SE: ShellExtensions> {
    /// Returns the function that a call to the name calls, if that is not the
    /// function with the same name.
    pub resolve: fn(&Shell<SE>, &str) -> Option<String>,
    /// Returns the name under which the file defines the function.
    pub define: fn(&mut Shell<SE>, String, &str) -> String,
}

/// Returns the function that a call to `name` calls, if the hooks change it.
pub(crate) fn function_name<SE: ShellExtensions>(shell: &Shell<SE>, name: &str) -> Option<String> {
    let hooks = shell.builtin_state::<FunctionHooks<SE>>()?;
    (hooks.resolve)(shell, name)
}

/// Returns the name under which `file` defines the function `name`.
pub(crate) fn defined_function_name<SE: ShellExtensions>(
    shell: &mut Shell<SE>,
    name: String,
    file: &str,
) -> String {
    match shell.builtin_state::<FunctionHooks<SE>>().cloned() {
        Some(hooks) => (hooks.define)(shell, name, file),
        None => name,
    }
}
