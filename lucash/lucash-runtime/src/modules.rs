//! The modules of a shell, and the hooks that brush calls to name functions.

use std::collections::HashMap;

use brush_core::{FunctionHooks, Shell, ShellExtensions};
use lucash_syntax::{BLOCK_PREFIX, contract::BODY_PREFIX};

use crate::value::Value;

/// The modules of a shell: the prefix of each module, the function that a
/// name calls in each file, the names that each module exports, and the
/// values that a name reads in each file.
#[derive(Clone, Debug, Default)]
pub struct Modules {
    prefixes: HashMap<String, String>,
    bindings: HashMap<String, HashMap<String, String>>,
    exports: HashMap<String, Vec<String>>,
    exported_values: HashMap<String, HashMap<String, Value>>,
    values: HashMap<String, HashMap<String, Value>>,
    global_values: HashMap<String, Value>,
}

/// Where an import binds a name.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Scope {
    /// The calls in one file.
    File(String),
    /// The global functions of the shell, which the prompt calls.
    Global,
}

impl Modules {
    /// Makes `file` a module. Returns `false` if it is a module already.
    pub fn add_module(&mut self, file: &str) -> bool {
        if self.prefixes.contains_key(file) {
            return false;
        }
        let prefix = format!("__lucash_module_{}", self.prefixes.len() + 1);
        self.prefixes.insert(file.to_owned(), prefix);
        true
    }

    /// Makes a call to `name` in `file` call the function `function`.
    pub fn bind(&mut self, file: &str, name: &str, function: &str) {
        let bindings = self.bindings.entry(file.to_owned()).or_default();
        bindings.insert(name.to_owned(), function.to_owned());
    }

    /// Makes a call to `name` in each file of the scopes call the function
    /// `function`. The importer registers the global functions itself.
    pub fn bind_all(&mut self, scopes: &[Scope], name: &str, function: &str) {
        for scope in scopes {
            if let Scope::File(file) = scope {
                self.bind(file, name, function);
            }
        }
    }

    /// Returns the function that a call to `name` in `file` calls, if `file`
    /// has a binding for `name`.
    pub fn resolve(&self, file: &str, name: &str) -> Option<&str> {
        self.bindings.get(file)?.get(name).map(String::as_str)
    }

    /// Adds `name` to the exports of the module `file`.
    pub fn export(&mut self, file: &str, name: String) {
        self.exports.entry(file.to_owned()).or_default().push(name);
    }

    /// Returns the names that the module `file` exports: the names of its
    /// `export` lines, or each function that it defines if it has none. The
    /// body function of a function with an `ensures` clause is not an
    /// export.
    pub fn exports(&self, file: &str) -> Vec<String> {
        self.exports
            .get(file)
            .cloned()
            .unwrap_or_else(|| self.defined(file))
    }

    /// Keeps the value of an exported name of the module `file`, as it is
    /// when its `export` line runs.
    pub fn export_value(&mut self, file: &str, name: &str, value: Value) {
        self.exported_values
            .entry(file.to_owned())
            .or_default()
            .insert(name.to_owned(), value);
    }

    /// Returns the value that the module `file` exports with `name`.
    pub fn exported_value(&self, file: &str, name: &str) -> Option<Value> {
        self.exported_values.get(file)?.get(name).cloned()
    }

    /// Makes `name` read the value in each file of the scopes, and at the
    /// prompt for the global scope.
    pub fn bind_value(&mut self, scopes: &[Scope], name: &str, value: &Value) {
        for scope in scopes {
            let values = match scope {
                Scope::File(file) => self.values.entry(file.clone()).or_default(),
                Scope::Global => &mut self.global_values,
            };
            values.insert(name.to_owned(), value.clone());
        }
    }

    /// Returns the value that `name` reads in `file`: a value that an
    /// import binds in the file, or else in the global scope.
    pub fn value(&self, file: &str, name: &str) -> Option<Value> {
        self.values
            .get(file)
            .and_then(|values| values.get(name))
            .or_else(|| self.global_values.get(name))
            .cloned()
    }

    fn defined(&self, file: &str) -> Vec<String> {
        let (Some(prefix), Some(bindings)) = (self.prefixes.get(file), self.bindings.get(file))
        else {
            return Vec::new();
        };
        let mut names: Vec<String> = bindings
            .iter()
            .filter(|(name, function)| **function == format!("{prefix}::{name}"))
            .filter(|(name, _function)| !name.starts_with(BODY_PREFIX))
            .map(|(name, _function)| name.clone())
            .collect();
        names.sort();
        names
    }

    fn define(&mut self, file: &str, name: String) -> String {
        let Some(prefix) = self.prefixes.get(file) else {
            return name;
        };
        let function = format!("{prefix}::{name}");
        self.bind(file, &name, &function);
        function
    }
}

/// Returns the value that an import binds to `name` in the current file.
pub fn value<SE: ShellExtensions>(shell: &Shell<SE>, name: &str) -> Option<Value> {
    shell
        .builtin_state::<Modules>()?
        .value(current_file(shell), name)
}

/// Returns the file that runs the current command, or an empty name when no
/// script or function runs.
pub fn current_file<SE: ShellExtensions>(shell: &Shell<SE>) -> &str {
    shell
        .call_stack()
        .current_frame()
        .map_or("", |frame| frame.source_info.source.as_str())
}

/// Returns the scopes in which an import in the current file binds names:
/// the file, and each file that sources it, up to a module, a function, or a
/// script that runs. A chain that reaches the shell itself, such as the
/// startup files of an interactive shell, also makes them global functions.
pub fn import_scopes<SE: ShellExtensions>(shell: &Shell<SE>) -> Vec<Scope> {
    let modules = shell.builtin_state::<Modules>();
    let mut scopes = Vec::new();
    for frame in shell.call_stack().iter() {
        if frame.frame_type.is_interactive_session() {
            break;
        }
        let file = frame.source_info.source.clone();
        let module = modules.is_some_and(|modules| modules.prefixes.contains_key(&file));
        scopes.push(Scope::File(file));
        if module || !frame.frame_type.is_sourced_script() {
            return scopes;
        }
    }
    scopes.push(Scope::Global);
    scopes
}

/// Puts the hooks in the builtin state of `shell`, so that brush asks the
/// modules for the name of each function that it calls or defines.
pub fn install_hooks<SE: ShellExtensions>(shell: &mut Shell<SE>) {
    if shell.builtin_state::<FunctionHooks<SE>>().is_none() {
        shell.set_builtin_state(FunctionHooks {
            resolve: resolve::<SE>,
            define: define::<SE>,
        });
    }
}

/// Returns the function that a call to `name` in `file` calls, if an import
/// of that file binds the name. A CRLF trailing carriage return is
/// tolerated only for an imported, validated Wasm function.
pub fn resolve_in<SE: ShellExtensions>(
    shell: &Shell<SE>,
    file: &str,
    name: &str,
) -> Option<String> {
    let modules = shell.builtin_state::<Modules>()?;
    if let Some(exact) = modules.resolve(file, name) {
        return Some(exact.to_owned());
    }
    let trimmed = name.trim_end_matches('\r');
    if trimmed == name {
        return None;
    }
    let function = modules.resolve(file, trimmed)?;
    let registration = shell.funcs().get(function)?;
    shell
        .builtin_state::<crate::wasm_extensions::WasmModules>()?
        .get(&registration.source().source)?;
    Some(function.to_owned())
}

/// Returns the function that a call to `name` in the current file calls,
/// if an import binds the name. A name with the global prefix calls the
/// global function.
pub fn resolve<SE: ShellExtensions>(shell: &Shell<SE>, name: &str) -> Option<String> {
    if let Some(global) = name.strip_prefix(crate::function_lookup::GLOBAL_PREFIX) {
        return Some(global.to_owned());
    }
    resolve_in(shell, current_file(shell), name)
}

/// Returns the name that a function gets when `file` defines it. A module
/// gives each function its prefix, except a block on a call: a block stays
/// global, so that the module that gets it can call it by its name.
/// The definition also records the parameters of a typed function under
/// its new name.
fn define<SE: ShellExtensions>(shell: &mut Shell<SE>, name: String, file: &str) -> String {
    let parameters = crate::signature_define::take(shell, &name);
    let function = defined_name(shell, name, file);
    crate::signature_lookup::record(shell, &function, parameters);
    function
}

fn defined_name<SE: ShellExtensions>(shell: &mut Shell<SE>, name: String, file: &str) -> String {
    let Some(modules) = shell.builtin_state::<Modules>() else {
        return name;
    };
    if name.starts_with(BLOCK_PREFIX) || !modules.prefixes.contains_key(file) {
        return name;
    }
    let mut modules = modules.clone();
    let function = modules.define(file, name);
    shell.set_builtin_state(modules);
    function
}
