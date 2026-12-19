//! The modules of a shell, and the hooks that brush calls to name functions.

use std::collections::HashMap;

use brush_core::{FunctionHooks, Shell, ShellExtensions};

/// The modules of a shell: the prefix of each module, the function that a
/// name calls in each file and in the global scope, and the names that each
/// module exports.
#[derive(Clone, Debug, Default)]
pub struct Modules {
    prefixes: HashMap<String, String>,
    bindings: HashMap<String, HashMap<String, String>>,
    global: HashMap<String, String>,
    exports: HashMap<String, Vec<String>>,
}

/// Where an import binds a name.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Scope {
    /// The calls in one file.
    File(String),
    /// The calls of each file without its own binding, and of the prompt.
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

    /// Makes a call to `name` in each of the scopes call the function
    /// `function`.
    pub fn bind_all(&mut self, scopes: &[Scope], name: &str, function: &str) {
        for scope in scopes {
            match scope {
                Scope::File(file) => self.bind(file, name, function),
                Scope::Global => {
                    self.global.insert(name.to_owned(), function.to_owned());
                }
            }
        }
    }

    /// Returns the function that a call to `name` in `file` calls, if `file`
    /// has a binding for `name`.
    pub fn resolve(&self, file: &str, name: &str) -> Option<&str> {
        self.bindings.get(file)?.get(name).map(String::as_str)
    }

    /// Returns the function that a call to `name` in `file` calls: the
    /// binding of `file`, or else the global binding.
    fn resolve_call(&self, file: &str, name: &str) -> Option<&str> {
        self.resolve(file, name)
            .or_else(|| self.global.get(name).map(String::as_str))
    }

    /// Adds `name` to the exports of the module `file`.
    pub fn export(&mut self, file: &str, name: String) {
        self.exports.entry(file.to_owned()).or_default().push(name);
    }

    /// Returns the names that the module `file` exports: the names of its
    /// `export` lines, or each function that it defines if it has none.
    pub fn exports(&self, file: &str) -> Vec<String> {
        self.exports
            .get(file)
            .cloned()
            .unwrap_or_else(|| self.defined(file))
    }

    fn defined(&self, file: &str) -> Vec<String> {
        let (Some(prefix), Some(bindings)) = (self.prefixes.get(file), self.bindings.get(file))
        else {
            return Vec::new();
        };
        let mut names: Vec<String> = bindings
            .iter()
            .filter(|(name, function)| **function == format!("{prefix}::{name}"))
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
/// startup files of an interactive shell, also binds the names globally.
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

fn resolve<SE: ShellExtensions>(shell: &Shell<SE>, name: &str) -> Option<String> {
    let modules = shell.builtin_state::<Modules>()?;
    modules
        .resolve_call(current_file(shell), name)
        .map(str::to_owned)
}

fn define<SE: ShellExtensions>(shell: &mut Shell<SE>, name: String, file: &str) -> String {
    let Some(modules) = shell.builtin_state::<Modules>() else {
        return name;
    };
    if !modules.prefixes.contains_key(file) {
        return name;
    }
    let mut modules = modules.clone();
    let function = modules.define(file, name);
    shell.set_builtin_state(modules);
    function
}
