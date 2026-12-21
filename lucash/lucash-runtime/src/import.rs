//! The `__lucash_import` and `__lucash_export` builtins.

use std::{
    io::ErrorKind,
    path::{Path, PathBuf},
};

use brush_core::{
    ExecutionContext, ExecutionResult, Shell, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use lucash_lv::resolve::ResolvedModule;

use crate::{
    import_plan::{Binding, Bindings, resolve},
    modules::{Modules, Scope, current_file, import_scopes, install_hooks},
    packages::{self, Lock, LockFolders, inherited},
    place::{Place, fail},
};

const IMPORT_USAGE: &str = "usage: __lucash_import FILE LINE PATH named|namespace NAME...";
const EXPORT_USAGE: &str = "usage: __lucash_export NAME";

/// Loads a module once, then binds the names that the import lists. An
/// import of a declaration file (`.d.lsh`) loads nothing.
pub struct Import {
    file: String,
    line: String,
    specifier: String,
    kind: String,
    words: Vec<String>,
}

/// Adds a name to the exports of the current module.
pub struct Export {
    name: String,
}

impl ParseArgs for Import {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: imports a lucash module"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let mut words = invocation.args().iter().map(ToString::to_string);
        let mut next = || words.next().ok_or_else(|| UsageError::new(IMPORT_USAGE));
        Ok(Self {
            file: next()?,
            line: next()?,
            specifier: next()?,
            kind: next()?,
            words: words.collect(),
        })
    }
}

impl ParseArgs for Export {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: exports a name of a lucash module"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [name] =
            <[String; 1]>::try_from(words).map_err(|_words| UsageError::new(EXPORT_USAGE))?;
        Ok(Self { name })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Import {
    type Error = brush_core::Error;

    async fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        if self.specifier.ends_with(".d.lsh") {
            return Ok(ExecutionResult::success());
        }
        let (resolved, lock) = match self.module_path(context.shell) {
            Ok(found) => found,
            Err(message) => return self.fail(&context, &message),
        };
        let module_path = match &resolved {
            ResolvedModule::Script(path) | ResolvedModule::Wasm { module: path, .. } => path,
        };
        let module = module_path.to_string_lossy().into_owned();
        context.state_mut::<LockFolders>().inherit(&module, lock);
        install_hooks(context.shell);
        let result = match resolved {
            ResolvedModule::Wasm {
                module: path,
                declaration,
            } => crate::wasm_extensions::load(&mut context, &module, &path, &declaration).await?,
            ResolvedModule::Script(path) => source_module(&mut context, &module, &path).await?,
        };
        if !result.is_success() {
            return Ok(result);
        }
        match self.bind(&mut context, &module) {
            Ok(()) => Ok(ExecutionResult::success()),
            Err(message) => self.fail(&context, &message),
        }
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Export {
    type Error = brush_core::Error;

    fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        let module = current_file(context.shell).to_owned();
        let value = context
            .shell
            .env()
            .get(&self.name)
            .and_then(|(_scope, variable)| {
                crate::tags::read(variable.lucash_type(), variable.value())
            });
        let modules = context.state_mut::<Modules>();
        if let Some(value) = value {
            modules.export_value(&module, &self.name, value);
        }
        modules.export(&module, self.name);
        std::future::ready(Ok(ExecutionResult::success()))
    }
}

impl Import {
    /// Returns the real path of the module, and the lockfile that the
    /// module gets from this import, if any.
    fn module_path<SE: ShellExtensions>(
        &self,
        shell: &Shell<SE>,
    ) -> Result<(ResolvedModule, Option<Lock>), String> {
        let working_dir = shell.working_dir();
        let importer = self.real_importer(working_dir);
        if lucash_lv::std_library::is_std(&self.specifier) {
            let path = packages::locate_std(shell, &self.specifier)
                .map_err(|reason| format!("cannot import \"{}\": {reason}", self.specifier))?;
            return Ok((ResolvedModule::Script(self.real(&path)?), None));
        }
        if lucash_lv::specifier::is_package(&self.specifier) {
            let located = packages::locate(shell, &importer, &self.specifier)
                .map_err(|reason| format!("cannot import \"{}\": {reason}", self.specifier))?;
            let module = match located.module {
                ResolvedModule::Script(path) => ResolvedModule::Script(self.real(&path)?),
                ResolvedModule::Wasm {
                    module,
                    declaration,
                } => ResolvedModule::Wasm {
                    module: self.real(&module)?,
                    declaration: self.real(&declaration)?,
                },
            };
            return Ok((module, Some(located.lock)));
        }
        let path = working_dir.join(resolve(&importer, &self.specifier)?);
        reject_raw_wasm(&path)?;
        let path = self.real(&path)?;
        Ok((ResolvedModule::Script(path), inherited(shell, &importer)))
    }

    fn real(&self, path: &Path) -> Result<PathBuf, String> {
        path.canonicalize().map_err(|error| {
            let reason = if error.kind() == ErrorKind::NotFound {
                String::from("the file does not exist")
            } else {
                error.to_string()
            };
            format!("cannot import \"{}\": {reason}", self.specifier)
        })
    }

    /// Returns the real path of the importing file, so that a symlink to the
    /// file does not move its modules. A name that is not a file stays.
    fn real_importer(&self, working_dir: &Path) -> String {
        if self.file.is_empty() {
            return String::new();
        }
        let path = working_dir.join(&self.file);
        let real = path.canonicalize().unwrap_or(path);
        real.to_string_lossy().into_owned()
    }

    fn bind<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
        module: &str,
    ) -> Result<(), String> {
        let scopes = import_scopes(context.shell);
        let mut bound = Vec::new();
        let modules = context.state_mut::<Modules>();
        let exports = modules.exports(module);
        let bindings = Bindings::parse(&self.kind, &self.words)?.for_exports(&exports);
        if let Some(missing) = bindings
            .iter()
            .find(|binding| !exports.contains(&binding.exported))
        {
            return Err(format!(
                "\"{}\" does not export `{}`",
                self.specifier, missing.exported
            ));
        }
        for Binding { exported, local } in &bindings {
            if let Some(value) = modules.exported_value(module, exported) {
                modules.bind_value(&scopes, local, &value);
            }
            if let Some(function) = modules.resolve(module, exported).map(str::to_owned) {
                modules.bind_all(&scopes, local, &function);
                bound.push((local.clone(), function));
            }
        }
        crate::type_alias::bind_imported(context.shell, module, &bindings, &scopes);
        if scopes.contains(&Scope::Global) {
            register_globally(context.shell, &bound);
        }
        Ok(())
    }

    fn fail<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
        message: &str,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let place = Place {
            file: &self.file,
            line: &self.line,
        };
        fail(context, &place, message)
    }
}

async fn source_module<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    module: &str,
    path: &Path,
) -> Result<ExecutionResult, brush_core::Error> {
    if context.state_mut::<Modules>().add_module(module) {
        return context
            .shell
            .source_script(path, std::iter::empty::<String>(), &context.params)
            .await;
    }
    Ok(ExecutionResult::success())
}

fn reject_raw_wasm(path: &Path) -> Result<(), String> {
    let raw_extension = path
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("wasm"));
    if raw_extension || path.is_file() {
        lucash_lv::resolve::require_script(path)?;
    }
    Ok(())
}

/// Registers the module function of each bound name as a global function
/// with that name, so that `type`, `declare -f`, and completion at the
/// prompt know it. The function keeps its module file, so its calls still
/// find the private names of the module.
fn register_globally<SE: ShellExtensions>(shell: &mut Shell<SE>, bound: &[(String, String)]) {
    for (name, function) in bound {
        if let Some(registration) = shell.funcs().get(function).cloned() {
            shell.funcs_mut().update(name.clone(), registration);
        }
    }
}
