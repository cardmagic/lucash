//! Package imports: `gh:` and `git:` specifiers, and the lockfile of each
//! module.

use std::{
    borrow::Cow,
    collections::HashMap,
    path::{Path, PathBuf},
};

use brush_core::{Shell, ShellExtensions};
use lucash_lv::{
    resolve::{Resolver, lock_folder},
    settings::Settings,
    specifier::Specifier,
};

/// The lockfile of the imports of a file.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Lock {
    /// `lucash.lock` in this folder.
    Folder(PathBuf),
    /// No lockfile.
    Without,
}

impl Lock {
    fn folder(&self) -> Option<&Path> {
        match self {
            Self::Folder(folder) => Some(folder),
            Self::Without => None,
        }
    }
}

/// The lockfile of each module that an import loaded: the lockfile of the
/// import that loaded it first.
#[derive(Clone, Debug, Default)]
pub struct LockFolders {
    folders: HashMap<String, Lock>,
}

impl LockFolders {
    /// Gives a module the lockfile of the import that loads it, unless an
    /// earlier import gave it one.
    pub fn inherit(&mut self, module: &str, lock: Option<Lock>) {
        if let Some(lock) = lock {
            self.folders.entry(module.to_owned()).or_insert(lock);
        }
    }
}

/// The module that a package import names, and the lockfile of the import.
pub struct Located {
    /// The module file.
    pub path: PathBuf,
    /// The lockfile of the import.
    pub lock: Lock,
}

/// Returns the lockfile that an import gave a file, if any.
pub fn inherited<SE: ShellExtensions>(shell: &Shell<SE>, file: &str) -> Option<Lock> {
    shell
        .builtin_state::<LockFolders>()
        .and_then(|folders| folders.folders.get(file).cloned())
}

/// Resolves a package specifier of an import in `importer`: the real path
/// of the importing file, or empty text at the prompt. The settings come
/// from shell variables, so a script can set them before its imports.
pub fn locate<SE: ShellExtensions>(
    shell: &Shell<SE>,
    importer: &str,
    specifier: &str,
) -> Result<Located, String> {
    Specifier::parse(specifier)?;
    let settings = Settings::from_variables(|name| shell.env_str(name).map(Cow::into_owned))?;
    let lock = inherited(shell, importer).unwrap_or_else(|| {
        lock_folder(&start(shell, importer), &settings).map_or(Lock::Without, Lock::Folder)
    });
    let path = Resolver {
        settings: &settings,
        lock: lock.folder(),
    }
    .module(specifier)?;
    Ok(Located { path, lock })
}

/// Returns the file of a standard module, `std:NAME`. The runtime writes
/// the modules into the cache that the shell variables name, or into a
/// private folder without a cache.
pub fn locate_std<SE: ShellExtensions>(
    shell: &Shell<SE>,
    specifier: &str,
) -> Result<PathBuf, String> {
    let name = lucash_lv::std_library::module_name(specifier)?;
    let settings =
        Settings::from_variables(|variable| shell.env_str(variable).map(Cow::into_owned)).ok();
    let cache = settings.as_ref().map(|settings| settings.cache.as_path());
    lucash_lv::std_library::module_path(cache, name)
}

/// The folder where the search for a project starts: the folder of the
/// importing file, or the current folder at the prompt.
fn start<SE: ShellExtensions>(shell: &Shell<SE>, importer: &str) -> PathBuf {
    Path::new(importer)
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty())
        .map_or_else(|| shell.working_dir().to_path_buf(), Path::to_path_buf)
}
