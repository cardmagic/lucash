//! `lv tool install` and `lvx`: the commands that a package names in
//! `[bin]` of its `lucash.toml`.

use std::{
    collections::BTreeMap,
    fmt::Write as _,
    fs,
    path::{Path, PathBuf},
};

use crate::{
    cache::write_whole,
    manifest::{self, MANIFEST, Manifest},
    project::walk,
    resolve::{Package, Resolver, lock_folder, require_script},
    settings::Settings,
    specifier::{Specifier, is_package},
    tree::cannot,
};

const MARK: &str = "# lv tool install wrote this file for";

/// What a tool command needs.
pub struct Tools<'tools> {
    /// The current folder.
    pub directory: &'tools Path,
    /// The settings.
    pub settings: &'tools Settings,
    /// The real path of the running binary, which each launcher runs.
    pub executable: &'tools Path,
}

impl Tools<'_> {
    /// `lv tool install`: writes a launcher in the folder for commands for
    /// each command of the newest matching version, and fetches the
    /// dependencies of the package into the cache.
    pub fn install(&self, word: &str) -> Result<String, String> {
        let text = specifier_of(word, self.directory)?;
        let specifier = Specifier::parse(&text)?;
        let resolver = Resolver {
            settings: self.settings,
            lock: None,
        };
        let package = resolver.latest(&specifier)?;
        if package.resolved.extension {
            return Err(
                "WebAssembly extensions cannot be installed or run as shell commands".into(),
            );
        }
        let manifest = Manifest::read(&package.folder)?;
        if manifest.extension {
            return Err(
                "WebAssembly extensions cannot be installed or run as shell commands".into(),
            );
        }
        if manifest.bin.is_empty() {
            return Err(no_commands(&specifier, &package));
        }
        walk(manifest.dependencies.into_values(), |dependency| {
            resolver.latest(dependency)
        })?;
        let bin = self
            .settings
            .bin
            .as_deref()
            .ok_or("cannot find the folder for commands; set LUCASH_BIN or HOME")?;
        fs::create_dir_all(bin).map_err(|error| cannot("write", bin, &error))?;
        let mut lines = String::new();
        for (name, path) in &manifest.bin {
            let file = existing(&specifier, &package, path)?;
            install_launcher(
                &bin.join(name),
                &launcher_text(self.executable, &file, &text),
            )?;
            let _ = writeln!(lines, "installed {name} in {}", bin.display());
        }
        Ok(lines)
    }

    /// `lvx`: returns the command file of a package: the file after the
    /// range, else the command with the name of the package, else the
    /// only command. The lockfile of the project of the current folder
    /// applies.
    pub fn command(&self, word: &str) -> Result<PathBuf, String> {
        let text = specifier_of(word, self.directory)?;
        let specifier = Specifier::parse(&text)?;
        let lock = lock_folder(self.directory, self.settings);
        let package = Resolver {
            settings: self.settings,
            lock: lock.as_deref(),
        }
        .package(&specifier)?;
        if package.resolved.extension {
            return Err(
                "WebAssembly extensions cannot be installed or run as shell commands".into(),
            );
        }
        let manifest = Manifest::read(&package.folder)?;
        if manifest.extension {
            return Err(
                "WebAssembly extensions cannot be installed or run as shell commands".into(),
            );
        }
        if let Some(file) = specifier.file() {
            return existing(&specifier, &package, file);
        }
        let commands = manifest.bin;
        let only = commands.values().next().filter(|_path| commands.len() == 1);
        let path = commands
            .get(specifier.name())
            .or(only)
            .ok_or_else(|| choice_error(&specifier, &package, &commands))?;
        existing(&specifier, &package, path)
    }
}

/// Returns the specifier of a word: the word, if it is a package
/// specifier, else the dependency with that name in the project of the
/// folder.
pub fn specifier_of(word: &str, directory: &Path) -> Result<String, String> {
    if is_package(word) {
        return Ok(word.to_owned());
    }
    let dependencies = match manifest::project(directory) {
        Some(folder) => Manifest::read(&folder)?.dependencies,
        None => BTreeMap::new(),
    };
    dependencies.get(word).cloned().ok_or_else(|| {
        format!(
            "\"{word}\" is not a package specifier, and no {MANIFEST} has a dependency named {word}"
        )
    })
}

/// Returns the text of a launcher: a `sh` script that runs a command file
/// with lucash. A binary named `lv` needs `lv run`.
pub fn launcher_text(executable: &Path, file: &Path, specifier: &str) -> String {
    let run = if executable.file_name().is_some_and(|name| name == "lv") {
        " run"
    } else {
        ""
    };
    format!(
        "#!/bin/sh\n{MARK} {specifier}\nexec {}{run} {} \"$@\"\n",
        single_quoted(&executable.to_string_lossy()),
        single_quoted(&file.to_string_lossy())
    )
}

fn single_quoted(text: &str) -> String {
    format!("'{}'", text.replace('\'', "'\\''"))
}

/// Writes a launcher. It replaces a launcher of lv, but no other file.
fn install_launcher(path: &Path, text: &str) -> Result<(), String> {
    match fs::read_to_string(path) {
        Ok(old) if old.contains(MARK) => {}
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
        Ok(_) | Err(_) => {
            return Err(format!(
                "{} exists, and lv did not write it",
                path.display()
            ));
        }
    }
    write_whole(path, text)?;
    make_executable(path)
}

#[cfg(unix)]
fn make_executable(path: &Path) -> Result<(), String> {
    use std::os::unix::fs::PermissionsExt;
    fs::set_permissions(path, fs::Permissions::from_mode(0o755))
        .map_err(|error| cannot("write", path, &error))
}

#[cfg(not(unix))]
#[expect(
    clippy::missing_const_for_fn,
    clippy::unnecessary_wraps,
    reason = "the unix form sets the mode bits and can fail, so both forms keep one signature"
)]
fn make_executable(_path: &Path) -> Result<(), String> {
    Ok(())
}

fn existing(specifier: &Specifier, package: &Package, path: &str) -> Result<PathBuf, String> {
    let file = path
        .split('/')
        .fold(package.folder.clone(), |folder, part| folder.join(part));
    if file.is_file() {
        require_script(&file)?;
        return Ok(file);
    }
    let version = package.resolved.version;
    Err(format!(
        "{} {version} has no file {path}",
        specifier.source()
    ))
}

fn no_commands(specifier: &Specifier, package: &Package) -> String {
    format!(
        "{} {} has no commands; a package names them in [bin] of its {MANIFEST}",
        specifier.source(),
        package.resolved.version
    )
}

fn choice_error(
    specifier: &Specifier,
    package: &Package,
    commands: &BTreeMap<String, String>,
) -> String {
    if commands.is_empty() {
        return no_commands(specifier, package);
    }
    let names: Vec<&str> = commands.keys().map(String::as_str).collect();
    format!(
        "{} {} has the commands {} and none named {}; name a file after the range",
        specifier.source(),
        package.resolved.version,
        names.join(", "),
        specifier.name()
    )
}
