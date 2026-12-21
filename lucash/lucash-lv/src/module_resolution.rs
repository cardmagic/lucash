//! Resolution of source modules and checksum-pinned WASM extension pairs.

use std::{
    io::Read,
    path::{Path, PathBuf},
};

use crate::{
    manifest::{self, Manifest},
    resolve::{Package, Resolver},
    specifier::Specifier,
    tree,
};

/// A checked package module: source text or the permissionless WASM pair.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ResolvedModule {
    /// A regular source module.
    Script(PathBuf),
    /// A validated and checksum-matched binary plus its declarations.
    Wasm {
        /// The module executable by the WASM engine only.
        module: PathBuf,
        /// The paired declaration file used by the type checker.
        declaration: PathBuf,
        /// Path used for dependency invalidation.
        manifest: PathBuf,
        /// Authenticated module contents.
        module_bytes: Vec<u8>,
        /// Authenticated declaration contents.
        declaration_bytes: Vec<u8>,
    },
}

/// Reject WASM in legacy source-only callers, including a renamed binary.
pub fn require_script(path: &Path) -> Result<(), String> {
    let raw_wasm = path
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("wasm"));
    if raw_wasm {
        return Err(
            "WebAssembly must be imported as a declared extension, not sourced as a script".into(),
        );
    }
    let mut header = [0; 4];
    let mut file = std::fs::File::open(path).map_err(|error| tree::cannot("read", path, &error))?;
    match file.read_exact(&mut header) {
        Ok(()) if &header == b"\0asm" => Err(
            "WebAssembly must be imported as a declared extension, not sourced as a script".into(),
        ),
        Ok(()) => Ok(()),
        Err(error) if error.kind() == std::io::ErrorKind::UnexpectedEof => Ok(()),
        Err(error) => Err(tree::cannot("read", path, &error)),
    }
}

impl Resolver<'_> {
    /// Returns the path of the module file that a specifier names: its
    /// file, else `main` of the package, else `mod.lsh`.
    pub fn module(&self, text: &str) -> Result<PathBuf, String> {
        match self.resolve_module(text)? {
            ResolvedModule::Script(path) => Ok(path),
            ResolvedModule::Wasm { .. } => {
                Err("WebAssembly extension is not a shell source module".into())
            }
        }
    }

    /// Resolve a source or a pinned extension. A marked binary package
    /// must retain its exact manifest and checksum on every import.
    pub fn resolve_module(&self, text: &str) -> Result<ResolvedModule, String> {
        let specifier = Specifier::parse(text)?;
        let package = self.package(&specifier)?;
        if package.resolved.extension {
            if specifier.file().is_some() {
                return Err("WebAssembly extensions must be imported by their package root".into());
            }
            let snapshot = package
                .snapshot
                .ok_or("missing authenticated extension snapshot")?;
            let folder = package.folder;
            return Ok(ResolvedModule::Wasm {
                module: folder.join(manifest::WASM_MODULE),
                declaration: folder.join(manifest::WASM_DECLARATION),
                manifest: folder.join(manifest::MANIFEST),
                module_bytes: snapshot.module_bytes,
                declaration_bytes: snapshot.declaration_bytes,
            });
        }
        resolve_script(&specifier, &package, package.manifest().clone())
    }
}

fn resolve_script(
    specifier: &Specifier,
    package: &Package,
    manifest: Manifest,
) -> Result<ResolvedModule, String> {
    let (file, hint) = match specifier.file() {
        Some(file) => (file.to_owned(), ""),
        None => manifest.main.map_or_else(
            || {
                let hint = "; set `main` in [package] of its lucash.toml";
                (String::from("mod.lsh"), hint)
            },
            |main| (main, ""),
        ),
    };
    let path = package.folder.join(&file);
    if !path.is_file() {
        let version = package.resolved.version;
        return Err(format!(
            "{} {version} has no file {file}{hint}",
            specifier.source()
        ));
    }
    require_script(&path)?;
    Ok(ResolvedModule::Script(path))
}
