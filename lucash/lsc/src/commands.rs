//! Command declarations: the `command name(parameters): type` lines of a
//! declaration file. A script gets them from each import of a `.d.lsh`
//! file, and from `declarations` in the `[types]` table of its project.

use std::{
    io::ErrorKind,
    path::{Path, PathBuf},
};

use lucash_lv::specifier::is_package;
use lucash_syntax::{
    TypedFunction,
    exports::{CommandDeclaration, commands, declarations},
};

use crate::{
    Diagnostic, Script,
    calls::Found,
    modules::{Import, imports, module_path},
    project,
    strong::at_word,
};

/// The commands that a script can call with types, and the errors of
/// their declaration files.
#[derive(Default)]
pub struct Commands {
    declared: Vec<CommandDeclaration>,
    /// The errors at the imports of declaration files and in the project.
    pub diagnostics: Vec<Diagnostic>,
}

impl Commands {
    /// Returns the name and the parameter types of each declared command.
    pub fn functions(&self) -> impl Iterator<Item = TypedFunction> + '_ {
        self.declared.iter().map(|command| command.function.clone())
    }

    /// Returns the name and the return type of each declared command.
    pub fn return_types(&self) -> impl Iterator<Item = (String, String)> + '_ {
        self.declared.iter().map(|command| {
            let name = command.function.name.clone();
            (name, command.return_type.clone())
        })
    }
}

/// Returns `true` for the specifier of a declaration file.
pub fn is_declaration_file(specifier: &str) -> bool {
    specifier.ends_with(".d.lsh")
}

/// Returns the commands of the declaration files that a script imports,
/// and of the declaration files of its project.
pub fn load(script: &Script<'_>, found: &Found<'_>) -> Commands {
    let mut commands = Commands::default();
    for import in imports(found)
        .iter()
        .filter(|import| is_declaration_file(&import.specifier))
    {
        match imported(script, import) {
            Ok(declared) => commands.declared.extend(declared),
            Err(message) => commands
                .diagnostics
                .extend(at_word(script.name, import.word, message)),
        }
    }
    project_declarations(script, &mut commands);
    commands
}

fn imported(script: &Script<'_>, import: &Import<'_>) -> Result<Vec<CommandDeclaration>, String> {
    let specifier = &import.specifier;
    if import.binds_names() {
        return Err(format!(
            "a declaration file binds no names; write `import \"{specifier}\"`"
        ));
    }
    let path = module_path(script, specifier)
        .map_err(|reason| format!("cannot import \"{specifier}\": {reason}"))?;
    read(&path).map_err(|problem| match problem {
        Problem::Unreadable(reason) => format!("cannot import \"{specifier}\": {reason}"),
        Problem::Errors => {
            format!("declaration file \"{specifier}\" has type errors; run lsc on it")
        }
    })
}

/// Adds the commands of `declarations` in the `[types]` table of the
/// project. Each entry is a path from the folder of `lucash.toml`, or a
/// package specifier with a file.
fn project_declarations(script: &Script<'_>, commands: &mut Commands) {
    let Some(config) = project::find(script.path) else {
        return;
    };
    let folder = config.parent().unwrap_or_else(|| Path::new(""));
    let problem = |message: String| {
        let text = format!("{}: {message}", config.display());
        Diagnostic::in_file(script.name, text)
    };
    let entries = match entries(&config) {
        Ok(entries) => entries,
        Err(message) => return commands.diagnostics.push(problem(message)),
    };
    for entry in entries {
        match declaration_of(script, folder, &entry) {
            Ok(declared) => commands.declared.extend(declared),
            Err(message) => commands.diagnostics.push(problem(message)),
        }
    }
}

fn declaration_of(
    script: &Script<'_>,
    folder: &Path,
    entry: &str,
) -> Result<Vec<CommandDeclaration>, String> {
    let path = if is_package(entry) {
        module_path(script, entry)
            .map_err(|reason| format!("cannot read the declaration file \"{entry}\": {reason}"))?
    } else {
        folder.join(entry)
    };
    read(&path).map_err(|problem| match problem {
        Problem::Unreadable(reason) => {
            format!("cannot read the declaration file \"{entry}\": {reason}")
        }
        Problem::Errors => format!("declaration file \"{entry}\" has type errors; run lsc on it"),
    })
}

/// Returns the entries of `declarations` in the `[types]` table. A file
/// that is not valid TOML has its own error, so it gives no entries here.
fn entries(config: &PathBuf) -> Result<Vec<String>, String> {
    let table = std::fs::read_to_string(config)
        .ok()
        .and_then(|text| text.parse::<toml::Table>().ok())
        .unwrap_or_default();
    let Some(value) = table
        .get("types")
        .and_then(toml::Value::as_table)
        .and_then(|types| types.get("declarations"))
    else {
        return Ok(Vec::new());
    };
    let message = || String::from("`declarations` in the [types] table must be a list of paths");
    value
        .as_array()
        .ok_or_else(message)?
        .iter()
        .map(|entry| entry.as_str().map(str::to_owned).ok_or_else(message))
        .collect()
}

enum Problem {
    Unreadable(String),
    Errors,
}

/// Reads the commands of a declaration file. A line that is not a
/// declaration is an error.
fn read(path: &Path) -> Result<Vec<CommandDeclaration>, Problem> {
    let text = std::fs::read_to_string(path).map_err(|error| {
        Problem::Unreadable(if error.kind() == ErrorKind::NotFound {
            String::from("the file does not exist")
        } else {
            error.to_string()
        })
    })?;
    declarations(&text).map_err(|_lines| Problem::Errors)?;
    Ok(commands(&text)
        .into_iter()
        .map(|(_line, command)| command)
        .collect())
}
