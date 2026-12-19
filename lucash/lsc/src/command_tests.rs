use std::{fs, path::Path};

use crate::{Level, Script, check_script};

const TOOLS: &str = "# External commands\ncommand nproc(): number\ncommand whoami(): string\ncommand sleep(seconds: number): boolean\ncommand jq(...arguments: string[]): string\n";

fn folder_with(files: &[(&str, &str)]) -> tempfile::TempDir {
    let folder = tempfile::tempdir().unwrap();
    for (name, contents) in files {
        let path = folder.path().join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, contents).unwrap();
    }
    folder
}

fn messages_for(folder: &Path, name: &str) -> Vec<String> {
    let path = folder.join(name);
    let source = fs::read_to_string(&path).unwrap();
    check_script(&Script {
        name,
        path: &path,
        source: &source,
        floor: Level::Off,
        packages: crate::Mode::ReadOnly,
    })
    .iter()
    .map(ToString::to_string)
    .collect()
}

#[test]
fn a_literal_argument_of_a_declared_command_is_checked_like_a_typed_call() {
    let folder = folder_with(&[
        ("tools.d.lsh", TOOLS),
        (
            "main.lsh",
            "import \"./tools.d.lsh\"\nsleep soon\nsleep 5\njq -r .name data.json\n",
        ),
    ]);

    assert_eq!(
        messages_for(folder.path(), "main.lsh"),
        [
            "main.lsh:2:7: error: argument 1 of `sleep` must be a number, but \"soon\" is not a number"
        ]
    );
}

#[test]
fn the_output_of_a_declared_command_has_its_return_type() {
    let folder = folder_with(&[
        ("tools.d.lsh", TOOLS),
        (
            "main.lsh",
            "import \"./tools.d.lsh\"\nlocal cores: number = $(nproc)\nlocal user: number = $(whoami)\n",
        ),
    ]);

    assert_eq!(
        messages_for(folder.path(), "main.lsh"),
        ["main.lsh:3:1: error: `user` must be a number, but `whoami` returns a string"]
    );
}

#[test]
fn a_function_of_the_file_with_the_name_of_a_command_wins() {
    let folder = folder_with(&[
        ("tools.d.lsh", TOOLS),
        (
            "main.lsh",
            "import \"./tools.d.lsh\"\nfunction sleep(label: string) {\n  echo \"$label\"\n}\nsleep soon\n",
        ),
    ]);

    assert_eq!(
        messages_for(folder.path(), "main.lsh"),
        Vec::<String>::new()
    );
}

#[test]
fn the_declarations_of_the_project_apply_to_each_file_of_the_project() {
    let folder = folder_with(&[
        (
            "lucash.toml",
            "[types]\ndeclarations = [\"types/tools.d.lsh\"]\n",
        ),
        ("types/tools.d.lsh", TOOLS),
        ("bin/main.lsh", "sleep soon\n"),
    ]);

    assert_eq!(
        messages_for(folder.path(), "bin/main.lsh"),
        [
            "bin/main.lsh:1:7: error: argument 1 of `sleep` must be a number, but \"soon\" is not a number"
        ]
    );
}

#[test]
fn a_missing_declaration_file_of_the_project_is_an_error_in_each_file() {
    let folder = folder_with(&[
        ("lucash.toml", "[types]\ndeclarations = [\"tools.d.lsh\"]\n"),
        ("main.lsh", "echo start\n"),
    ]);
    let config = folder.path().join("lucash.toml");

    assert_eq!(
        messages_for(folder.path(), "main.lsh"),
        [format!(
            "main.lsh: error: {}: cannot read the declaration file \"tools.d.lsh\": the file does not exist",
            config.display()
        )]
    );
}

#[test]
fn declarations_that_are_not_a_list_of_text_are_an_error() {
    let folder = folder_with(&[
        ("lucash.toml", "[types]\ndeclarations = \"tools.d.lsh\"\n"),
        ("main.lsh", "echo start\n"),
    ]);
    let config = folder.path().join("lucash.toml");

    assert_eq!(
        messages_for(folder.path(), "main.lsh"),
        [format!(
            "main.lsh: error: {}: `declarations` in the [types] table must be a list of paths",
            config.display()
        )]
    );
}

#[test]
fn an_import_of_a_missing_declaration_file_is_an_error_at_the_import() {
    let folder = folder_with(&[("main.lsh", "import \"./tools.d.lsh\"\nsleep 1\n")]);

    assert_eq!(
        messages_for(folder.path(), "main.lsh"),
        ["main.lsh:1:1: error: cannot import \"./tools.d.lsh\": the file does not exist"]
    );
}

#[test]
fn an_import_of_a_declaration_file_with_errors_is_an_error_at_the_import() {
    let folder = folder_with(&[
        ("tools.d.lsh", "command nproc(): huge\n"),
        ("main.lsh", "import \"./tools.d.lsh\"\n"),
    ]);

    assert_eq!(
        messages_for(folder.path(), "main.lsh"),
        ["main.lsh:1:1: error: declaration file \"./tools.d.lsh\" has type errors; run lsc on it"]
    );
}

#[test]
fn an_import_of_a_declaration_file_binds_no_names() {
    let folder = folder_with(&[
        ("tools.d.lsh", TOOLS),
        ("main.lsh", "import { nproc } from \"./tools.d.lsh\"\n"),
    ]);

    assert_eq!(
        messages_for(folder.path(), "main.lsh"),
        [
            "main.lsh:1:1: error: a declaration file binds no names; write `import \"./tools.d.lsh\"`"
        ]
    );
}

#[test]
fn a_strong_file_can_import_a_declaration_file_of_commands() {
    let folder = folder_with(&[
        ("tools.d.lsh", TOOLS),
        (
            "main.lsh",
            "# typed: strong\nimport \"./tools.d.lsh\"\nconst cores: number = 4\nsleep 5\n",
        ),
    ]);

    assert_eq!(
        messages_for(folder.path(), "main.lsh"),
        Vec::<String>::new()
    );
}

#[test]
fn a_declaration_file_of_commands_needs_no_module() {
    let folder = folder_with(&[
        ("tools.d.lsh", TOOLS),
        ("broken.d.lsh", "command nproc(): number\ncommand nproc\n"),
    ]);

    assert_eq!(
        messages_for(folder.path(), "tools.d.lsh"),
        Vec::<String>::new()
    );
    assert_eq!(
        messages_for(folder.path(), "broken.d.lsh"),
        [
            "broken.d.lsh:2:1: error: this line is not a declaration; a declaration has no body and no value"
        ]
    );
}
