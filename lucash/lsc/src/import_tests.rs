use std::{fs, path::Path};

use crate::{Level, Script, check_script};

const IMPORT: &str = "import { greet } from \"./lib.lsh\"\ngreet world\n";

fn messages_in(directory: &Path, source: &str) -> Vec<String> {
    let path = directory.join("main.lsh");
    let script = Script {
        name: "main.lsh",
        path: &path,
        source,
        floor: Level::Off,
        packages: crate::Mode::ReadOnly,
    };
    check_script(&script)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn with_module(module: &str) -> tempfile::TempDir {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("lib.lsh"), module).unwrap();
    directory
}

const GREET: &str = "export function greet(name: string) {\n  echo \"hello $name\"\n}\n";

#[test]
fn a_strong_import_of_a_module_without_a_level_is_an_error_at_the_import() {
    let directory = with_module(GREET);

    assert_eq!(
        messages_in(directory.path(), &format!("# typed: strong\n{IMPORT}")),
        [
            "main.lsh:2:1: error: module \"./lib.lsh\" is not strict or strong; add `# typed: strict` to it"
        ]
    );
}

#[test]
fn a_strong_import_of_a_strict_or_strong_module_is_allowed() {
    for level in ["strict", "strong"] {
        let directory = with_module(&format!("# typed: {level}\n{GREET}"));

        assert_eq!(
            messages_in(directory.path(), &format!("# typed: strong\n{IMPORT}")),
            Vec::<String>::new()
        );
    }
}

#[test]
fn a_strong_import_of_a_missing_module_is_an_error() {
    let directory = tempfile::tempdir().unwrap();

    assert_eq!(
        messages_in(directory.path(), &format!("# typed: strong\n{IMPORT}")),
        ["main.lsh:2:1: error: cannot import \"./lib.lsh\": the file does not exist"]
    );
}

#[test]
fn a_strict_import_of_a_module_without_a_level_is_allowed() {
    let directory = with_module(GREET);

    assert_eq!(
        messages_in(directory.path(), &format!("# typed: strict\n{IMPORT}")),
        Vec::<String>::new()
    );
}

#[cfg(unix)]
#[test]
fn a_relative_import_starts_from_the_real_path_of_a_symlinked_script() {
    let directory = tempfile::tempdir().unwrap();
    let real = directory.path().join("real");
    let link = directory.path().join("link");
    fs::create_dir_all(&real).unwrap();
    fs::create_dir_all(&link).unwrap();
    fs::write(real.join("lib.lsh"), format!("# typed: strict\n{GREET}")).unwrap();
    fs::write(real.join("main.lsh"), format!("# typed: strong\n{IMPORT}")).unwrap();
    std::os::unix::fs::symlink(real.join("main.lsh"), link.join("main.lsh")).unwrap();

    assert_eq!(
        messages_in(&link, &format!("# typed: strong\n{IMPORT}")),
        Vec::<String>::new()
    );
}

fn with_files(files: &[(&str, &str)]) -> tempfile::TempDir {
    let directory = tempfile::tempdir().unwrap();
    for (name, contents) in files {
        fs::write(directory.path().join(name), contents).unwrap();
    }
    directory
}

const LIB: &str = "# typed: strong\nexport function greet(name: string): boolean {\n  echo \"hello $name\"\n}\nfunction hidden(): boolean {\n  echo hidden\n}\n";

#[test]
fn each_name_that_the_module_does_not_export_is_an_error_at_the_name() {
    let directory = with_files(&[("lib.lsh", LIB)]);
    let source = "#!/usr/bin/env lucash\n# typed: strong\nimport { greet, farewell, hidden as secret } from \"./lib.lsh\"\ngreet world\n";

    assert_eq!(
        messages_in(directory.path(), source),
        [
            "main.lsh:3:17: error: \"./lib.lsh\" does not export `farewell`",
            "main.lsh:3:27: error: \"./lib.lsh\" does not export `hidden`",
        ]
    );
}

#[test]
fn a_name_that_the_module_does_not_export_is_an_error_at_each_level_except_off() {
    let directory = with_files(&[("lib.lsh", LIB)]);
    for directive in ["", "# typed: basic\n", "# typed: strict\n"] {
        let source = format!("{directive}import {{ farewell }} from \"./lib.lsh\"\n");

        assert_eq!(
            messages_in(directory.path(), &source),
            [format!(
                "main.lsh:{}:10: error: \"./lib.lsh\" does not export `farewell`",
                directive.lines().count() + 1
            )]
        );
    }
    let off = "# typed: off\nimport { farewell } from \"./lib.lsh\"\n";
    assert_eq!(messages_in(directory.path(), off), Vec::<String>::new());
}

#[test]
fn each_export_form_and_a_function_with_a_contract_can_be_imported() {
    let module = "# typed: strong\nexport function greet(name: string): boolean {\n  echo \"hello $name\"\n}\nexport const port: number = 8080\nexport var count: number = 2\nexport type Port = number\nexport function scale(replicas: number): boolean\n  requires replicas >= 1\n  ensures status == 0\n{\n  echo \"scale $replicas\"\n}\n";
    let directory = with_files(&[("lib.lsh", module)]);
    let source = "import { greet, port, count, Port, scale as resize } from \"./lib.lsh\"\nimport { __lucash_body_scale } from \"./lib.lsh\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        ["main.lsh:2:10: error: \"./lib.lsh\" does not export `__lucash_body_scale`"]
    );
}

#[test]
fn a_module_without_export_lines_exports_each_function_that_it_defines() {
    let module = "greet() { echo \"hello $1\"; }\nfunction shout {\n  echo \"$1!\"\n}\nfunction typed(name: string): boolean {\n  echo \"$name\"\n}\nfunction probe(host: string): boolean\n  ensures status == 0\n{\n  echo \"probe $host\"\n}\nif false; then\n  later() { :; }\nfi\nconst port: number = 80\nimport { greet as welcome } from \"./lib.lsh\"\n";
    let directory = with_files(&[("legacy.sh", module), ("lib.lsh", LIB)]);
    let source = "import { greet, shout, typed, probe, later } from \"./legacy.sh\"\nimport { port, welcome, __lucash_body_probe } from \"./legacy.sh\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        [
            "main.lsh:2:10: error: \"./legacy.sh\" does not export `port`",
            "main.lsh:2:16: error: \"./legacy.sh\" does not export `welcome`",
            "main.lsh:2:25: error: \"./legacy.sh\" does not export `__lucash_body_probe`",
        ]
    );
}

#[test]
fn a_module_without_export_lines_that_runs_eval_can_export_any_name() {
    let module = "eval \"$(generate_functions)\"\n";
    let directory = with_files(&[("legacy.sh", module)]);
    let source = "import { anything } from \"./legacy.sh\"\n";

    assert_eq!(messages_in(directory.path(), source), Vec::<String>::new());
}

#[test]
fn a_name_that_the_module_only_imports_is_not_an_export_of_the_module() {
    let relay = "# typed: strong\nimport { greet } from \"./lib.lsh\"\nexport function wave(): boolean {\n  greet world\n}\n";
    let directory = with_files(&[("lib.lsh", LIB), ("relay.lsh", relay)]);
    let source = "import { wave, greet } from \"./relay.lsh\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        ["main.lsh:1:16: error: \"./relay.lsh\" does not export `greet`"]
    );
}

#[test]
fn a_namespace_import_or_an_import_without_names_lists_no_name() {
    let directory = with_files(&[("lib.lsh", LIB)]);
    let source = "import * as lib from \"./lib.lsh\"\nimport \"./lib.lsh\"\nlib.greet world\n";

    assert_eq!(messages_in(directory.path(), source), Vec::<String>::new());
}

#[test]
fn a_module_that_lsc_cannot_find_or_parse_gives_no_error_for_its_names() {
    let directory = with_files(&[("broken.lsh", "if true; then\n")]);
    let source =
        "import { farewell } from \"./missing.lsh\"\nimport { farewell } from \"./broken.lsh\"\n";

    assert_eq!(messages_in(directory.path(), source), Vec::<String>::new());
    assert_eq!(
        messages_in(directory.path(), &format!("# typed: strong\n{source}")),
        [
            "main.lsh:2:1: error: cannot import \"./missing.lsh\": the file does not exist",
            "main.lsh:3:1: error: module \"./broken.lsh\" is not strict or strong; add `# typed: strict` to it",
        ]
    );
}

#[test]
fn a_module_with_a_declaration_file_exports_the_names_of_the_module() {
    let module = "export function greet(name: string): boolean {\n  echo \"hello $name\"\n}\nexport function wave(): boolean {\n  echo wave\n}\n";
    let declaration = "export function greet(name: string): boolean\n";
    let directory = with_files(&[("lib.lsh", module), ("lib.d.lsh", declaration)]);
    let source = "# typed: strong\nimport { greet, wave, farewell } from \"./lib.lsh\"\nimport { greet } from \"./lib.d.lsh\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        [
            "main.lsh:2:23: error: \"./lib.lsh\" does not export `farewell`",
            "main.lsh:3:1: error: a declaration file binds no names; write `import \"./lib.d.lsh\"`",
        ]
    );
}

#[test]
fn a_standard_module_exports_the_names_of_its_export_lines() {
    let directory = tempfile::tempdir().unwrap();
    let source = "import { run-cli, run-clu } from \"std:cli\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        ["main.lsh:1:19: error: \"std:cli\" does not export `run-clu`"]
    );
}

#[test]
fn a_module_that_runs_a_command_from_an_expansion_can_export_any_name() {
    let greet = "export function greet(): boolean {\n  echo hi\n}\n";
    let dynamic =
        format!("{greet}run=eval\n\"$run\" \"export function wave(): boolean {{ echo wave; }}\"\n");
    let probe = format!("{greet}command -v jq > /dev/null\n");
    let directory = with_files(&[("dynamic.lsh", &dynamic), ("probe.lsh", &probe)]);
    let source = "import { wave } from \"./dynamic.lsh\"\nimport { wave } from \"./probe.lsh\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        ["main.lsh:2:10: error: \"./probe.lsh\" does not export `wave`"]
    );
}
