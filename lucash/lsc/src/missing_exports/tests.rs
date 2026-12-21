use std::{fs, path::Path};

use crate::{Level, Script, check_script};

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

const INNER: &str = "  export function inner(): boolean {\n    echo inner\n  }\n";

#[test]
fn a_module_with_export_lines_only_in_a_function_body_exports_each_function() {
    let module = format!("greet() {{ echo \"hello $1\"; }}\nsetup() {{\n{INNER}}}\n");
    let called =
        "greet() { echo \"hello $1\"; }\nsetup() {\n  export const port: number = 80\n}\nsetup\n";
    let directory = with_files(&[("lib.lsh", &module), ("called.lsh", called)]);
    let source =
        "import { greet, setup, nope } from \"./lib.lsh\"\nimport { port } from \"./called.lsh\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        ["main.lsh:1:24: error: \"./lib.lsh\" does not export `nope`"]
    );
}

#[test]
fn an_export_line_in_a_function_body_counts_only_if_the_module_can_call_the_function() {
    let module =
        format!("export function greet(): boolean {{\n  echo hi\n}}\nwrapper() {{\n{INNER}}}\n");
    let called = format!("{module}wrapper\n");
    let directory = with_files(&[("lib.lsh", &module), ("called.lsh", &called)]);
    let source = "import { greet, inner, wrapper } from \"./lib.lsh\"\nimport { greet, inner } from \"./called.lsh\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        [
            "main.lsh:1:17: error: \"./lib.lsh\" does not export `inner`",
            "main.lsh:1:24: error: \"./lib.lsh\" does not export `wrapper`",
        ]
    );
}

#[test]
fn a_module_with_an_export_line_in_a_branch_at_the_top_level_is_not_checked() {
    let module = "export function greet(): boolean {\n  echo hi\n}\nif [[ -n \"${EXTRA:-}\" ]]; then\n  export function extra(): boolean {\n    echo extra\n  }\nfi\n";
    let directory = with_files(&[("lib.lsh", module)]);
    let source = "import { greet, nope } from \"./lib.lsh\"\n";

    assert_eq!(messages_in(directory.path(), source), Vec::<String>::new());
}

#[test]
fn a_module_with_an_export_name_that_is_not_fixed_text_is_not_checked() {
    let greet = "export function greet(): boolean {\n  echo hi\n}\n";
    let expanded = format!("{greet}name=extra\n__lucash_export \"$name\"\n");
    let substituted = format!("{greet}__lucash_export \"$(printf extra)\"\n");
    let process =
        "greet() { echo hi; }\nextra() { echo extra; }\n__lucash_export extra <(true)\ntrue\n";
    let directory = with_files(&[
        ("expanded.lsh", &expanded),
        ("substituted.lsh", &substituted),
        ("process.lsh", process),
    ]);
    let source = "import { greet, extra } from \"./expanded.lsh\"\nimport { greet, extra } from \"./substituted.lsh\"\nimport { greet, extra } from \"./process.lsh\"\n";

    assert_eq!(messages_in(directory.path(), source), Vec::<String>::new());
}

#[test]
fn a_quoted_export_command_and_a_quoted_call_count_as_bash_runs_them() {
    let quoted = "greet() { echo hi; }\nconst port: number = 80\n\"__lucash_export\" port\n";
    let called =
        "greet() { echo hi; }\nsetup() {\n  export const port: number = 80\n}\n\"set\"\"up\"\n";
    let directory = with_files(&[("quoted.lsh", quoted), ("called.lsh", called)]);
    let source =
        "import { port, greet } from \"./quoted.lsh\"\nimport { port } from \"./called.lsh\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        ["main.lsh:1:16: error: \"./quoted.lsh\" does not export `greet`"]
    );
}

#[test]
fn an_export_command_without_exactly_one_name_exports_nothing() {
    let greet = "export function greet(): boolean {\n  echo hi\n}\n";
    let extra = "extra() { echo extra; }\n";
    let two = format!("{greet}{extra}__lucash_export extra more\ntrue\n");
    let two_only = format!("greet() {{ echo hi; }}\n{extra}__lucash_export extra more\ntrue\n");
    let none = "greet() { echo hi; }\n__lucash_export\ntrue\n";
    let expanded = format!("greet() {{ echo hi; }}\n{extra}__lucash_export extra $more\ntrue\n");
    let directory = with_files(&[
        ("two.lsh", &two),
        ("two_only.lsh", &two_only),
        ("none.lsh", none),
        ("expanded.lsh", &expanded),
    ]);
    let source = "import { greet, extra } from \"./two.lsh\"\nimport { greet, extra } from \"./two_only.lsh\"\nimport { greet, nope } from \"./none.lsh\"\nimport { nope } from \"./expanded.lsh\"\n";

    assert_eq!(
        messages_in(directory.path(), source),
        [
            "main.lsh:1:17: error: \"./two.lsh\" does not export `extra`",
            "main.lsh:3:17: error: \"./none.lsh\" does not export `nope`",
        ]
    );
}

#[test]
fn an_import_in_the_block_of_a_call_reports_at_the_column_in_the_source() {
    let retry = "# typed: strong\nexport function retry(times: number, body: block): boolean {\n  \"$body\"\n}\n";
    let directory = with_files(&[("retry.lsh", retry), ("lib.lsh", LIB)]);
    let source = "import { retry } from \"./retry.lsh\"\nretry 3 do\n  import { greet, nope } from \"./lib.lsh\"\ndone\nretry 2 { import { nope } from \"./lib.lsh\"; }\n";

    assert_eq!(
        messages_in(directory.path(), source),
        ["main.lsh:3:19: error: \"./lib.lsh\" does not export `nope`"]
    );
}
