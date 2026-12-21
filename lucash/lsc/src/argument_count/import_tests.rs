use std::{fs, path::Path};

use crate::{Level, Script, check_script};

const SCALE: &str = "export function scale(service: string, replicas: number): boolean {\n  echo \"$service $replicas\"\n}\n";

const TOOLS: &str = "command nproc(): number\ncommand sleep(seconds: number): boolean\ncommand jq(...arguments: string[]): string\n";

fn directory_with(files: &[(&str, &str)]) -> tempfile::TempDir {
    let directory = tempfile::tempdir().unwrap();
    for (name, contents) in files {
        fs::write(directory.path().join(name), contents).unwrap();
    }
    directory
}

fn messages_for(directory: &Path, name: &str) -> Vec<String> {
    let path = directory.join(name);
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
fn a_call_of_an_imported_function_is_counted_under_each_name_of_the_import() {
    let directory = directory_with(&[
        ("ops.lsh", SCALE),
        (
            "main.lsh",
            "import { scale } from \"./ops.lsh\"\nimport { scale as resize } from \"./ops.lsh\"\nimport * as ops from \"./ops.lsh\"\nscale web\nresize web 3 extra\nops.scale\nops.scale web 3\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [
            "main.lsh:4:1: error: `scale` takes 2 arguments, but the call gives 1",
            "main.lsh:5:1: error: `resize` takes 2 arguments, but the call gives 3",
            "main.lsh:6:1: error: `ops.scale` takes 2 arguments, but the call gives 0",
        ]
    );
}

#[test]
fn a_call_of_a_function_of_a_declaration_file_is_counted() {
    let directory = directory_with(&[
        ("ops.lsh", SCALE),
        (
            "ops.d.lsh",
            "export function scale(service: string, replicas: number): boolean\n",
        ),
        (
            "main.lsh",
            "# typed: strong\nimport { scale } from \"./ops.lsh\"\nscale web 3 extra\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        ["main.lsh:3:1: error: `scale` takes 2 arguments, but the call gives 3"]
    );
}

#[test]
fn a_call_of_a_declared_command_is_counted() {
    let directory = directory_with(&[
        ("tools.d.lsh", TOOLS),
        (
            "main.lsh",
            "import \"./tools.d.lsh\"\nnproc --all\nsleep\nsleep 1 2\nsleep 1\njq -r .name data.json\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [
            "main.lsh:2:1: error: `nproc` takes no arguments, but the call gives 1",
            "main.lsh:3:1: error: `sleep` takes 1 argument, but the call gives 0",
            "main.lsh:4:1: error: `sleep` takes 1 argument, but the call gives 2",
        ]
    );
}
