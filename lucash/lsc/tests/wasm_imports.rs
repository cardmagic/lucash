//! Numeric extension imports through the package cache, using the lsc CLI.

#[cfg(test)]
mod tests {
    use assert_cmd::Command;
    use lucash_lv::{cache::Cache, resolved::Resolved, version::Version};
    use std::{fs, path::Path};

    const SOURCE: &str = "github.com/acme/numeric";
    const MANIFEST: &str = "[package]\nmain = 'mod.wasm'\n[extension]\nabi = 'lucash-v1'\nbackend = 'wasm'\npermissions = {}\n";
    const DECLARATION: &str = "export function add(a: number, b: number): number\n";
    const ADD: &[u8] = &[
        0, 97, 115, 109, 1, 0, 0, 0, 1, 7, 1, 96, 2, 126, 126, 1, 126, 3, 2, 1, 0, 7, 7, 1, 3, 97,
        100, 100, 0, 0, 10, 9, 1, 7, 0, 32, 0, 32, 1, 124, 11,
    ];

    fn cache_extension(cache: &Path, declaration: &str) {
        let cache = Cache::new(cache);
        let staging = cache.staging().unwrap();
        fs::write(staging.path().join("lucash.toml"), MANIFEST).unwrap();
        fs::write(staging.path().join("mod.wasm"), ADD).unwrap();
        fs::write(staging.path().join("mod.d.lsh"), declaration).unwrap();
        let resolved = Resolved {
            version: Version::parse("1.0.0").unwrap(),
            tag: "v1.0.0".to_owned(),
            commit: "0".repeat(40),
            hash: cache.store(staging.path()).unwrap(),
            extension: true,
        };
        cache.record(SOURCE, &resolved).unwrap();
    }

    fn check(script: &str, declaration: &str) -> std::process::Output {
        let directory = tempfile::tempdir().unwrap();
        let cache = tempfile::tempdir().unwrap();
        cache_extension(cache.path(), declaration);
        let path = directory.path().join("main.lsh");
        fs::write(path, script).unwrap();
        Command::new(assert_cmd::cargo::cargo_bin!("lsc"))
            .current_dir(directory.path())
            .env_remove("LUCASH_LEVEL")
            .env("LUCASH_CACHE", cache.path())
            .arg("main.lsh")
            .output()
            .unwrap()
    }

    #[test]
    fn extension_imports_support_named_alias_and_namespace_calls() {
        for (import, call) in [
            ("import { add }", "add 2 3"),
            ("import { add as sum }", "sum 2 3"),
            ("import * as math", "math.add 2 3"),
        ] {
            let script = format!("# typed: strong\n{import} from \"gh:acme/numeric@^1\"\n{call}\n");
            let output = check(&script, DECLARATION);
            assert!(
                output.status.success(),
                "{}",
                String::from_utf8_lossy(&output.stdout)
            );
        }
    }

    #[test]
    fn extension_calls_reject_wrong_args_and_unknown_exports() {
        for (name, call, reason) in [
            ("add", "add two 3", "number"),
            ("add", "add 2", "arguments"),
            ("add", "add 1 2 3", "arguments"),
            ("add", "add 2.5 3", "i64"),
            ("add", "add 9223372036854775808 2", "i64"),
            ("missing", "missing 1 2", "does not export"),
        ] {
            let script = format!("import {{ {name} }} from \"gh:acme/numeric@^1\"\n{call}\n");
            let output = check(&script, DECLARATION);
            assert_eq!(output.status.code(), Some(1));
            assert!(
                String::from_utf8_lossy(&output.stdout).contains(reason),
                "{}",
                String::from_utf8_lossy(&output.stdout)
            );
        }
    }

    #[test]
    fn extension_return_types_are_used_in_typed_assignments() {
        let import = "import { add } from \"gh:acme/numeric@^1\"\n";
        for kind in ["number", "integer"] {
            let output = check(
                &format!("{import}declare result: {kind} = $(add 1 2)\n"),
                DECLARATION,
            );
            assert!(
                output.status.success(),
                "{}",
                String::from_utf8_lossy(&output.stdout)
            );
        }
        let rejected = check(
            &format!("{import}declare result: boolean = $(add 1 2)\n"),
            DECLARATION,
        );
        assert_eq!(rejected.status.code(), Some(1));
        assert!(String::from_utf8_lossy(&rejected.stdout).contains("returns an integer"));
    }

    #[test]
    fn bare_command_substitution_has_checked_numeric_arguments_and_result() {
        let import = "import { add } from \"gh:acme/numeric@^1\"\n";
        for kind in ["number", "integer"] {
            let output = check(
                &format!("{import}const answer: {kind} = $(add 2 3)\n"),
                DECLARATION,
            );
            assert!(
                output.status.success(),
                "{}",
                String::from_utf8_lossy(&output.stdout)
            );
        }
        for (declaration, reason) in [
            ("const answer: number = $(add two 3)", "i64"),
            ("const answer: number = $(add 2)", "arguments"),
            ("const answer: boolean = $(add 2 3)", "returns an integer"),
            ("const answer: 3 = $(add 2 3)", "returns an integer"),
        ] {
            let rejected = check(&format!("{import}{declaration}\n"), DECLARATION);
            assert_eq!(rejected.status.code(), Some(1));
            assert!(String::from_utf8_lossy(&rejected.stdout).contains(reason));
        }
    }

    #[test]
    fn extension_declaration_must_agree_with_binary_before_any_call() {
        let output = check(
            "import { add } from \"gh:acme/numeric@^1\"\n",
            "export function add(a: number): number",
        );
        assert_eq!(output.status.code(), Some(1));
        assert!(String::from_utf8_lossy(&output.stdout).contains("cannot import"));
    }
    #[test]
    fn wasm_calls_have_identical_crlf_diagnostics() {
        let import = "import { add } from \"gh:acme/numeric@^1\"\n";
        for (call, reason) in [
            ("add", "arguments"),
            ("add 1 2.5", "i64"),
            ("const answer: number = $(add 2)", "arguments"),
        ] {
            let source = format!("{import}{call}\n");
            let unix = check(&source, DECLARATION);
            let windows = check(&source.replace('\n', "\r\n"), DECLARATION);
            assert_eq!(windows.status.code(), Some(1));
            assert_eq!(windows.stdout, unix.stdout);
            assert!(String::from_utf8_lossy(&windows.stdout).contains(reason));
        }
    }
}
