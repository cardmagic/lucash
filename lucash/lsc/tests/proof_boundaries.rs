//! Verification respects the runtime namespace and the type checker's diagnostics.

#[cfg(test)]
mod tests {
    use std::{fs, process::Command};

    fn run(source: &str) -> (Option<i32>, String) {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("check.lsh");
        fs::write(&path, format!("# typed: strong\n{source}")).unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_lsc"))
            .arg("--verify")
            .arg(&path)
            .output()
            .unwrap();
        (
            output.status.code(),
            String::from_utf8(output.stdout).unwrap(),
        )
    }

    #[test]
    fn a_local_does_not_model_captured_output() {
        let (status, text) = run(
            "function f(): number\n  ensures result == 1\n{\n  const result: number = 1\n  return 0\n}\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(
            text.contains("verification skipped") && !text.contains("proven"),
            "{text}"
        );
    }

    #[test]
    fn shadowed_helpers_disable_proofs() {
        let (status, text) = run(
            "function __lucash_condition(): boolean {\n  return 1\n}\nfunction f(): boolean\n  ensures result\n{\n  if (true) { return 0 }\n  return 1\n}\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(
            text.contains("shadow") && !text.contains("proven"),
            "{text}"
        );
    }

    #[test]
    fn ordinary_shell_definitions_can_override_helpers() {
        let (status, text) = run(
            "# lsc-expect-error\n__lucash_condition() { return 1; }\nfunction f(): boolean\n  ensures result\n{\n  if (true) { return 0 }\n  return 1\n}\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(
            text.contains("shadow") && !text.contains("proven"),
            "{text}"
        );
    }

    #[test]
    fn a_namespace_is_distinct_from_a_builtin() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let directory = tempfile::tempdir().unwrap();
        fs::write(
            directory.path().join("lib.lsh"),
            "# typed: strong\nexport function ready(): boolean { return 0; }\n",
        )
        .unwrap();
        fs::write(directory.path().join("check.lsh"), "# typed: strong\nimport * as __lucash_tools from \"./lib.lsh\"\nfunction f(): boolean\n  ensures result\n{\n  return 0\n}\n").unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_lsc"))
            .current_dir(directory.path())
            .args(["--verify", "check.lsh"])
            .output()
            .unwrap();
        let text = String::from_utf8(output.stdout).unwrap();
        assert!(output.status.success() && text.contains("proven"), "{text}");
    }

    #[test]
    fn an_omitted_number_is_empty_text() {
        let (status, text) = run(
            "function f(n?: number): boolean\n  ensures result\n{\n  if (n * n >= 0) { return 0 }\n  return 1\n}\nf\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(
            text.contains("optional parameter") && !text.contains("proven"),
            "{text}"
        );
    }

    #[test]
    fn notes_cannot_satisfy_expected_errors() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source =
            "function f(): boolean\n  # lsc-expect-error\n  ensures result\n{\n  return 1\n}\n";
        assert_eq!(run(source), (Some(0), String::new()));
        let (status, text) = run(&source.replace("return 1", "return 0"));
        assert_eq!(status, Some(1), "{text}");
        assert!(text.contains("has no type error"), "{text}");
    }

    #[test]
    fn a_rounded_literal_does_not_support_an_exact_proof() {
        let (status, text) = run(
            "function f(x: number): boolean\n  requires x == 0.1\n  ensures x + 0.2 == 0.3\n{\n  return 0\n}\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(
            text.contains("rounding") && text.contains("skipped") && !text.contains("proven"),
            "{text}"
        );
    }

    #[test]
    fn skips_a_whole_number_that_rounds_in_a_mixed_comparison() {
        let (status, text) = run(
            "function f(): boolean\n  ensures 9007199254740993 > 9007199254740992.0\n{\n  return 0\n}\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(
            text.contains("rounding") && text.contains("skipped") && !text.contains("proven"),
            "{text}"
        );
    }

    #[test]
    fn distinguishes_the_real_model_and_orders_strings() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let (status, text) = run(
            "function f(x: number, text: string): boolean\n  requires x == 0.5 && text >= \"a\"\n  ensures x + 0.25 == 0.75 && \"a\" <= text && (text > \"a\" || text == \"a\")\n{\n  return 0\n}\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(
            text.contains("proven") && text.contains("exact reals") && text.contains("rounding"),
            "{text}"
        );
    }

    #[test]
    fn generated_blocks_do_not_shadow_helpers() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let (status, text) = run(
            "function it(name: string, body: block): boolean {\n  \"$body\"\n}\nit first do\n  echo x\ndone\nfunction f(): boolean\n  ensures result\n{\n  return 0\n}\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(text.contains("proven"), "{text}");
    }

    #[test]
    fn aliases_resolve_for_primitive_and_literal_domains() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = "type Count = number\ntype Mode = 1 | 2\nfunction f(n: Count, mode: Mode): boolean\n  requires n >= 00.5\n  ensures result && n >= 0.5 && mode > 0\n{\n  if (n > 000) {\n    return 0\n  }\n  return 1\n}\n";
        for script in [
            source.to_owned(),
            source.replace("return 0\n", "return 0\r\n"),
        ] {
            let (status, text) = run(&script);
            assert_eq!(status, Some(0), "{text}");
            assert!(text.contains("proven"), "{text}");
        }
    }

    #[test]
    fn skips_lossy_arguments_at_call_sites() {
        let (status, text) = run(
            "function positive(x: number): boolean\n  requires x > 0\n{\n  return 0\n}\npositive 9007199254740993\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(
            text.contains("skipped for `requires x > 0`") && text.contains("rounding"),
            "{text}"
        );
    }

    #[test]
    fn skips_calls_with_missing_arguments_or_with_default_or_rest_parameters() {
        for (parameters, call) in [
            ("x?: number", "need"),
            ("x: number = 1", "need"),
            ("x: number = 1", "need 1"),
            ("x: number, ...words: string[]", "need 1 word"),
        ] {
            let (status, text) = run(&format!(
                "function need({parameters}): boolean\n  requires x > 0\n  ensures result\n{{\n  return 0\n}}\n{call}\n",
            ));
            assert_eq!(status, Some(0), "{parameters} {text}");
            assert!(text.contains("skipped for `need`"), "{parameters} {text}");
            assert!(
                text.contains("skipped for `requires x > 0`"),
                "{parameters} {text}"
            );
            assert!(!text.contains("proven"), "{parameters} {text}");
        }
    }

    #[test]
    fn checks_a_supplied_optional_argument_without_proving_the_body() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let (status, text) = run(
            "function need(x?: number): boolean\n  requires x > 0\n  ensures result\n{\n  return 0\n}\nneed 1\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(text.contains("skipped for `need`"), "{text}");
        assert!(text.contains("proven `requires x > 0`"), "{text}");
        assert!(!text.contains("proven `ensures"), "{text}");
    }
}
