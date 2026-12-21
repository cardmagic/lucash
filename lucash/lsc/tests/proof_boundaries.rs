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
    fn distinguishes_the_real_model_and_orders_strings() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let (status, text) = run(
            "function f(x: number, text: string): boolean\n  requires x == 0.1 && text >= \"a\"\n  ensures x + 0.2 == 0.3 && \"a\" <= text && (text > \"a\" || text == \"a\")\n{\n  return 0\n}\n",
        );
        assert_eq!(status, Some(0), "{text}");
        assert!(
            text.contains("proven") && text.contains("exact reals") && text.contains("rounding"),
            "{text}"
        );
    }
}
