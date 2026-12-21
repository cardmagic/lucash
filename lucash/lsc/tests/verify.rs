//! End-to-end verification diagnostics.

#[cfg(test)]
mod tests {
    use std::{fs, process::Command};

    fn check(source: &str) -> (Option<i32>, String) {
        let directory = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("check.lsh"), source).unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_lsc"))
            .current_dir(directory.path())
            .env_remove("LUCASH_LEVEL")
            .args(["--verify", "check.lsh"])
            .output()
            .unwrap();
        (
            output.status.code(),
            String::from_utf8(output.stdout).unwrap(),
        )
    }

    const SIGN: &str = "# typed: strong
function sign(x: number, flip: boolean): boolean
  requires x != 0
  ensures result == (flip ? x < 0 : x > 0)
  ensures status == 0 || status == 3
{
  const square: number = x * x
  var yes: boolean = false
  if (square > 0 && !flip) {
    if (x - 1 + 1 > 0) {
      yes=true
    }
  } else if (-x > 0) {
    yes=true
  } else {
    return 3
  }
  if (yes) {
    return 0
  }
  return 3
}
";

    #[test]
    fn checks_each_postcondition_on_all_paths() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let (status, output) = check(SIGN);
        assert_eq!(status, Some(0), "{output}");
        assert_eq!(output.matches("proven").count(), 2, "{output}");
        let (failed, failure) = check(
            &SIGN
                .replace("x != 0", "x >= 0")
                .replace("x > 0)", "x >= 0)"),
        );
        assert_eq!(failed, Some(1), "{failure}");
        assert!(
            failure.contains("check.lsh:4:") && failure.contains("error: cannot prove `ensures"),
            "{failure}"
        );
    }

    #[test]
    fn reports_skips_without_failing() {
        for source in [
            SIGN.replace("x * x", "x / 2"),
            SIGN.replace("return 3", "echo hello"),
            SIGN.replace("strong", "basic"),
        ] {
            let (status, output) = check(&source);
            assert_eq!(status, Some(0), "{output}");
            assert!(output.contains("note: verification skipped"), "{output}");
        }
    }

    #[test]
    fn missing_solver_is_reported_once_and_does_not_hide_errors() {
        let directory = tempfile::tempdir().unwrap();
        for name in ["a", "b"] {
            fs::write(directory.path().join(name), SIGN).unwrap();
        }
        fs::write(directory.path().join("bad"), "const x: number = \"bad\"\n").unwrap();
        let mut command = Command::new(env!("CARGO_BIN_EXE_lsc"));
        command
            .current_dir(directory.path())
            .env("PATH", directory.path())
            .args(["--verify", "a", "b"]);
        let output = command.output().unwrap();
        assert!(output.status.success(), "{output:?}");
        assert_eq!(
            String::from_utf8_lossy(&output.stdout)
                .matches("z3 not found")
                .count(),
            1
        );
        let bad = command.arg("bad").output().unwrap();
        assert_eq!(bad.status.code(), Some(1));
        assert!(String::from_utf8_lossy(&bad.stdout).contains("bad:1:"));
    }

    #[test]
    fn literal_domains_and_null_are_constrained() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r#"# typed: strong
function select_mode(mode: "fast" | "safe", count: 1 | 2, flag: true | false): boolean
  ensures result && (mode == "fast" || mode == "safe") && count >= 1 && count <= 2
  ensures flag != null && null == null
{
  return 0
}
"#;
        let (status, output) = check(source);
        assert_eq!(status, Some(0), "{output}");
        assert_eq!(output.matches("proven").count(), 2, "{output}");
    }

    #[test]
    fn unsafe_or_partial_operations_are_not_proven() {
        for body in [
            "return 0 | cat",
            "return 0 > temporary",
            "const item = [1,2]",
            "const item = 1 % 2",
            "while (true) { return 0 }",
            "const item = \"$(date)\"",
            "return 257",
        ] {
            let source = format!(
                "# typed: strong\nfunction probe(): boolean\n  ensures result\n{{\n  {body}\n}}\n"
            );
            let (status, output) = check(&source);
            assert_eq!(status, Some(0), "{source} {output}");
            assert!(output.contains("verification skipped"), "{source} {output}");
        }
    }
}
