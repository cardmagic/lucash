//! End-to-end verification diagnostics.

#[cfg(test)]
#[path = "verify/bash.rs"]
mod bash;

#[cfg(test)]
#[path = "verify/diagnostics.rs"]
mod diagnostics;

#[cfg(test)]
mod tests {
    use std::{fs, process::Command};

    pub fn check(source: &str) -> (Option<i32>, String) {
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
            "const item = 1 % 0",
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

    #[test]
    fn proves_a_riemann_sum_bound_and_refutes_a_shorter_one() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = include_str!("riemann.lsh");
        let (status, output) = check(source);
        assert_eq!(status, Some(0), "{output}");
        assert!(output.contains("proven"), "{output}");
        let (broken, error) =
            check(&source.replace("area - left <= gap", "area - left <= h * (y1 - y0)"));
        assert_eq!(broken, Some(1), "{error}");
        for part in [
            "check.lsh:5:",
            "ensures result",
            "counterexample:",
            "h=",
            "y2=",
            "area=",
            "result=false",
            "status=1",
        ] {
            assert!(error.contains(part), "{error}");
        }
    }

    #[test]
    fn checks_string_predicates_and_unicode_trim() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r#"# typed: strong
function test_text(name: string): boolean
  requires name.startsWith("é") && name.endsWith("!")
  ensures result == (name.length >= 2 && name.includes("é"))
{
  return 0
}
function shortened(name: string): boolean
  ensures name.trim().length <= name.length
{
  return 0
}
function trimmed(name: string): boolean
  requires name == "　 hello  "
  ensures name.trim() == "hello"
{
  return 0
}
"#;
        let (status, output) = check(source);
        assert_eq!(status, Some(0), "{output}");
        assert_eq!(output.matches("proven").count(), 3, "{output}");
        let (broken, error) = check(&source.replace(">= 2", "> 2"));
        assert_eq!(broken, Some(1), "{error}");
        assert!(error.contains("name="), "{error}");
    }

    #[test]
    fn checks_top_level_calls_and_typed_initializers() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let definition = "# typed: strong\nfunction positive(x: number): boolean\n  requires x > 0\n{\n  return 0\n}\n";
        for statement in [
            "const n: number = 1\npositive \"$n\"",
            "function test(n: number): boolean\n  requires n >= 0\n{\n  const ok: boolean = positive(n + 1)\n  return 0\n}",
        ] {
            let source = format!("{definition}{statement}\n");
            let (status, output) = check(&source);
            assert_eq!(status, Some(0), "{output}");
            assert!(
                output.contains("proven `requires x > 0`"),
                "{source} {output}"
            );
            let (failed, error) = check(&source.replace(" 1", " 0"));
            assert_eq!(failed, Some(1), "{source} {error}");
            assert!(error.contains("counterexample: n=0"), "{error}");
        }
    }

    #[test]
    fn keeps_obligations_on_pure_prefixes_and_sibling_paths() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let header = "# typed: strong\nfunction need(n: number): boolean\n  requires n > 0\n{\n  return 0\n}\n";
        for caller in [
            "function use(x: number): boolean { need \"$x\"; }",
            "function use(x: number): { ok: boolean } { need \"$x\"; }",
            "function use(x: number): boolean {\n  need \"$x\"\n  echo after | cat\n}",
            "function use(x: number): boolean {\n  if (x > 0) {\n    need \"$x\"\n  }\n  need \"$x\"\n}",
            "function use(x: number): boolean {\n  if (x > 0) {\n    const value: string = \"a\"\n  } else {\n    const value: number = x\n  }\n  need \"$value\"\n}",
        ] {
            let (status, text) = check(&format!("{header}{caller}\n"));
            assert_eq!(status, Some(1), "{caller} {text}");
            assert!(
                text.contains("cannot prove `requires n > 0`") && text.contains("x="),
                "{caller} {text}"
            );
        }
        let (status, text) = check(&format!(
            "{header}function use(x: number): boolean {{\n  echo first\n  const flag: boolean = need(x)\n}}\n"
        ));
        assert_eq!(status, Some(0), "{text}");
        assert!(text.contains("skipped for call of `need`"), "{text}");
    }

    #[test]
    fn no_dangling_label_for_an_empty_model() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let (status, text) = check(
            "# typed: strong\nfunction need(n: number): boolean\n  requires n > 0\n{\n  return 0\n}\nconst flag: boolean = need(-1)\n",
        );
        assert_eq!(status, Some(1), "{text}");
        assert!(
            text.contains("cannot prove") && !text.contains("counterexample:"),
            "{text}"
        );
    }

    #[test]
    fn resolves_aliases_on_both_sides_of_a_call() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = "# typed: strong
type Count = number
function positive(x: Count): boolean
  requires x > 0
{
  return 0
}
function test(n: Count): boolean
  requires n >= 0
{
  const ok: boolean = positive(n + 1)
  return 0
}
";
        let (status, output) = check(source);
        assert_eq!(status, Some(0), "{output}");
        assert!(output.contains("proven `requires x > 0`"), "{output}");
        let (failed, failure) = check(&source.replace("n + 1", "n"));
        assert_eq!(failed, Some(1), "{failure}");
        assert!(failure.contains("n=0"), "{failure}");
    }
}
