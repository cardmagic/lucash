//! End-to-end integer and remainder proof behavior.

#[cfg(test)]
mod tests {
    use std::{fs, process::Command};

    fn check(source: &str) -> (Option<i32>, String) {
        let directory = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("test.lsh"), source).unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_lsc"))
            .current_dir(directory.path())
            .env_remove("LUCASH_LEVEL")
            .args(["--verify", "test.lsh"])
            .output()
            .unwrap();
        (
            output.status.code(),
            String::from_utf8(output.stdout).unwrap(),
        )
    }

    #[test]
    fn whole_number_precondition_proves_and_refutes() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r"# typed: strong
function check(keep: number): boolean
  requires keep >= 1 && keep % 1 == 0
  ensures keep == 1 || keep >= 2
{
  return 0
}
";
        let (code, result) = check(source);
        assert_eq!(code, Some(0), "{result}");
        assert!(
            result.contains("proven") && !result.contains("skipped"),
            "{result}"
        );
        let (failed, failure) = check(&source.replace("keep % 1 == 0", "keep % 1 == 0.5"));
        assert_eq!(failed, Some(1), "{failure}");
        assert!(failure.contains("counterexample"), "{failure}");
    }

    #[test]
    fn negative_remainders_and_fractional_remainders() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r"# typed: strong
function check(): boolean
  ensures -7 % 3 == -1 && 7 % -3 == 1 && -7.5 % -2 == -1.5
{
  return 0
}
";
        let (code, result) = check(source);
        assert_eq!(code, Some(0), "{result}");
        assert!(
            result.contains("proven") && !result.contains("skipped"),
            "{result}"
        );
    }

    #[test]
    fn remainder_bindings_do_not_capture_parameters_or_nested_terms() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r"# typed: strong
function check(a: integer, b: integer, q: integer): boolean
  requires a == 7 && b == 6 && q == 5
  ensures (a % 3) % 2 == 1 && b == 6 && q == 5
{
  return 0
}
";
        let (code, result) = check(source);
        assert_eq!(code, Some(0), "{result}");
        assert!(
            result.contains("proven") && !result.contains("skipped"),
            "{result}"
        );
    }

    #[test]
    fn integer_parameter_is_integral_without_a_guard() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r"# typed: strong
function check(days: integer): boolean
  requires days >= 1
  ensures days == 1 || days >= 2
{
  return 0
}
";
        let (code, result) = check(source);
        assert_eq!(code, Some(0), "{result}");
        assert!(
            result.contains("proven") && !result.contains("skipped"),
            "{result}"
        );
        let (failed, failure) = check(&source.replace("days: integer", "days: number"));
        assert_eq!(failed, Some(1), "{failure}");
        assert!(failure.contains("counterexample"), "{failure}");
    }

    #[test]
    fn zero_or_symbolic_remainder_is_not_reported_as_proven() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        for (divisor, reason) in [
            ("0", "remainder divisor may be zero"),
            ("d", "remainder divisor is not a literal"),
        ] {
            let source = format!(
                "# typed: strong
function check(d: number): boolean
  ensures d % {divisor} == d % {divisor}
{{
  return 0
}}
"
            );
            let (code, result) = check(&source);
            assert_eq!(code, Some(0), "{result}");
            assert!(
                result.contains(reason) && result.contains("skipped") && !result.contains("proven"),
                "{result}"
            );
        }
    }

    #[test]
    fn integer_literal_and_fractional_type_errors() {
        let (code, result) = check(
            "const days: integer = 2
const negative: integer = -2
const count: number = days
",
        );
        assert_eq!(code, Some(0), "{result}");
        for value in ["1.5", "2.0", "170141183460469231731687303715884105728"] {
            let (failed, failure) = check(&format!(
                "const days: integer = {value}
"
            ));
            assert_eq!(failed, Some(1), "{failure}");
            assert!(failure.contains("an integer"), "{failure}");
        }
    }

    #[test]
    fn finite_integer_domains_preserve_their_choices() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r#"# typed: strong
function need(days: integer): boolean
  requires days == 1 || days == 2
{
  return 0
}
function caller(n: 1 | 2): boolean {
  need "$n"
}
"#;
        let (code, result) = check(source);
        assert_eq!(code, Some(0), "{result}");
        assert!(
            result.contains("proven") && !result.contains("skipped"),
            "{result}"
        );
        let (failed, failure) = check(&source.replace("n: 1 | 2", "n: 1 | 3"));
        assert_eq!(failed, Some(1), "{failure}");
        assert!(failure.contains("counterexample"), "{failure}");
    }

    #[test]
    fn exact_literal_division_stays_inside_integer_domain() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r"# typed: strong
function check(): boolean
  ensures 4 / 2 == 2 && -6 / 2 == -3
{
  const days: integer = 4 / 2
  return 0
}
";
        let (code, result) = check(source);
        assert_eq!(code, Some(0), "{result}");
        assert!(
            result.contains("proven") && !result.contains("skipped"),
            "{result}"
        );
        for value in ["7 / 2", "4 / 0"] {
            let (failed, failure) = check(&format!("const days: integer = {value}\n"));
            assert_eq!(failed, Some(1), "{failure}");
            assert!(failure.contains("an integer"), "{failure}");
        }
    }

    #[test]
    fn division_does_not_coerce_strings_into_numeric_literals() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r#"# typed: strong
function check(): boolean
  ensures "4" / "2" == 2
{
  return 0
}
"#;
        let (code, result) = check(source);
        assert_eq!(code, Some(0), "{result}");
        assert!(
            result.contains("unsupported operand type") && !result.contains("proven"),
            "{result}"
        );
    }

    #[test]
    fn symbolic_negative_one_remainder_is_not_proven() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        for kind in ["integer", "number"] {
            let source = format!(
                "# typed: strong\nfunction check(n: {kind}): boolean\n  ensures n % -1 == 0\n{{\n  return 0\n}}\n"
            );
            let (code, result) = check(&source);
            assert_eq!(code, Some(0), "{result}");
            assert!(
                result.contains("integer remainder overflow") && !result.contains("proven"),
                "{result}"
            );
        }
    }

    #[test]
    fn integer_call_checks_the_parameter_domain() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = r#"# typed: strong
function need(days: integer): boolean
  requires days == 1 || days >= 2
{
  return 0
}
function caller(days: integer): boolean
  requires days >= 1
{
  need "$days"
}
"#;
        let (code, result) = check(source);
        assert_eq!(code, Some(0), "{result}");
        assert!(
            result.contains("proven") && !result.contains("skipped"),
            "{result}"
        );
        let (skipped, note) =
            check(&source.replace("caller(days: integer)", "caller(days: number)"));
        assert_eq!(skipped, Some(0), "{note}");
        assert!(
            note.contains("integer domain") && !note.contains("note: proven"),
            "{note}"
        );
    }
}
