use super::tests::check;
use std::process::Command;

const PREFIX: &str = "# typed: strong
function need(x: number): boolean
  requires x > 0
{
  return 0
}
const n: number = 0
";

#[test]
fn skips_a_top_level_call_after_an_effect() {
    let (status, output) = check(&format!("{PREFIX}echo before\nneed \"$n\"\n"));
    assert_eq!(status, Some(0), "{output}");
    assert_eq!(
        output,
        "check.lsh:9:1: note: verification skipped for call of `need`: outside a supported pure path\n"
    );
}

#[test]
fn retains_top_level_counterexamples_across_branches() {
    if Command::new("z3").arg("-version").output().is_err() {
        return;
    }
    let effect = "if (n > 0) {\n  echo before\n";
    for (continuation, skipped, failed) in [
        ("}\nneed \"$n\"\n", "11:1", "11:1"),
        (
            "  need \"$n\"\n} else {\n  need \"$n\"\n}\n",
            "10:3",
            "12:3",
        ),
    ] {
        let (status, output) = check(&format!("{PREFIX}{effect}{continuation}"));
        assert_eq!(status, Some(1), "{output}");
        assert_eq!(output.lines().count(), 2, "{output}");
        assert!(
            output.contains(&format!("check.lsh:{skipped}: note: verification skipped")),
            "{output}"
        );
        let failure = format!(
            "check.lsh:{failed}: error: cannot prove `requires x > 0` at call of `need` (line 3) (exact reals); counterexample: n=0"
        );
        assert!(output.lines().any(|line| line == failure), "{output}");
    }
}

#[test]
fn displays_real_solver_values_and_escaped_quotes() {
    if Command::new("z3").arg("-version").output().is_err() {
        return;
    }
    let (status, output) = check(
        r#"# typed: strong
function model(h: number, n: number, text: string): boolean
  requires h * 3 == 1 && n == -2.5 && text == 'a"b'
  ensures result
{
  return 1
}
"#,
    );
    assert_eq!(status, Some(1), "{output}");
    assert_eq!(
        output,
        "check.lsh:4:11: error: cannot prove `ensures result` of `model` (exact reals); counterexample: h=(/ 1.0 3.0), n=-(/ 5.0 2.0), result=false, status=1, text=\"a\"\"b\"\n"
    );
}
