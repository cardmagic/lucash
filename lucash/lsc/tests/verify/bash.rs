use std::{fs, process::Command};

const COUNTS: &str = r#"{
valid_count() {
    if [ -z "$1" ]; then return 2; fi
    case "$1" in
        0) return 1 ;;
        -*) return 1 ;;
        *[!0-9]*) return 2 ;;
        *) [ "$1" -eq "$1" ] 2>/dev/null ;;
    esac
}
}
"#;

fn check(script: &str, flags: &[&str]) -> (Option<i32>, String) {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("tool.sh"), script).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_lsc"))
        .current_dir(directory.path())
        .env_remove("LUCASH_LEVEL")
        .args(flags)
        .arg("tool.sh")
        .output()
        .unwrap();
    (
        output.status.code(),
        String::from_utf8(output.stdout).unwrap(),
    )
}

#[test]
fn verifies_an_unannotated_validator_inside_a_brace_group() {
    if Command::new("z3").arg("-version").output().is_err() {
        return;
    }
    let (status, output) = check(COUNTS, &["--verify"]);
    assert_eq!(status, Some(1), "{output}");
    for expected in [
        "tool.sh:8:",
        "valid_count",
        "counterexample",
        r#"rejected="0""#,
        r#"accepted="00""#,
    ] {
        assert!(output.contains(expected), "{output}");
    }
    assert_eq!(output.lines().count(), 1, "{output}");
    assert_eq!(check(COUNTS, &[]), (Some(0), String::new()));
}

#[test]
fn verifies_the_positive_comparison_after_the_literal_exception_is_removed() {
    if Command::new("z3").arg("-version").output().is_err() {
        return;
    }
    let fixed = COUNTS
        .replace("0) return 1 ;;", "")
        .replace("-eq \"$1\"", "-gt 0");
    let (status, output) = check(&fixed, &["--verify"]);
    assert_eq!(status, Some(0), "{output}");
    assert!(
        output.contains("proven") && output.contains("leading zero"),
        "{output}"
    );
}

#[test]
fn solves_for_other_exclusions_and_checks_the_actual_fallback() {
    if Command::new("z3").arg("-version").output().is_err() {
        return;
    }
    let script = r#"quota() {
    case "$2" in
        ''|*[!0123456789]*) return 4 ;;
        2|37) return 1 ;;
        *) test "${2}" -ge 10 ;;
    esac
}
"#;
    let (status, output) = check(script, &["--verify"]);
    assert_eq!(status, Some(1), "{output}");
    assert!(
        output.contains(r#"accepted="037", rejected="37""#),
        "{output}"
    );
    let (bounded_status, bounded_output) =
        check(&script.replace("-ge 10", "-gt 37"), &["--verify"]);
    assert_eq!(bounded_status, Some(0), "{bounded_output}");
    assert!(bounded_output.contains("proven"), "{bounded_output}");
}

#[test]
fn skips_ambiguous_control_flow_and_unmodeled_shell_operations() {
    for source in [
        COUNTS.replace("-eq \"$1\"", "-eq \"$2\""),
        COUNTS.replace("-eq \"$1\"", "= \"$1\""),
        COUNTS.replace("0) return 1", "0) return 0"),
        COUNTS.replace("0) return 1 ;;", "0) return 1 ;&"),
        COUNTS.replace("0) return 1", "0*) return 1"),
        COUNTS.replace("*[!0-9]*", "xyz"),
        COUNTS.replace("2>/dev/null", ">file"),
        COUNTS.replace("case ", "shift; case "),
        COUNTS.replace("esac", "esac; return 0"),
        COUNTS.replace("*) [", "*) ! ["),
        COUNTS.replace("-z", "-n"),
        COUNTS.replace("$1", "$RANDOM"),
        format!("test() {{ return 1; }}\n{COUNTS}"),
        format!("cat <<'END'\n{COUNTS}END\n"),
        format!("# typed: off\n{COUNTS}"),
    ] {
        let (status, output) = check(&source, &["--verify"]);
        assert_eq!(status, Some(0), "{source}\n{output}");
        assert!(
            output.contains("verification skipped"),
            "{source}\n{output}"
        );
        assert!(!output.contains("proven"), "{source}\n{output}");
    }
}

#[test]
fn reports_an_unavailable_solver_without_claiming_a_proof() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("tool.sh"), COUNTS).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_lsc"))
        .current_dir(directory.path())
        .env_remove("LUCASH_LEVEL")
        .env("PATH", directory.path())
        .args(["--verify", "tool.sh"])
        .output()
        .unwrap();
    let message = String::from_utf8(output.stdout).unwrap();
    assert!(output.status.success());
    assert!(message.contains("z3 not found or unavailable"), "{message}");
    assert!(!message.contains("proven"));
}
