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
    check_in(directory.path(), script, flags)
}

fn check_in(directory: &std::path::Path, script: &str, flags: &[&str]) -> (Option<i32>, String) {
    fs::write(directory.join("tool.sh"), script).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_lsc"))
        .current_dir(directory)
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

fn check_import(binding: &str) -> (Option<i32>, String) {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("helpers.lsh"),
        "export function test(value: string, operator: string, limit: string): boolean { return 0; }
export function accept(status: string): boolean { return 0; }
",
    )
    .unwrap();
    let source = format!(
        r#"import {binding} from "./helpers.lsh"
valid_count() {{
    case "$1" in
        0|*[!0-9]*) return 1 ;;
        *) test "$1" -gt 0 ;;
    esac
}}
"#,
    );
    check_in(directory.path(), &source, &["--verify"])
}

#[test]
fn skips_validators_when_an_import_shadows_a_builtin() {
    for binding in ["{ test }", "{ accept as return }"] {
        let (status, output) = check_import(binding);
        assert_eq!(status, Some(0), "{binding}: {output}");
        assert!(
            output.contains("verification skipped"),
            "{binding}: {output}"
        );
        assert!(output.contains("shadow"), "{binding}: {output}");
        assert!(!output.contains("proven"), "{binding}: {output}");
    }
}

#[test]
fn still_verifies_when_the_imported_name_is_qualified_or_renamed() {
    if Command::new("z3").arg("-version").output().is_err() {
        return;
    }
    for binding in ["* as helpers", "{ test as custom_test }"] {
        let (status, output) = check_import(binding);
        assert_eq!(status, Some(0), "{binding}: {output}");
        assert!(output.contains("proven"), "{binding}: {output}");
    }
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
fn the_same_rejection_can_be_consistent_or_inconsistent_depending_on_the_comparison() {
    if Command::new("z3").arg("-version").output().is_err() {
        return;
    }
    for (test, expected) in [("-ne 0", 0), ("-lt 1", 1), ("-le 0", 1), ("-lt 0", 0)] {
        let script = COUNTS.replace(r#"-eq "$1""#, test);
        let (status, output) = check(&script, &["--verify"]);
        assert_eq!(status, Some(expected), "{test}: {output}");
        assert_eq!(output.contains("proven"), expected == 0, "{output}");
    }
}

#[test]
fn only_a_single_unconditional_comparison_can_determine_the_return_status() {
    for source in [
        COUNTS.replace("*) [", "*) echo ok; ["),
        COUNTS.replace("*) [", "*) A=1 ["),
        COUNTS.replace("*) [", "*) custom ["),
        COUNTS.replace("*) [", "00|*) ["),
        COUNTS.replace("*) [", "00) ["),
        COUNTS.replace("0) return 1", "0) return"),
        COUNTS.replace(r#""$1" -eq"#, r#""$2" -eq"#),
        COUNTS
            .replace("valid_count() {", "valid_count() (")
            .replace("esac\n}", "esac\n)"),
        COUNTS.replace("esac\n}", "esac\n} >file"),
    ] {
        let (status, output) = check(&source, &["--verify"]);
        assert_eq!(status, Some(0), "{source}\n{output}");
        assert!(
            output.contains("verification skipped"),
            "{source}\n{output}"
        );
    }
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
        format!("function [ {{ return 0; }}\n{COUNTS}"),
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
