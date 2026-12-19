use crate::{
    needs::{Need, checks, parse},
    translate,
};

const FILE: &str = "\"${BASH_SOURCE[0]:-$0}\"";

#[test]
fn a_needs_line_names_a_command_and_an_optional_range() {
    assert_eq!(
        parse("needs jq \">=1.7\""),
        Some(Need {
            name: "jq",
            range: Some(">=1.7"),
            range_column: 10,
        })
    );
    assert_eq!(
        parse("needs g++"),
        Some(Need {
            name: "g++",
            range: None,
            range_column: 0,
        })
    );
    assert_eq!(
        parse("needs python3.12  \"^3\"  ").map(|need| (need.range, need.range_column)),
        Some((Some("^3"), 19))
    );
}

#[test]
fn other_lines_with_the_word_needs_stay_bash() {
    for line in [
        "  needs jq",
        "needs",
        "needs jq >=1.7",
        "needs jq '>=1.7'",
        "needs jq \">=1.7\" extra",
        "needs -v jq",
        "needs ./bin/jq",
        "needs jq \"$range\"",
        "needs_jq",
        "echo needs jq",
    ] {
        assert_eq!(parse(line), None, "{line}");
    }
}

#[test]
fn a_needs_line_becomes_a_call_that_keeps_the_last_status() {
    assert_eq!(
        translate("needs jq \">=1.7\"\necho done\n"),
        "__lucash_needs\necho done\n"
    );
}

#[test]
fn the_checks_of_a_file_come_before_its_first_line() {
    let source = "#!/usr/bin/env lucash\nneeds jq \">=1.7\"\necho start\nneeds git\n";

    assert_eq!(
        checks(source),
        format!("__lucash_needs {FILE} 2 jq '>=1.7' 4 git ''; ")
    );
}

#[test]
fn a_file_without_needs_lines_has_no_checks() {
    assert_eq!(checks("echo start\n  needs jq\n"), "");
}
