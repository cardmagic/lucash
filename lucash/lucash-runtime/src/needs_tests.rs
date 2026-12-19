use brush_core::builtins::{Invocation, ParseArgs};

use crate::needs::{Needs, NeedsLine};

#[test]
fn the_words_after_the_file_are_groups_of_line_command_and_range() {
    let invocation = Invocation::new(
        "__lucash_needs",
        ["deploy.lsh", "2", "jq", ">=1.7", "4", "git", ""],
    );

    let needs = Needs::parse(invocation).unwrap();

    assert_eq!(
        needs.lines(),
        [
            NeedsLine {
                line: String::from("2"),
                name: String::from("jq"),
                range: String::from(">=1.7"),
            },
            NeedsLine {
                line: String::from("4"),
                name: String::from("git"),
                range: String::new(),
            },
        ]
    );
}

#[test]
fn a_group_without_three_words_is_a_usage_error() {
    let invocation = Invocation::new("__lucash_needs", ["deploy.lsh", "2", "jq"]);

    assert!(Needs::parse(invocation).is_err());
}

#[test]
fn a_call_without_words_has_no_lines() {
    let invocation = Invocation::new("__lucash_needs", std::iter::empty::<&str>());

    assert_eq!(Needs::parse(invocation).unwrap().lines(), []);
}
