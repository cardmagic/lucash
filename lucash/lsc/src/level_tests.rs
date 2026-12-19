use std::path::Path;

use crate::{Level, Script, check_script};

const WRONG_CALL: &str =
    "function wait_for(seconds: number) {\n  sleep \"$seconds\"\n}\nwait_for soon\n";

const UNTYPED: &str = "check() {\n  echo checked\n}\n";

fn messages(source: &str, floor: Level) -> Vec<String> {
    check_script(&Script {
        name: "deploy.lsh",
        path: Path::new("deploy.lsh"),
        source,
        floor,
        packages: crate::Mode::ReadOnly,
    })
    .iter()
    .map(ToString::to_string)
    .collect()
}

#[test]
fn an_off_file_gets_no_errors() {
    assert_eq!(
        messages(&format!("# typed: off\n{WRONG_CALL}"), Level::Off),
        Vec::<String>::new()
    );
}

#[test]
fn a_floor_sets_the_level_of_a_file_without_a_directive() {
    assert_eq!(
        messages(UNTYPED, Level::Strict),
        ["deploy.lsh:1:1: error: function `check` has no typed signature"]
    );
}

#[test]
fn a_directive_above_the_floor_sets_the_level() {
    assert_eq!(
        messages(
            &format!("# typed: strong\n{UNTYPED}eval x\n"),
            Level::Strict
        ),
        [
            "deploy.lsh:2:1: error: function `check` has no typed signature",
            "deploy.lsh:5:1: error: `eval` is not allowed in a strong file",
        ]
    );
}

#[test]
fn a_directive_below_the_floor_does_not_lower_the_level() {
    assert_eq!(
        messages(&format!("# typed: off\n{UNTYPED}"), Level::Strict),
        ["deploy.lsh:2:1: error: function `check` has no typed signature"]
    );
}

#[test]
fn a_level_name_gives_its_level() {
    assert_eq!(
        ["off", "basic", "strict", "strong", "loud"].map(Level::from_name),
        [
            Some(Level::Off),
            Some(Level::Basic),
            Some(Level::Strict),
            Some(Level::Strong),
            None
        ]
    );
}
