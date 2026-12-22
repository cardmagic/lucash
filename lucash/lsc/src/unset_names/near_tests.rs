use super::near_names::{edit_distance, near_name};
use crate::shell_variables::{LOGIN_VARIABLES, SHELL_VARIABLES};

#[test]
fn an_edit_adds_removes_changes_or_swaps_a_character() {
    assert_eq!(edit_distance("host", "host"), 0);
    assert_eq!(edit_distance("hots", "host"), 1);
    assert_eq!(edit_distance("hst", "host"), 1);
    assert_eq!(edit_distance("hoost", "host"), 1);
    assert_eq!(edit_distance("hast", "host"), 1);
    assert_eq!(edit_distance("limitt", "limit"), 1);
    assert_eq!(edit_distance("", "abc"), 3);
    assert_eq!(edit_distance("ab", "ba"), 1);
}

#[test]
fn a_swap_can_have_edits_between_its_characters() {
    assert_eq!(edit_distance("caxyz", "abcxyz"), 2);
    assert_eq!(edit_distance("ca", "abc"), 2);
}

#[test]
fn a_short_name_is_near_at_one_edit_and_a_long_name_at_two() {
    assert_eq!(near_name("hots", ["host", "port"]), Some("host"));
    assert_eq!(near_name("hst", ["hosts"]), None);
    assert_eq!(near_name("regino", ["region"]), Some("region"));
    assert_eq!(near_name("rgeoin", ["region"]), Some("region"));
    assert_eq!(near_name("rgon", ["region", "zone"]), None);
}

#[test]
fn the_same_name_in_another_case_is_the_nearest() {
    assert_eq!(near_name("Host", ["hosts", "host"]), Some("host"));
    assert_eq!(near_name("host", ["HOST"]), Some("HOST"));
}

#[test]
fn an_environment_name_is_not_near_its_lowercase_copy() {
    assert_eq!(near_name("REGION", ["region"]), None);
    assert_eq!(near_name("REGINO", ["REGION", "region"]), Some("REGION"));
}

#[test]
fn a_tie_gives_the_first_name_in_sorted_order() {
    assert_eq!(near_name("cat", ["cut", "bat"]), Some("bat"));
}

#[test]
fn the_shell_variables_are_sorted_for_the_binary_search() {
    assert!(SHELL_VARIABLES.is_sorted());
    assert!(LOGIN_VARIABLES.is_sorted());
}
