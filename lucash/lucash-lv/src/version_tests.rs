use crate::version::{Range, Version};

fn version(text: &str) -> Version {
    Version::parse(text).unwrap()
}

fn matches(range: &str, candidate: &str) -> bool {
    Range::parse(range).unwrap().matches(version(candidate))
}

#[test]
fn a_tag_is_a_version_with_or_without_a_v() {
    assert_eq!(Version::from_tag("v1.4.0"), Some(version("1.4.0")));
    assert_eq!(Version::from_tag("1.4.0"), Some(version("1.4.0")));
}

#[test]
fn a_tag_that_is_not_three_numbers_is_not_a_version() {
    for tag in [
        "v1.4",
        "release",
        "v1.4.0-rc.1",
        "v1.4.0+build",
        "v1..0",
        "vv1.0.0",
        "",
    ] {
        assert_eq!(Version::from_tag(tag), None, "{tag}");
    }
}

#[test]
fn versions_compare_by_major_then_minor_then_patch() {
    assert!(version("1.10.0") > version("1.9.9"));
    assert!(version("2.0.0") > version("1.99.99"));
    assert!(version("1.0.10") > version("1.0.9"));
    assert_eq!(version("1.4.0").to_string(), "1.4.0");
}

#[test]
fn a_full_version_without_an_operator_matches_only_itself() {
    assert!(matches("1.4.0", "1.4.0"));
    assert!(!matches("1.4.0", "1.4.1"));
    assert!(matches("=1.4.0", "1.4.0"));
    assert!(matches("v1.4.0", "1.4.0"));
}

#[test]
fn a_partial_version_without_an_operator_matches_each_version_that_starts_with_it() {
    assert!(matches("1", "1.9.3"));
    assert!(!matches("1", "2.0.0"));
    assert!(matches("1.2", "1.2.9"));
    assert!(!matches("1.2", "1.3.0"));
}

fn check(range: &str, accepted: &[&str], rejected: &[&str]) {
    for candidate in accepted {
        assert!(matches(range, candidate), "{range} must match {candidate}");
    }
    for candidate in rejected {
        assert!(
            !matches(range, candidate),
            "{range} must not match {candidate}"
        );
    }
}

#[test]
fn a_caret_range_allows_changes_that_do_not_change_the_first_nonzero_part() {
    check("^1", &["1.0.0", "1.9.0"], &["0.9.9", "2.0.0"]);
    check("^1.2", &["1.2.0", "1.9.9"], &["1.1.9", "2.0.0"]);
    check("^1.2.3", &["1.2.3", "1.9.0"], &["1.2.2", "2.0.0"]);
    check("^0.2.3", &["0.2.3", "0.2.9"], &["0.2.2", "0.3.0"]);
    check("^0.0.3", &["0.0.3"], &["0.0.2", "0.0.4"]);
    check("^0", &["0.0.0", "0.9.9"], &["1.0.0"]);
    check("^0.0", &["0.0.9"], &["0.1.0"]);
}

#[test]
fn a_tilde_range_allows_patch_changes_or_minor_changes_for_a_major_alone() {
    assert!(matches("~2.1", "2.1.7"));
    assert!(!matches("~2.1", "2.2.0"));
    assert!(matches("~2.1.3", "2.1.3"));
    assert!(!matches("~2.1.3", "2.1.2"));
    assert!(matches("~2", "2.9.0"));
    assert!(!matches("~2", "3.0.0"));
}

#[test]
fn comparison_operators_compare_with_the_version() {
    assert!(matches(">=1.7", "1.7.0"));
    assert!(!matches(">=1.7", "1.6.9"));
    assert!(matches("<2", "1.99.0"));
    assert!(!matches("<2", "2.0.0"));
    assert!(matches(">1.2", "1.3.0"));
    assert!(!matches(">1.2", "1.2.9"));
    assert!(matches("<=1.2", "1.2.9"));
    assert!(!matches("<=1.2", "1.3.0"));
}

#[test]
fn comparisons_joined_by_spaces_or_commas_must_all_match() {
    assert!(matches(">=1.2 <1.5", "1.4.9"));
    assert!(!matches(">=1.2 <1.5", "1.5.0"));
    assert!(matches(">=1.2, <1.5", "1.2.0"));
    assert!(!matches(">=1.2,<1.5", "1.1.0"));
}

#[test]
fn a_star_or_an_empty_range_matches_each_version() {
    assert!(matches("*", "0.0.1"));
    assert!(matches("", "9.9.9"));
}

#[test]
fn a_range_that_is_not_valid_is_an_error() {
    for text in ["^x", ">=", "1.2.3.4", "^1.-2", "~", "1 || 2", ">= 1.2"] {
        assert_eq!(
            Range::parse(text).err(),
            Some(format!("\"{text}\" is not a version range")),
            "{text}"
        );
    }
}

#[test]
fn the_best_version_is_the_highest_that_matches() {
    let range = Range::parse("^1.2").unwrap();
    let versions = ["1.1.0", "1.2.0", "1.9.1", "2.0.0", "1.10.0"].map(version);

    assert_eq!(range.best(versions), Some(version("1.10.0")));
    assert_eq!(Range::parse("^3").unwrap().best(versions), None);
}
