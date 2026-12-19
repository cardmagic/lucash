use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

#[test]
fn a_needs_range_that_is_not_valid_is_an_error_at_its_quote() {
    assert_eq!(
        messages("echo start\nneeds jq \"about 1.7\"\n"),
        ["deploy.lsh:2:10: error: needs jq \"about 1.7\": \"about 1.7\" is not a version range"]
    );
}

#[test]
fn valid_needs_lines_have_no_errors_at_each_level() {
    for level in ["basic", "strict", "strong"] {
        let source = format!("# typed: {level}\nneeds jq \">=1.7, <2\"\nneeds git\necho start\n");

        assert_eq!(messages(&source), Vec::<String>::new(), "{level}");
    }
}

#[test]
fn lsc_checks_no_needs_line_at_level_off() {
    assert_eq!(
        messages("# typed: off\nneeds jq \"about 1.7\"\n"),
        Vec::<String>::new()
    );
}
