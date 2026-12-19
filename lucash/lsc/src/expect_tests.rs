use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn unused(line: usize, column: usize) -> String {
    format!(
        "deploy.lsh:{line}:{column}: error: `# lsc-expect-error` has no type error on the next line; remove the comment"
    )
}

const WAIT_FOR: &str = "function wait_for(seconds: number) {\n  sleep \"$seconds\"\n}\n";

#[test]
fn an_expect_error_comment_allows_the_error_on_the_next_line() {
    assert_eq!(
        messages(&format!(
            "{WAIT_FOR}# lsc-expect-error: the test passes text\nwait_for soon\n"
        )),
        Vec::<String>::new()
    );
}

#[test]
fn an_expect_error_comment_without_an_error_on_the_next_line_is_an_error() {
    assert_eq!(
        messages("echo start\n  # lsc-expect-error: old\necho hello\n"),
        [unused(2, 3)]
    );
}

#[test]
fn an_expect_error_comment_allows_strong_errors_on_the_next_line() {
    assert_eq!(
        messages(
            "# typed: strong\n# lsc-expect-error: the user names the tool\n\"$tool\" run $1\n"
        ),
        Vec::<String>::new()
    );
}

#[test]
fn an_expect_error_comment_allows_only_the_next_line() {
    assert_eq!(
        messages(&format!(
            "{WAIT_FOR}# lsc-expect-error\necho ok\nwait_for soon\n"
        )),
        [
            unused(4, 1),
            String::from(
                "deploy.lsh:6:10: error: argument 1 of `wait_for` must be a number, but \"soon\" is not a number"
            ),
        ]
    );
}

#[test]
fn a_longer_word_after_the_hash_is_not_an_expect_error_comment() {
    assert_eq!(
        messages("# lsc-expect-errors\necho hello\n"),
        Vec::<String>::new()
    );
}
