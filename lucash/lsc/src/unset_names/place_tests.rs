use crate::check;

fn strong(body: &str) -> Vec<String> {
    check("deploy.lsh", &format!("# typed: strong\n{body}"))
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn advice(line: usize, column: usize, read: &str, name: &str) -> String {
    format!(
        "deploy.lsh:{line}:{column}: error: `{read}` is not set in this file; read an input from the environment with `${{{name}:?}}` or `${{{name}:-default}}`"
    )
}

#[test]
fn each_read_of_a_name_in_arithmetic_is_an_error_at_its_column() {
    assert_eq!(
        strong("(( missing + missing ))\n"),
        [
            advice(2, 4, "missing", "missing"),
            advice(2, 14, "missing", "missing")
        ]
    );
}

#[test]
fn a_read_after_an_assignment_in_arithmetic_is_at_its_own_column() {
    assert_eq!(
        strong("read -r start\n(( $start + start + limit ))\n"),
        [advice(3, 21, "limit", "limit")]
    );
}

#[test]
fn a_name_in_double_quotes_in_arithmetic_is_read() {
    assert_eq!(
        strong("read -r first\n(( \"$first\" + second ))\n(( total = \"1\" ))\necho \"$total\"\n"),
        [advice(3, 15, "second", "second")]
    );
}

#[test]
fn each_read_in_a_nested_word_is_at_its_column() {
    assert_eq!(
        strong("read -r name\necho \"${name:-$other$other}\"\n"),
        [
            advice(3, 15, "$other", "other"),
            advice(3, 21, "$other", "other")
        ]
    );
}

#[test]
fn a_name_in_a_lucash_expression_is_at_its_column_from_the_parser() {
    assert_eq!(
        strong("const message: string = \"hots: \" + hots + hots\n"),
        [advice(2, 36, "hots", "hots"), advice(2, 43, "hots", "hots")]
    );
}

#[test]
fn a_name_in_a_template_of_a_condition_is_at_its_column() {
    assert_eq!(
        strong("if (\"x$tag\" == \"xv1\") {\n  echo yes\n}\n"),
        [advice(2, 7, "$tag", "tag")]
    );
}
