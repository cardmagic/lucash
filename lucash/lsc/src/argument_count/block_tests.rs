use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("main.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

const IT: &str = "function it(name: string, body: block): boolean {\n  \"$body\"\n}\n";

const WITH_OPTIONS: &str =
    "function it(name: string, ...options: string[], body: block): boolean {\n  \"$body\"\n}\n";

fn error(line: usize, column: usize, text: &str) -> String {
    format!("main.lsh:{line}:{column}: error: {text}")
}

#[test]
fn the_block_of_a_call_counts_as_its_last_argument() {
    assert_eq!(
        messages(&format!(
            "{IT}it first do\n  echo x\ndone\nit do\n  echo x\ndone\nit first second {{ echo x }}\n"
        )),
        [
            error(7, 1, "`it` takes 2 arguments, but the call gives 1"),
            error(10, 1, "`it` takes 2 arguments, but the call gives 3"),
        ]
    );
}

#[test]
fn a_call_without_its_block_gets_only_the_block_error() {
    assert_eq!(
        messages(&format!("{IT}it\n")),
        [error(
            4,
            1,
            "the call of `it` has no block; add `do … done`"
        )]
    );
}

#[test]
fn a_rest_parameter_before_a_block_needs_only_the_other_arguments() {
    assert_eq!(
        messages(&format!(
            "{WITH_OPTIONS}it first {{ echo x }}\nit first -a -b {{ echo x }}\nit {{ echo x }}\n"
        )),
        [error(
            6,
            1,
            "`it` takes at least 2 arguments, but the call gives 1"
        )]
    );
}

#[test]
fn an_error_in_the_head_of_a_call_with_a_block_is_at_its_column_in_the_file() {
    let source = "function retry(times: number, body: block): boolean {\n  \"$body\"\n}\nretry soon do\n  echo x\ndone\n  retry 1 2 { echo x }\nretry 1 { retry 2 3 { echo x } }\nretry 1 { retry 1 { retry 1 2 { echo x } } }\n";

    assert_eq!(
        messages(source),
        [
            "main.lsh:4:7: error: argument 1 of `retry` must be a number, but \"soon\" is not a number",
            "main.lsh:7:3: error: `retry` takes 2 arguments, but the call gives 3",
            "main.lsh:8:11: error: `retry` takes 2 arguments, but the call gives 3",
            "main.lsh:9:21: error: `retry` takes 2 arguments, but the call gives 3",
        ]
    );
}

#[test]
fn assignment_words_count_toward_the_block_of_a_call() {
    assert_eq!(
        messages(&format!("{IT}it a=1 b=2 c=3\n")),
        [error(4, 1, "`it` takes 2 arguments, but the call gives 3")]
    );
}

#[test]
fn a_process_substitution_at_the_block_is_not_a_block() {
    assert_eq!(
        messages(&format!(
            "{IT}it first <(echo x)\nit first second <(echo x)\n"
        )),
        [
            error(4, 1, "the call of `it` has no block; add `do … done`"),
            error(5, 1, "`it` takes 2 arguments, but the call gives 3"),
        ]
    );
}

#[test]
fn a_process_substitution_after_options_is_not_a_block() {
    assert_eq!(
        messages(&format!("{WITH_OPTIONS}it first -a <(echo x)\n")),
        [error(
            4,
            1,
            "the call of `it` has no block; add `do … done`"
        )]
    );
}
