use crate::check;

fn strong(body: &str) -> Vec<String> {
    check("deploy.lsh", &format!("# typed: strong\n{body}"))
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn none() -> Vec<String> {
    Vec::new()
}

fn error(line: usize, column: usize, message: &str) -> String {
    format!("deploy.lsh:{line}:{column}: error: {message}")
}

fn pattern_error(line: usize, column: usize, expansion: &str) -> String {
    error(
        line,
        column,
        &format!("`{expansion}` is a pattern here; put it in double quotes"),
    )
}

#[test]
fn a_strong_builtin_eval_is_an_error_at_eval() {
    assert_eq!(
        strong("builtin eval \"echo hi\"\n"),
        [error(2, 9, "`eval` is not allowed in a strong file")]
    );
}

#[test]
fn a_strong_command_with_options_and_source_is_an_error_at_source() {
    assert_eq!(
        strong("command -p source ./lib.lsh\n"),
        [error(
            2,
            12,
            "`source` is not allowed in a strong file; use import"
        )]
    );
}

#[test]
fn a_strong_command_v_only_prints_a_path_so_it_is_allowed() {
    assert_eq!(strong("command -v eval\n"), none());
}

#[test]
fn a_strong_command_with_a_name_from_a_variable_is_an_error() {
    assert_eq!(
        strong("read -r tool\ncommand \"$tool\" run\n"),
        [error(
            3,
            9,
            "the command name `\"$tool\"` comes from an expansion; use a fixed name"
        )]
    );
}

#[test]
fn a_strong_unquoted_pattern_in_a_test_is_an_error() {
    assert_eq!(
        strong("read -r a b c\n[[ \"$a\" == $b ]]\n[[ \"$a\" != $c ]]\n"),
        [pattern_error(3, 12, "$b"), pattern_error(4, 12, "$c")]
    );
}

#[test]
fn a_strong_test_allows_unquoted_operands_a_regex_and_a_number_pattern() {
    assert_eq!(
        strong(
            "read -r a b\nvar port: number = 80\n[[ -n $a ]]\n[[ $a == \"$b\" ]]\n[[ \"$a\" =~ ^web[0-9]+$ ]]\n[[ \"$a\" == $port ]]\n"
        ),
        none()
    );
}

#[test]
fn a_strong_indirect_name_in_a_test_is_an_error() {
    assert_eq!(
        strong("read -r name\n[[ -n \"${!name}\" ]]\n"),
        [error(3, 7, "`${!name}` is an indirect name; use a record")]
    );
}

#[test]
fn a_strong_unquoted_case_pattern_and_an_indirect_case_word_are_errors() {
    assert_eq!(
        strong(
            "read -r b c name\ncase \"${!name}\" in\n  $b) echo b ;;\n  \"$c\") echo c ;;\nesac\n"
        ),
        [
            error(3, 6, "`${!name}` is an indirect name; use a record"),
            pattern_error(4, 3, "$b"),
        ]
    );
}

#[test]
fn a_strong_unquoted_redirect_target_is_an_error() {
    assert_eq!(
        strong("read -r log\necho hi > $log\n{ echo a; } 2> $log\necho hi > \"$log\"\n"),
        [
            error(
                3,
                11,
                "`$log` can split into words; put it in double quotes"
            ),
            error(
                4,
                16,
                "`$log` can split into words; put it in double quotes"
            ),
        ]
    );
}

#[test]
fn a_strong_here_string_does_not_split() {
    assert_eq!(strong("read -r text\ncat <<< $text\n"), none());
}

#[test]
fn a_strong_eval_in_a_process_substitution_is_an_error() {
    assert_eq!(
        strong("diff <(eval \"ls\") other\n"),
        [error(2, 8, "`eval` is not allowed in a strong file")]
    );
}

#[test]
fn a_strong_eval_in_a_command_substitution_is_an_error_at_the_outer_word() {
    assert_eq!(
        strong("echo \"$(eval \"ls\")\"\necho \"`eval ls`\"\n"),
        [
            error(2, 6, "`eval` is not allowed in a strong file"),
            error(3, 6, "`eval` is not allowed in a strong file"),
        ]
    );
}

#[test]
fn a_strong_error_in_a_nested_command_substitution_is_at_the_outer_word() {
    assert_eq!(
        strong("read -r name\nvar port: number = 80\necho \"$(echo \"$(echo $name $port)\")\"\n"),
        [error(
            4,
            6,
            "`$name` can split into words; put it in double quotes"
        )]
    );
}
