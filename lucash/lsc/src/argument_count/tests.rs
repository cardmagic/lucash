use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("main.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

const SCALE: &str = "function scale(service: string, replicas: number): boolean {\n  printf 'scale %s %s\\n' \"$service\" \"$replicas\"\n}\n";

const CHECK: &str = "function check(host: string, port: number = 80, verbose?: boolean): boolean {\n  echo \"$host $port $verbose\"\n}\n";

const TAG: &str =
    "function tag(name: string, ...labels: string[]): boolean {\n  echo \"$name\"\n}\n";

const CLEANUP: &str = "function cleanup(): boolean {\n  echo clean\n}\n";

fn error(line: usize, column: usize, text: &str) -> String {
    format!("main.lsh:{line}:{column}: error: {text}")
}

#[test]
fn a_call_with_too_few_arguments_is_an_error_at_its_name() {
    assert_eq!(
        messages(&format!("# typed: strong\n{SCALE}scale web\n")),
        [error(
            5,
            1,
            "`scale` takes 2 arguments, but the call gives 1"
        )]
    );
}

#[test]
fn a_call_with_too_many_arguments_is_an_error_at_its_name() {
    assert_eq!(
        messages(&format!("# typed: strong\n{SCALE}scale web 3 extra\n")),
        [error(
            5,
            1,
            "`scale` takes 2 arguments, but the call gives 3"
        )]
    );
}

#[test]
fn a_call_with_the_right_number_of_arguments_has_no_error() {
    assert_eq!(
        messages(&format!("{SCALE}scale web 3\nscale \"\" '3'\n")),
        Vec::<String>::new()
    );
}

#[test]
fn the_count_is_checked_at_each_level_except_off() {
    for level in ["basic", "strict", "strong"] {
        assert_eq!(
            messages(&format!("# typed: {level}\n{SCALE}scale web\n")),
            [error(
                5,
                1,
                "`scale` takes 2 arguments, but the call gives 1"
            )],
            "{level}"
        );
    }
    assert_eq!(
        messages(&format!("# typed: off\n{SCALE}scale web\n")),
        Vec::<String>::new()
    );
}

#[test]
fn optional_and_default_parameters_need_no_arguments() {
    assert_eq!(
        messages(&format!(
            "{CHECK}check web1\ncheck web1 8080\ncheck web1 \"\" true\ncheck\ncheck web1 8080 true extra\n"
        )),
        [
            error(
                7,
                1,
                "`check` takes at least 1 argument, but the call gives 0"
            ),
            error(
                8,
                1,
                "`check` takes at most 3 arguments, but the call gives 4"
            ),
        ]
    );
}

#[test]
fn an_optional_parameter_before_a_required_one_needs_its_argument() {
    let source = "function open(port: number = 80, host: string): boolean {\n  echo \"$host:$port\"\n}\nopen web1\nopen \"\" web1\n";

    assert_eq!(
        messages(source),
        [error(
            4,
            1,
            "`open` takes 2 arguments, but the call gives 1"
        )]
    );
}

#[test]
fn a_rest_parameter_takes_any_number_of_arguments() {
    assert_eq!(
        messages(&format!("{TAG}tag web\ntag web a b c\ntag\n")),
        [error(
            6,
            1,
            "`tag` takes at least 1 argument, but the call gives 0"
        )]
    );
}

#[test]
fn a_function_without_parameters_takes_no_arguments() {
    assert_eq!(
        messages(&format!("{CLEANUP}cleanup\ncleanup now\n")),
        [error(
            5,
            1,
            "`cleanup` takes no arguments, but the call gives 1"
        )]
    );
}

#[test]
fn a_wrong_count_hides_the_type_errors_of_the_call() {
    let source = "function deploy(replicas: number, host: string): boolean {\n  echo \"$host\"\n}\ndeploy web1\n";

    assert_eq!(
        messages(source),
        [error(
            4,
            1,
            "`deploy` takes 2 arguments, but the call gives 1"
        )]
    );
}

#[test]
fn a_quoted_expansion_gives_one_word() {
    let source = format!(
        "{SCALE}scale \"$1\"\nscale \"${{1}}\" \"$(echo 3)\" \"x$2y\"\nscale \"${{list[*]}}\"\nscale \"${{#list[@]}}\" \"$*\" \"${{!list[*]}}\"\nscale ~ 3 $'a b'\nscale \"${{x~~}}\" \"${{ echo 3; }}\" x\n"
    );

    assert_eq!(
        messages(&source),
        [
            error(4, 1, "`scale` takes 2 arguments, but the call gives 1"),
            error(5, 1, "`scale` takes 2 arguments, but the call gives 3"),
            error(6, 1, "`scale` takes 2 arguments, but the call gives 1"),
            error(7, 1, "`scale` takes 2 arguments, but the call gives 3"),
            error(8, 1, "`scale` takes 2 arguments, but the call gives 3"),
            error(9, 1, "`scale` takes 2 arguments, but the call gives 3"),
        ]
    );
}

#[test]
fn an_argument_that_can_give_zero_or_many_words_skips_the_count() {
    let calls = [
        "scale \"$@\"",
        "scale \"${list[@]}\"",
        "scale web \"${@:2}\" x",
        "scale \"${!prefix@}\"",
        "scale \"${!list[@]}\"",
        "scale \"${unset:-\"$@\"}\"",
        "scale \"${!name}\"",
        "scale $name",
        "scale web $(echo 3) x",
        "scale web `echo 3` x",
        "scale web ${ echo 3; } x",
        "scale web $((1 + 2)) x",
        "scale web*",
        "scale web? 3 x",
        "scale web[12]",
        "scale {web,db}",
        "scale web{1..3}",
    ];
    for call in calls {
        assert_eq!(
            messages(&format!("{SCALE}{call}\n")),
            Vec::<String>::new(),
            "{call}"
        );
    }
}

#[test]
fn braces_without_a_comma_or_a_range_are_one_word() {
    assert_eq!(
        messages(&format!("{SCALE}scale {{web}} 3 x\nscale web{{}} 3 x\n")),
        [
            error(4, 1, "`scale` takes 2 arguments, but the call gives 3"),
            error(5, 1, "`scale` takes 2 arguments, but the call gives 3"),
        ]
    );
}

#[test]
fn a_quoted_glob_or_brace_is_one_word() {
    assert_eq!(
        messages(&format!(
            "{SCALE}scale 'web*' \"{{a,b}}\" '{{\"a\": 1, \"b\": 2}}'\n"
        )),
        [error(
            4,
            1,
            "`scale` takes 2 arguments, but the call gives 3"
        )]
    );
}

#[test]
fn a_process_substitution_and_an_assignment_word_each_give_one_word() {
    assert_eq!(
        messages(&format!(
            "{SCALE}scale <(echo web) 3 extra\nscale web replicas=3 extra\nscale web 3 > out.txt\n"
        )),
        [
            error(4, 1, "`scale` takes 2 arguments, but the call gives 3"),
            error(5, 1, "`scale` takes 2 arguments, but the call gives 3"),
        ]
    );
}

#[test]
fn an_expect_error_comment_allows_a_wrong_count() {
    assert_eq!(
        messages(&format!(
            "{SCALE}# lsc-expect-error: the test gives one argument\nscale web\n"
        )),
        Vec::<String>::new()
    );
}

#[test]
fn a_call_that_the_translator_makes_is_not_counted() {
    let source =
        "function __lucash_condition(): boolean {\n  return 1\n}\nif (true) {\n  echo yes\n}\n";

    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn a_call_of_a_function_with_the_prefix_of_the_helpers_is_counted() {
    let source =
        "function __lucash_tool(name: string): boolean {\n  echo \"$name\"\n}\n__lucash_tool a b\n";

    assert_eq!(
        messages(source),
        [error(
            4,
            1,
            "`__lucash_tool` takes 1 argument, but the call gives 2"
        )]
    );
}

#[test]
fn a_type_check_counts_each_assignment_word_and_process_substitution_as_an_argument() {
    assert_eq!(
        messages(&format!(
            "{SCALE}scale k=v nope\nscale nope k=v\nscale <(echo web) nope\n"
        )),
        [
            error(
                4,
                11,
                "argument 2 of `scale` must be a number, but \"nope\" is not a number"
            ),
            error(
                5,
                12,
                "argument 2 of `scale` must be a number, but \"k=v\" is not a number"
            ),
            error(
                6,
                19,
                "argument 2 of `scale` must be a number, but \"nope\" is not a number"
            ),
        ]
    );
}
