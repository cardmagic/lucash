use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn strong(body: &str) -> Vec<String> {
    messages(&format!("# typed: strong\n{body}"))
}

#[test]
fn a_strong_file_also_gets_the_strict_rules() {
    assert_eq!(
        strong("check() {\n  echo checked\n}\n"),
        ["deploy.lsh:2:1: error: function `check` has no typed signature"]
    );
}

#[test]
fn a_strong_eval_is_an_error_at_the_command_name() {
    assert_eq!(
        strong("eval \"echo hello\"\n"),
        ["deploy.lsh:2:1: error: `eval` is not allowed in a strong file"]
    );
}

#[test]
fn a_strong_source_is_an_error_that_names_import() {
    assert_eq!(
        strong("source ./lib.lsh\n"),
        ["deploy.lsh:2:1: error: `source` is not allowed in a strong file; use import"]
    );
}

#[test]
fn a_strong_dot_is_an_error_that_names_import() {
    assert_eq!(
        strong("  . ./lib.lsh\n"),
        ["deploy.lsh:2:3: error: `.` is not allowed in a strong file; use import"]
    );
}

#[test]
fn a_strict_file_allows_eval_and_source() {
    assert_eq!(
        messages("# typed: strict\neval \"echo hello\"\nsource ./lib.lsh\n"),
        Vec::<String>::new()
    );
}

fn split_error(line: usize, column: usize, expansion: &str) -> String {
    format!(
        "deploy.lsh:{line}:{column}: error: `{expansion}` can split into words; put it in double quotes"
    )
}

#[test]
fn a_strong_unquoted_string_is_an_error_at_its_word() {
    assert_eq!(
        strong("const host: string = \"web1\"\necho $host\n"),
        [split_error(3, 6, "$host")]
    );
}

#[test]
fn a_strong_unquoted_number_variable_is_allowed() {
    assert_eq!(
        strong("var port: number = 80\necho $port ${port}\n"),
        Vec::<String>::new()
    );
}

#[test]
fn a_strong_unquoted_number_parameter_is_allowed() {
    assert_eq!(
        strong("function show(host: string, port: number) {\n  echo \"$host\" $port\n}\n"),
        Vec::<String>::new()
    );
}

#[test]
fn a_strong_name_with_a_number_and_a_string_declaration_is_not_a_number() {
    assert_eq!(
        strong(
            "var port: number = 80\nfunction show(port: string) {\n  echo \"$port\"\n}\necho $port\n"
        ),
        [split_error(6, 6, "$port")]
    );
}

#[test]
fn a_strong_unquoted_count_status_process_length_or_arithmetic_is_allowed() {
    assert_eq!(
        strong("echo $# $? $$ $! ${#PATH} $((1 + 2))\n"),
        Vec::<String>::new()
    );
}

#[test]
fn a_strong_unquoted_positional_all_arguments_or_command_output_is_an_error() {
    assert_eq!(
        strong("echo $1 $@ $(pwd)\n"),
        [
            split_error(2, 6, "$1"),
            split_error(2, 9, "$@"),
            split_error(2, 12, "$(pwd)"),
        ]
    );
}

#[test]
fn a_strong_unquoted_expansion_in_a_for_in_list_is_an_error() {
    assert_eq!(
        strong("for name in $(ls); do\n  echo \"$name\"\ndone\n"),
        [split_error(2, 13, "$(ls)")]
    );
}

#[test]
fn a_strong_unquoted_expansion_after_name_equals_in_an_argument_is_an_error() {
    assert_eq!(strong("echo path=$HOME\n"), [split_error(2, 6, "$HOME")]);
}

#[test]
fn a_strong_unquoted_expansion_in_an_assignment_is_allowed() {
    assert_eq!(
        strong(
            "var home: string = \"\"\nhome=$HOME\nfunction show(path: string) {\n  local copy: string = $path\n  echo \"$copy\"\n}\n"
        ),
        Vec::<String>::new()
    );
}

fn name_error(line: usize, column: usize, name: &str) -> String {
    format!(
        "deploy.lsh:{line}:{column}: error: the command name `{name}` comes from an expansion; use a fixed name"
    )
}

#[test]
fn a_strong_command_name_from_a_variable_is_an_error_also_in_quotes() {
    assert_eq!(
        strong(
            "read -r cmd tool dir\n\"$cmd\" --version\n$tool run\n\"$dir/tool\" run\n$(which tool) run\n"
        ),
        [
            name_error(3, 1, "\"$cmd\""),
            name_error(4, 1, "$tool"),
            name_error(5, 1, "\"$dir/tool\""),
            name_error(6, 1, "$(which tool)"),
        ]
    );
}

#[test]
fn a_strong_command_name_with_a_tilde_is_allowed() {
    assert_eq!(strong("~/bin/tool run\n"), Vec::<String>::new());
}

fn indirect_error(line: usize, column: usize, form: &str) -> String {
    format!("deploy.lsh:{line}:{column}: error: `{form}` is an indirect name; use a record")
}

#[test]
fn a_strong_indirect_expansion_is_an_error_also_in_quotes_and_assignments() {
    assert_eq!(
        strong(
            "read -r target\necho \"${!target}\"\nvar copy: string = \"\"\ncopy=\"${!target:-none}\"\n"
        ),
        [
            indirect_error(3, 6, "${!target}"),
            indirect_error(5, 1, "${!target:-none}"),
        ]
    );
}

#[test]
fn a_strong_list_of_array_keys_is_allowed() {
    assert_eq!(
        strong("declare -a hosts=(web1 web2)\necho \"${!hosts[@]}\"\n"),
        Vec::<String>::new()
    );
}

fn nameref_error(line: usize, column: usize, form: &str) -> String {
    format!("deploy.lsh:{line}:{column}: error: `{form}` makes an indirect name; use a record")
}

#[test]
fn a_strong_nameref_declaration_is_an_error_at_its_flags() {
    assert_eq!(
        strong(
            "declare -n ref=target\nfunction show(name: string) {\n  local -rn other=\"$name\"\n}\n"
        ),
        [
            nameref_error(2, 9, "declare -n"),
            nameref_error(4, 9, "local -rn"),
        ]
    );
}

#[test]
fn a_strong_export_with_the_n_flag_is_allowed() {
    assert_eq!(strong("export -n PATH\n"), Vec::<String>::new());
}

#[test]
fn the_typed_readme_example_is_strong_without_errors() {
    let source = crate::tests::STEP_3.replacen(
        "#!/usr/bin/env lucash\n",
        "#!/usr/bin/env lucash\n# typed: strong\n",
        1,
    );

    assert_eq!(messages(&source), Vec::<String>::new());
}

#[test]
fn a_number_parameter_of_a_function_with_an_ensures_clause_cannot_split() {
    assert_eq!(
        strong(
            "function scale(replicas: number): boolean\n  ensures status == 0\n{\n  ./scale-web $replicas\n}\n"
        ),
        Vec::<String>::new()
    );
}

#[test]
fn a_strong_unquoted_json_transform_is_an_error() {
    assert_eq!(
        strong("const hosts = [\"a b\"]\necho ${hosts@J}\necho \"${hosts@J}\"\n"),
        [split_error(3, 6, "${hosts@J}")]
    );
}

#[test]
fn a_strong_block_parameter_can_be_a_command_name_in_each_form() {
    assert_eq!(
        strong("function twice(body: block): boolean {\n  $body\n  ${body}\n  \"${body}\"\n}\n"),
        Vec::<String>::new()
    );
}

#[test]
fn a_strong_block_parameter_in_a_longer_word_is_still_a_dynamic_name() {
    assert_eq!(
        strong("function run(body: block): boolean {\n  \"$body\"-extra\n}\n"),
        [
            "deploy.lsh:3:3: error: the command name `\"$body\"-extra` comes from an expansion; use a fixed name"
        ]
    );
}

#[test]
fn integer_aliases_are_numeric_in_strong_mode() {
    assert_eq!(
        strong(
            "type Count = integer\nvar days: Count = 2\nfunction show(n: Count) {\n  echo $n\n}\necho $days\n"
        ),
        Vec::<String>::new()
    );
}

#[test]
fn known_numeric_expansions_do_not_implicitly_convert_to_integer() {
    let source = r#"function need(days: integer) {
  echo $days
}
function caller(n: number) {
  need "$n"
}
"#;
    assert!(
        strong(source)
            .iter()
            .any(|message| message.contains("an integer"))
    );
    assert_eq!(
        strong(&source.replace("n: number", "n: integer")),
        Vec::<String>::new()
    );
}
