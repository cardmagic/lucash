use crate::check;

fn at(level: &str, body: &str) -> Vec<String> {
    check("deploy.lsh", &format!("# typed: {level}\n{body}"))
        .iter()
        .map(ToString::to_string)
        .filter(|message| message.contains("is not set in this file"))
        .collect()
}

fn advice(line: usize, column: usize, read: &str, name: &str) -> String {
    format!(
        "deploy.lsh:{line}:{column}: error: `{read}` is not set in this file; read an input from the environment with `${{{name}:?}}` or `${{{name}:-default}}`"
    )
}

#[test]
fn an_assignment_before_a_command_sets_the_name_only_for_that_command() {
    assert_eq!(
        at("strong", "token=1 env\necho \"$token\"\n"),
        [advice(3, 7, "$token", "token")]
    );
}

#[test]
fn a_quoted_command_name_is_the_same_command() {
    let source = "'read' -r token\n\"local\" -a files\n'mapfile' -t lines\necho \"$token ${files[0]} ${lines[0]}\"\n";

    assert_eq!(at("strong", source), Vec::<String>::new());
}

#[test]
fn a_quoted_source_or_eval_turns_the_rule_off_at_strict() {
    for command in ["'source' ./lib.sh", "'.' ./lib.sh", "\"eval\" \"$code\""] {
        let source = format!("{command}\nconst host: string = \"web1\"\necho \"$hots\"\n");
        assert_eq!(at("strict", &source), Vec::<String>::new(), "{command}");
    }
}

#[test]
fn eval_in_a_command_substitution_turns_the_rule_off_at_strict() {
    let source = "const host: string = \"web1\"\necho \"$(eval \"$code\")\"\necho \"$hots\"\n";

    assert_eq!(at("strict", source), Vec::<String>::new());
}

#[test]
fn a_name_that_an_expansion_builds_in_arithmetic_turns_the_rule_off() {
    assert_eq!(
        at(
            "strong",
            "read -r i\necho $(( total_$i + 1 ))\necho \"$unset_value\"\n"
        ),
        Vec::<String>::new()
    );
}

#[test]
fn an_increment_or_a_compound_assignment_reads_the_old_value() {
    assert_eq!(
        at(
            "strong",
            "(( counter++ ))\n(( total += 1 ))\n(( ready = 1 ))\necho \"$ready\"\n"
        ),
        [
            advice(2, 4, "counter", "counter"),
            advice(3, 4, "total", "total")
        ]
    );
}

#[test]
fn an_indirect_read_reads_its_reference() {
    assert_eq!(
        at("strong", "echo \"${!ref}\"\n"),
        [advice(2, 7, "$ref", "ref")]
    );
}

#[test]
fn two_reads_in_the_parts_of_one_expansion_are_two_errors() {
    assert_eq!(
        at(
            "strong",
            "read -r value\necho \"${value/$missing/$missing}\"\n"
        ),
        [
            advice(3, 15, "$missing", "missing"),
            advice(3, 24, "$missing", "missing")
        ]
    );
}

#[test]
fn a_bare_operand_of_a_number_test_is_arithmetic() {
    assert_eq!(
        at(
            "strong",
            "read -r count\nif [[ $count -gt limitt ]]; then\n  echo many\nfi\n"
        ),
        [advice(3, 18, "limitt", "limitt")]
    );
}

#[test]
fn each_command_of_a_template_is_at_its_column() {
    assert_eq!(
        at(
            "strong",
            "const up: string = \"$(ping \"$target\") $(ping \"$target\")\"\n"
        ),
        [
            advice(2, 29, "$target", "target"),
            advice(2, 47, "$target", "target")
        ]
    );
}

#[test]
fn the_names_of_the_modules_of_a_standard_module_are_set() {
    assert_eq!(
        at(
            "strong",
            "import \"std:cli\"\necho \"${__cli_names[@]} $width\"\n"
        ),
        Vec::<String>::new()
    );
}
