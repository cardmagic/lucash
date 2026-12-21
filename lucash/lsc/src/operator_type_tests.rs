use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

#[test]
fn an_operator_on_values_of_the_wrong_kinds_is_an_error() {
    assert_eq!(
        messages("const total = 1 + \"a\"\n"),
        [
            "deploy.lsh:1:1: error: `+` adds two numbers or joins two strings, but the values are a number and a string"
        ]
    );
    assert_eq!(
        messages("var count: number = 2\nconst both = count && true\n"),
        ["deploy.lsh:2:1: error: `&&` needs a boolean, but the left side is a number"]
    );
    assert_eq!(
        messages("const pick = 1 ? \"a\" : \"b\"\n"),
        ["deploy.lsh:1:1: error: the condition of `?` needs a boolean, but the value is a number"]
    );
    assert_eq!(
        messages("const low = -\"a\"\n"),
        ["deploy.lsh:1:1: error: `-` needs a number, but the value is a string"]
    );
    assert_eq!(
        messages("const order = 1 < \"a\"\n"),
        [
            "deploy.lsh:1:1: error: `<` compares two numbers or two strings, but the values are a number and a string"
        ]
    );
}

#[test]
fn operators_on_values_of_the_right_kinds_are_not_errors() {
    let source = "const total: number = 1 + 2 * 3\nconst label: string = \"web\" + \"1\"\nconst low: number = -total\nconst kind: string = typeof total\nconst pick: string = total > 2 ? \"many\" : \"few\"\n";

    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn the_type_of_an_operator_must_fit_the_declared_type() {
    assert_eq!(
        messages("const total: string = 1 + 2\n"),
        ["deploy.lsh:1:1: error: `total` must be a string, but the value is an integer"]
    );
    assert_eq!(
        messages("const kind: number = typeof 1\n"),
        ["deploy.lsh:1:1: error: `kind` must be a number, but the value is a string"]
    );
}

#[test]
fn a_field_and_a_length_have_their_types() {
    assert_eq!(
        messages(
            "const server = { host: \"web1\", port: 80 }\nconst host: number = server.host\nconst port: number = server.port\nconst size: number = \"web1\".length\n"
        ),
        ["deploy.lsh:2:1: error: `host` must be a number, but the value is a string"]
    );
}

#[test]
fn an_operator_on_a_value_that_lsc_does_not_know_is_not_an_error() {
    assert_eq!(
        messages("const words = \"$(printf a)\" + 1\n"),
        [
            "deploy.lsh:1:1: error: `+` adds two numbers or joins two strings, but the values are a string and a number"
        ]
    );
    assert_eq!(
        messages("const total = missing + 1\n"),
        Vec::<String>::new()
    );
}

#[test]
fn long_integer_expression_is_inferred_once_per_operand() {
    let expression = (0..40).fold("1".to_owned(), |acc, _| format!("{acc} + 1"));
    assert_eq!(
        messages(&format!("const total: integer = {expression}\n")),
        Vec::<String>::new()
    );
}

#[test]
fn untyped_var_widens_integer_members_at_every_depth() {
    for (source, expected) in [
        (
            "var xs = [1 + 1]\nconst result: integer[] = xs\n",
            "an integer[], but the value is a number[]",
        ),
        (
            "var xs = { nested: { value: 2 + 3 } }\nconst result: { nested: { value: integer } } = xs\n",
            "a { nested: { value: integer } }, but the value is a { nested: { value: number } }",
        ),
        (
            "var xs = [[1 + 1]]\nconst result: integer[][] = xs\n",
            "an integer[][], but the value is a number[][]",
        ),
    ] {
        assert_eq!(
            messages(source),
            [format!(
                "deploy.lsh:2:1: error: `result` must be {expected}"
            )],
            "{source}"
        );
    }
}

#[test]
fn exact_literal_division_is_integer_but_non_exact_division_is_number() {
    assert_eq!(
        messages("const days: integer = 4 / 2\nconst neg: integer = -4 / 2\n"),
        Vec::<String>::new()
    );
    for value in [
        "5 / 2",
        "2 / 0",
        "170141183460469231731687303715884105728 / 1",
        "-(-170141183460469231731687303715884105728)",
    ] {
        assert_eq!(
            messages(&format!("const days: integer = {value}\n")),
            ["deploy.lsh:1:1: error: `days` must be an integer, but the value is a number"],
            "{value}"
        );
    }
}
