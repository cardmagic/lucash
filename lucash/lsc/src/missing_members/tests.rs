use crate::check;

pub(super) fn messages(source: &str) -> Vec<String> {
    check("main.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

pub(super) const HEAD: &str = "# typed: strong
const host: string = \"db.example\"
const ports: number[] = [80, 443]
const server = { name: \"web\", port: 8080 }
type Config = { host: string, port: number }
const config: Config = { host: \"a\", port: 1 }
";

pub(super) fn with_head(lines: &str) -> Vec<String> {
    messages(&format!("{HEAD}{lines}"))
}

pub(super) fn error(line: usize, column: usize, text: &str) -> String {
    format!("main.lsh:{line}:{column}: error: {text}")
}

#[test]
fn a_method_that_a_string_does_not_have_is_an_error_at_its_name() {
    assert_eq!(
        with_head("const upper: string = host.toUpperCas()\n"),
        [error(7, 28, "a string has no method `toUpperCas`")]
    );
}

#[test]
fn a_property_that_an_array_does_not_have_is_an_error_at_its_name() {
    assert_eq!(
        with_head("const n: number = ports.size\n"),
        [error(7, 25, "an array has no property `size`")]
    );
}

#[test]
fn a_method_that_an_array_does_not_have_is_an_error_at_its_name() {
    assert_eq!(
        with_head("const first: number = ports.first()\n"),
        [error(7, 29, "an array has no method `first`")]
    );
}

#[test]
fn a_field_that_an_inferred_record_does_not_have_is_an_error() {
    assert_eq!(
        with_head("const bad: string = server.hostname\n"),
        [error(
            7,
            28,
            "a record { name, port } has no field `hostname`"
        )]
    );
}

#[test]
fn a_field_without_a_type_on_the_target_is_an_error_too() {
    assert_eq!(
        with_head("const x = server.hostname\n"),
        [error(
            7,
            18,
            "a record { name, port } has no field `hostname`"
        )]
    );
}

#[test]
fn a_field_that_an_alias_does_not_have_is_an_error() {
    assert_eq!(
        with_head("const p: number = config.prot\n"),
        [error(7, 26, "a record { host, port } has no field `prot`")]
    );
}

#[test]
fn a_member_that_the_value_has_is_not_an_error() {
    let lines = "const ok: string = host.toUpperCase()
const count: number = ports.length
const name: string = server.name
const port: number = config.port
const keys: string[] = config.keys()
const size: number = host.length
";

    assert_eq!(with_head(lines), Vec::<String>::new());
}

#[test]
fn a_member_in_a_condition_is_an_error_at_its_name() {
    assert_eq!(
        with_head("if (config.prot > 1) { echo big }\n"),
        [error(7, 12, "a record { host, port } has no field `prot`")]
    );
    assert_eq!(
        with_head("while (ports.size > 3) {\n  echo wait\n}\n"),
        [error(7, 14, "an array has no property `size`")]
    );
}

#[test]
fn a_member_in_a_contract_clause_is_an_error_at_its_name() {
    let lines = "function deploy(target: Config, ...tags: string[])
  requires target.prot > 0
  requires tags.size > 0
{
  echo \"${target[host]}\"
}
function label(name: string): string
  ensures result.size > 0
{
  echo \"$name\"
}
";

    assert_eq!(
        with_head(lines),
        [
            error(8, 19, "a record { host, port } has no field `prot`"),
            error(9, 17, "an array has no property `size`"),
            error(14, 18, "a string has no property `size`"),
        ]
    );
}

#[test]
fn a_member_in_a_chain_is_an_error() {
    assert_eq!(
        with_head("const n: number = ports.filter(p => p > 80).size\n"),
        [error(7, 45, "an array has no property `size`")]
    );
}

#[test]
fn a_member_in_an_argument_or_a_string_is_an_error() {
    let lines = "function describe(port: number): string {
  echo \"$port\"
}
const shown: string = describe(config.prot)
const label: string = \"port ${config.prot}\"
";

    assert_eq!(
        with_head(lines),
        [
            error(10, 39, "a record { host, port } has no field `prot`"),
            error(11, 38, "a record { host, port } has no field `prot`"),
        ]
    );
}

#[test]
fn a_call_of_length_tells_that_length_is_a_property() {
    assert_eq!(
        with_head("const n = ports.length()\n"),
        [error(
            7,
            17,
            "`length` is a property: use `.length` without parentheses"
        )]
    );
}

#[test]
fn a_number_has_no_property() {
    assert_eq!(
        with_head("const count: number = 3\nconst c = count.size\n"),
        [error(8, 17, "a number has no property `size`")]
    );
}

#[test]
fn a_union_of_string_literals_is_a_string() {
    assert_eq!(
        with_head(
            "const stage: \"build\" | \"deploy\" = \"build\"\nconst s = stage.toUpperCas()\n"
        ),
        [error(8, 17, "a string has no method `toUpperCas`")]
    );
}

#[test]
fn question_dot_checks_the_value_without_null() {
    assert_eq!(
        with_head("var maybe: Config | null = null\nconst m = maybe?.prot\n"),
        [error(8, 18, "a record { host, port } has no field `prot`")]
    );
}

#[test]
fn a_narrowed_name_has_its_narrowed_type() {
    let lines = "var value: string | number = \"a\"
if (typeof value == \"string\") {
  const loud = value.toUpperCas()
}
";

    assert_eq!(
        with_head(lines),
        [error(9, 22, "a string has no method `toUpperCas`")]
    );
}

#[test]
fn the_check_runs_at_each_level_except_off() {
    let body = "const host: string = \"db.example\"\nconst upper = host.toUpperCas()\n";

    assert_eq!(
        messages(body),
        [error(2, 20, "a string has no method `toUpperCas`")]
    );
    for level in ["strict", "strong"] {
        assert_eq!(
            messages(&format!("# typed: {level}\n{body}")),
            [error(3, 20, "a string has no method `toUpperCas`")]
        );
    }
    assert_eq!(
        messages(&format!("# typed: off\n{body}")),
        Vec::<String>::new()
    );
}

#[test]
fn a_missing_method_gives_no_type_to_its_result() {
    assert_eq!(
        with_head("const n: number = ports.trim()\n"),
        [error(7, 25, "an array has no method `trim`")]
    );
}

#[test]
fn a_const_in_a_function_body_is_seen_in_that_body() {
    let lines = "function show(label: string) {
  const port: number = 80
  const n = port.size
  echo \"$n\"
}
";

    assert_eq!(
        with_head(lines),
        [error(9, 18, "a number has no property `size`")]
    );
}

#[test]
fn the_error_is_at_the_member_that_the_value_does_not_have() {
    assert_eq!(
        with_head("if (server.name == \"a\" && ports.name == \"b\") { echo x }\n"),
        [error(7, 33, "an array has no property `name`")]
    );
    assert_eq!(
        with_head("const pair = [\".size\", \"${ports.length}.size\", ports.size]\n"),
        [error(7, 54, "an array has no property `size`")]
    );
}

#[test]
fn a_method_comes_before_its_arguments() {
    assert_eq!(
        with_head("const x = host.toUpperCas(ports.size)\n"),
        [error(7, 16, "a string has no method `toUpperCas`")]
    );
}

#[test]
fn a_call_of_length_on_a_number_gets_no_hint() {
    assert_eq!(
        with_head("const count: number = 3\nconst c = count.length()\n"),
        [error(8, 17, "a number has no method `length`")]
    );
}

#[test]
fn an_integer_has_the_same_members_as_a_number() {
    assert_eq!(
        with_head("const whole: integer = 3\nconst a = whole.size\nconst b = whole.trim()\n"),
        [
            error(8, 17, "a number has no property `size`"),
            error(9, 17, "a number has no method `trim`"),
        ]
    );
}
