use crate::docs::{DocItem, DocKind, docs};

fn names(source: &str) -> Vec<String> {
    docs(source).into_iter().map(|item| item.name).collect()
}

fn only(source: &str) -> DocItem {
    let mut items = docs(source);
    assert_eq!(items.len(), 1, "{items:?}");
    items.remove(0)
}

#[test]
fn a_function_has_its_parameters_return_type_line_and_comment() {
    let item = only(
        "# typed: strong

# Runs a command again.
#
#   retry 3 { false }
export function retry(times: number, label?: string, wait: number = 1, ...rest: string[], body: block): boolean {
}
",
    );

    assert_eq!(item.name, "retry");
    assert_eq!(item.kind, DocKind::Function);
    assert_eq!(item.line, 6);
    assert_eq!(item.return_type, "boolean");
    assert_eq!(item.comment, "Runs a command again.\n\n  retry 3 { false }");
    let parameters: Vec<(&str, &str, &str, &str)> = item
        .parameters
        .iter()
        .map(|parameter| {
            (
                parameter.name.as_str(),
                parameter.type_text.as_str(),
                parameter.kind.as_str(),
                parameter.default.as_str(),
            )
        })
        .collect();
    assert_eq!(
        parameters,
        [
            ("times", "number", "required", ""),
            ("label", "string", "optional", ""),
            ("wait", "number", "default", "1"),
            ("rest", "string[]", "rest", ""),
            ("body", "block", "block", ""),
        ]
    );
}

#[test]
fn values_and_types_have_their_type_text() {
    let items = docs(
        "# The port.
export const port: number = 80
export var name = \"x\"
export type Port = number | string
",
    );

    let found: Vec<(&str, DocKind, &str, &str)> = items
        .iter()
        .map(|item| {
            (
                item.name.as_str(),
                item.kind,
                item.type_text.as_str(),
                item.comment.as_str(),
            )
        })
        .collect();
    assert_eq!(
        found,
        [
            ("port", DocKind::Constant, "number", "The port."),
            ("name", DocKind::Variable, "", ""),
            ("Port", DocKind::Type, "number | string", ""),
        ]
    );
}

#[test]
fn a_function_has_its_contract_clauses() {
    let item = only(
        "# Halves a number.
export function half(value: number): number
  requires value >= 0
  ensures result <= value
{
  echo $((value / 2))
}
",
    );

    assert_eq!(item.comment, "Halves a number.");
    assert_eq!(item.requires, ["value >= 0"]);
    assert_eq!(item.ensures, ["result <= value"]);
}

#[test]
fn a_blank_line_ends_a_comment() {
    assert_eq!(only("# Notes.\n\nexport const a: number = 1\n").comment, "");
}

#[test]
fn directives_and_the_shebang_are_not_comments() {
    let source = "#!/usr/bin/env lucash
# typed: strong
# shellcheck disable=SC2034
# lsc-expect-error
# The answer.
export const answer: number = 42
";

    assert_eq!(only(source).comment, "The answer.");
}

#[test]
fn private_names_and_bash_exports_do_not_count() {
    let source = "function private(name: string): string {
}
const hidden: number = 1
export PATH=/bin
export function shown(): string {
}
";

    assert_eq!(names(source), ["shown"]);
}

#[test]
fn text_in_quotes_and_heredocs_does_not_count() {
    let source = "cat <<EOF
export function quoted(): string {
EOF
text='
export const word: number = 1
'
export const real: number = 1
";

    assert_eq!(names(source), ["real"]);
}

#[test]
fn windows_line_ends_do_not_change_the_result() {
    let item = only("# The port.\r\nexport const port: number = 80\r\n");

    assert_eq!(item.comment, "The port.");
    assert_eq!(item.type_text, "number");
}
