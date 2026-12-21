#![expect(
    clippy::literal_string_with_formatting_args,
    reason = "the tests hold bash, where `${name:?}` is an expansion"
)]

use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn at(level: &str, body: &str) -> Vec<String> {
    messages(&format!("# typed: {level}\n{body}"))
}

/// Returns only the errors of the rule for names that are not set.
fn unset_at(level: &str, body: &str) -> Vec<String> {
    at(level, body)
        .into_iter()
        .filter(|message| message.contains("is not set in this file"))
        .collect()
}

fn none() -> Vec<String> {
    Vec::new()
}

fn advice(line: usize, column: usize, read: &str, name: &str) -> String {
    format!(
        "deploy.lsh:{line}:{column}: error: `{read}` is not set in this file; read an input from the environment with `${{{name}:?}}` or `${{{name}:-default}}`"
    )
}

const TYPO: &str = "const host: string = \"web1\"\necho \"$hots\"\n";

#[test]
fn a_typo_of_a_set_name_is_an_error_at_strict_and_strong() {
    for level in ["strict", "strong"] {
        assert_eq!(
            at(level, TYPO),
            ["deploy.lsh:3:7: error: `$hots` is not set in this file; did you mean `$host`?"],
            "level {level}"
        );
    }
}

#[test]
fn a_typo_is_not_an_error_at_basic_or_off() {
    for level in ["basic", "off"] {
        assert_eq!(at(level, TYPO), none(), "level {level}");
    }
    assert_eq!(messages(TYPO), none());
}

#[test]
fn a_name_that_nothing_sets_is_an_error_only_at_strong() {
    assert_eq!(at("strict", "echo \"$target\"\n"), none());
    assert_eq!(
        at("strong", "echo \"$target\"\n"),
        [advice(2, 7, "$target", "target")]
    );
}

#[test]
fn an_environment_name_that_nothing_sets_is_an_error_only_at_strong() {
    assert_eq!(unset_at("strict", "echo \"$BRANCH\"\n"), none());
    assert_eq!(
        unset_at("strong", "echo \"$BRANCH\"\necho \"${BRANCH}\"\n"),
        [
            advice(2, 7, "$BRANCH", "BRANCH"),
            advice(3, 7, "$BRANCH", "BRANCH")
        ]
    );
}

#[test]
fn a_check_for_an_unset_value_once_declares_the_name_for_the_file() {
    let source = "echo \"$target\"\n: \"${target:?set target}\"\necho \"$target\"\n";

    assert_eq!(at("strong", source), none());
}

#[test]
fn a_typed_read_with_a_check_or_a_default_passes_at_strong() {
    assert_eq!(
        at(
            "strong",
            "declare branch: string = \"${BRANCH:?set BRANCH}\"\necho \"$BRANCH $branch\"\n"
        ),
        none()
    );
    assert_eq!(
        at(
            "strong",
            "declare branch: string = \"${BRANCH:-main}\"\necho \"$branch\"\n"
        ),
        none()
    );
}

#[test]
fn an_expected_error_comment_allows_the_error() {
    let source =
        "const host: string = \"web1\"\n# lsc-expect-error: the caller sets hots\necho \"$hots\"\n";

    assert_eq!(at("strong", source), none());
}

#[test]
fn a_strict_file_with_source_or_eval_gets_no_error() {
    for command in ["source ./lib.sh", ". ./lib.sh", "eval \"$code\""] {
        let source = format!("{command}\nconst host: string = \"web1\"\necho \"$hots\"\n");
        assert_eq!(unset_at("strict", &source), none(), "{command}");
    }
}

#[test]
fn a_strong_file_with_source_still_gets_the_error() {
    let source = "source ./lib.sh\nconst host: string = \"web1\"\necho \"$hots\"\n";

    assert_eq!(
        unset_at("strong", source),
        ["deploy.lsh:4:7: error: `$hots` is not set in this file; did you mean `$host`?"]
    );
}

#[test]
fn the_prune_template_passes_at_strong() {
    let source = r#"#!/usr/bin/env lucash
# typed: strong
# prune.lsh
needs find

function prune(dir: string, days: number): boolean
  requires dir != "/" && !dir.includes("..")
  requires days >= 1 && days % 1 == 0
{
  local -a files
  mapfile -t files < <(find "$dir" -maxdepth 1 -type f -name '*.log' -mmin "+$((days * 1440))")
  local count: number = 0
  for file in "${files[@]}"; do
    rm -- "$file"
    count=$((count + 1))
  done
  echo "removed $count files"
}

if (( $# != 2 )); then
  echo "usage: prune.lsh DIR DAYS" >&2
  exit 64
fi
prune "$1" "$2"
"#;

    assert_eq!(messages(source), none());
}

#[test]
fn a_typo_in_a_command_substitution_is_at_its_column() {
    assert_eq!(
        at(
            "strict",
            "const host: string = \"web1\"\necho \"$(ping -c 1 \"$hots\")\"\n"
        ),
        ["deploy.lsh:3:20: error: `$hots` is not set in this file; did you mean `$host`?"]
    );
}

#[test]
fn a_typo_in_a_typed_local_is_at_its_column_in_the_source() {
    let source = "function show(host: string): boolean {\n  local url: string = \"http://$hots\"\n  echo \"$url\"\n}\n";

    assert_eq!(
        at("strict", source),
        ["deploy.lsh:3:31: error: `$hots` is not set in this file; did you mean `$host`?"]
    );
}

#[test]
fn a_typo_in_an_unquoted_heredoc_is_an_error() {
    let source = "const host: string = \"web1\"\ncat <<EOF\nhost: $hots\nEOF\n";

    assert_eq!(
        at("strict", source),
        ["deploy.lsh:4:7: error: `$hots` is not set in this file; did you mean `$host`?"]
    );
}

#[test]
fn quoted_text_is_not_a_read() {
    let source = "echo '$target'\necho \"\\$target\"\ncat <<'EOF'\n$target\nEOF\n";

    assert_eq!(at("strong", source), none());
}

#[test]
fn a_typo_in_arithmetic_is_an_error() {
    let source = "var count: number = 0\nvar limit: number = 3\necho $(( cout + 1 ))\nif (( count < limitt )); then\n  echo less\nfi\n";

    assert_eq!(
        at("strict", source),
        [
            "deploy.lsh:4:10: error: `cout` is not set in this file; did you mean `count`?",
            "deploy.lsh:5:15: error: `limitt` is not set in this file; did you mean `limit`?",
        ]
    );
}

#[test]
fn a_typo_in_a_lucash_expression_is_an_error() {
    let source = "const host: string = \"web1\"\nconst url: string = \"http://$hots\"\nif (hots == \"web1\") {\n  echo \"$url\"\n}\n";

    assert_eq!(
        at("strict", source),
        [
            "deploy.lsh:3:29: error: `$hots` is not set in this file; did you mean `$host`?",
            "deploy.lsh:4:5: error: `hots` is not set in this file; did you mean `host`?",
        ]
    );
}

#[test]
fn a_name_in_a_contract_clause_has_only_the_contract_error() {
    let source =
        "function probe(host: string): boolean\n  requires hots != \"\"\n{\n  echo \"$host\"\n}\n";

    assert_eq!(
        at("strong", source),
        ["deploy.lsh:3:12: error: `hots` is not a parameter of `probe`"]
    );
}

#[test]
fn a_typed_read_of_an_environment_variable_declares_it() {
    let source = "const token: string = \"$API_TOKEN\"\nfunction paint(): boolean {\n  local no_color: string = \"$NO_COLOR\"\n  echo \"$no_color $API_TOKEN $token\"\n}\n";

    assert_eq!(at("strong", source), none());
}

#[test]
fn a_typed_read_of_a_lowercase_name_does_not_declare_it() {
    assert_eq!(
        at(
            "strong",
            "declare copy: string = \"$origin\"\necho \"$copy\"\n"
        ),
        [advice(2, 25, "$origin", "origin")]
    );
}
