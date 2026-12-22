use crate::{
    condition::{ConditionSite, conditions},
    translate,
};

const PLACE: &str = "\"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"";

fn call(expression: &str) -> String {
    format!("__lucash_condition '{expression}' {PLACE}")
}

#[test]
fn an_if_block_becomes_a_bash_if_and_its_brace_becomes_fi() {
    let source = "if (replicas > 2) {\n  echo big\n}\n";

    assert_eq!(
        translate(source),
        format!("if {}; then\n  echo big\nfi\n", call("replicas > 2"))
    );
}

#[test]
fn else_if_and_else_lines_continue_the_bash_if() {
    let source = "if (n > 2) {\n  echo a\n} else if (n == 2) {\n  echo b\n} else {\n  echo c\n}\n";

    assert_eq!(
        translate(source),
        format!(
            "if {}; then\n  echo a\n elif {}; then\n  echo b\n else\n  echo c\nfi\n",
            call("n > 2"),
            call("n == 2")
        )
    );
}

#[test]
fn a_while_block_becomes_a_bash_while_loop_and_its_brace_becomes_done() {
    let source = "while (count < 3) {\n  echo \"$count\"\n}\n";

    assert_eq!(
        translate(source),
        format!("while {}; do\n  echo \"$count\"\ndone\n", call("count < 3"))
    );
}

#[test]
fn a_one_line_if_with_else_if_and_else_becomes_one_bash_line() {
    let source = "if (n > 5) { echo huge } else if (n > 2) { echo big; } else { echo small }\n";

    assert_eq!(
        translate(source),
        format!(
            "if {}; then echo huge; elif {}; then echo big; else echo small; fi\n",
            call("n > 5"),
            call("n > 2")
        )
    );
}

#[test]
fn a_one_line_while_becomes_one_bash_line() {
    let source = "while (left > 0) { left=$((left - 1)) }\n";

    assert_eq!(
        translate(source),
        format!("while {}; do left=$((left - 1)); done\n", call("left > 0"))
    );
}

#[test]
fn a_single_quote_in_a_condition_is_escaped_for_bash() {
    let source = "if (name == 'web') {\n}\n";

    assert_eq!(
        translate(source),
        "if __lucash_condition 'name == '\\''web'\\''' \"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"; then\nfi\n"
    );
}

#[test]
fn a_brace_in_the_condition_does_not_end_it() {
    let source = "if (name == \"}\") {\n  echo yes\n}\n";

    assert_eq!(
        translate(source),
        format!("if {}; then\n  echo yes\nfi\n", call("name == \"}\""))
    );
}

#[test]
fn a_bash_if_with_a_subshell_condition_stays_bash() {
    let source = "if (cd /tmp && ls); then\n  echo yes\nfi\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_bash_group_after_then_and_else_stays_bash() {
    let source = "if true; then {\n  echo a\n} else {\n  echo b\n} fi\n";

    assert_eq!(translate(source), source);
}

#[test]
fn an_if_block_in_a_bash_group_keeps_the_brace_of_the_group() {
    let source = "{\n  if (ok) {\n    echo yes\n  }\n}\n";

    assert_eq!(
        translate(source),
        format!("{{\n  if {}; then\n    echo yes\n  fi\n}}\n", call("ok"))
    );
}

#[test]
fn conditions_lists_each_condition_with_its_line_and_column() {
    let source = "echo start\n  if (a > 1) {\n  } else if (b) {\n  }\nwhile (c) { x } \nif (d) { y } else if (e) { z }\n";

    let sites: Vec<(usize, usize, String)> = conditions(source)
        .into_iter()
        .map(
            |ConditionSite {
                 line,
                 column,
                 expression,
             }| (line, column, expression),
        )
        .collect();

    assert_eq!(
        sites,
        vec![
            (2, 7, String::from("a > 1")),
            (3, 14, String::from("b")),
            (5, 8, String::from("c")),
            (6, 5, String::from("d")),
            (6, 23, String::from("e")),
        ]
    );
}

#[test]
fn conditions_skip_quoted_programs_and_heredocs_but_keep_source_positions() {
    let source =
        "awk '\n  if ($1 !~ /x/) {\n  }\n'\ncat <<TEXT\nwhile (bad) {\nTEXT\nif (ok) {\n}\n";
    let sites = conditions(source);
    assert_eq!(sites.len(), 1);
    assert!(
        sites
            .iter()
            .any(|site| site.line == 8 && site.expression == "ok")
    );
}
