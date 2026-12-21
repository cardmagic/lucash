use crate::audit;

fn findings(source: &str) -> Vec<String> {
    audit::check("script", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

#[test]
fn keeps_literal_bash_names_including_the_translation_prefix() {
    let output = findings("global=1\nf() { __lucash_value_global=2; }\n");
    assert_eq!(output.len(), 1);
    assert!(
        output
            .first()
            .unwrap()
            .contains("[missing-local] `__lucash_value_global`")
    );
    assert_eq!(
        findings("f() { local __lucash_value_item; __lucash_value_item[0]=1; }"),
        Vec::<String>::new()
    );
}

#[test]
fn checks_loop_writes_in_declaration_order_without_flagging_list_splitting() {
    let output = findings(
        r"for shared in $list; do :; done
for ((global=0; global<2; ++global)); do :; done
f() {
  local value counter
  for value in $list; do echo $value; done
  for item in $list; do item=x; done
  local item
  for ((counter=0, start=1; counter<limit; ++counter, end+=2)); do :; done
  for ((; remaining--; )); do :; done
  global=1 shared=1
  ( for isolated in a; do :; done )
}
",
    );
    assert_eq!(output.len(), 4, "{output:?}");
    for (line, name) in [(6, "item"), (8, "start"), (8, "end"), (9, "remaining")] {
        assert!(
            output.iter().any(|finding| finding
                .starts_with(&format!("script:{line}:3: error: [missing-local] `{name}`"))),
            "{output:?}"
        );
    }
}

#[test]
fn follows_writes_inside_arithmetic_targets_and_expressions() {
    let output = findings(
        "f() { for ((items[index++]=0; -values[other++] < limit; ready ? ++left : right++)); do :; done; }",
    );
    assert_eq!(output.len(), 5, "{output:?}");
    for name in ["items", "index", "other", "left", "right"] {
        assert!(
            output
                .iter()
                .any(|finding| finding.contains(&format!("[missing-local] `{name}`"))),
            "{output:?}"
        );
    }
}

#[test]
fn checks_standalone_arithmetic_writes_without_reporting_reads() {
    let output = findings(
        "((global=1))
f() {
  local count
  ((count++, global+=2))
  ((read_only < limit))
  ( ((isolated++)) )
  ((leak = 1))
  ((leak++))
  ((++other))
  local other
}
",
    );
    assert_eq!(output.len(), 2, "{output:?}");
    for (line, name) in [(7, "leak"), (9, "other")] {
        assert!(
            output.iter().any(|finding| finding
                .starts_with(&format!("script:{line}:3: error: [missing-local] `{name}`"))),
            "{output:?}"
        );
    }
}

#[test]
fn tracks_arithmetic_writes_with_expanded_operands_without_guessing_dynamic_names() {
    let output = findings(
        r"((global=$1))
f() {
  ((total += $n))
  ((global += ${count-0}))
  for ((index=$1; index < ${#items[@]}; index+=${step})); do :; done
  ((items[$i] = $(amount)))
  ((${prefix}count++))
}
",
    );
    assert_eq!(output.len(), 4, "{output:?}");
    for name in ["total", "index", "items"] {
        assert!(
            output
                .iter()
                .any(|finding| finding.contains(&format!("error: [missing-local] `{name}`"))),
            "{output:?}"
        );
    }
    assert!(
        output
            .iter()
            .any(|finding| finding.starts_with("script:7:3: note: could not determine writes")),
        "{output:?}"
    );
}

#[test]
fn follows_nested_arithmetic_expansions_and_notes_unsupported_syntax() {
    let output = findings("(( \"$dynamic\" ))\nf() { ((sum += $((inner += $n)))); }");
    assert_eq!(output.len(), 3, "{output:?}");
    assert!(
        output
            .first()
            .unwrap()
            .contains("note: could not determine writes")
    );
    for name in ["sum", "inner"] {
        assert!(
            output
                .iter()
                .any(|finding| finding.contains(&format!("error: [missing-local] `{name}`"))),
            "{output:?}"
        );
    }
}

#[test]
fn inspects_conditional_arithmetic_operands_including_quoted_nested_values() {
    let output = findings(
        r#"f() {
  ((total += ${fallback:-$((inner++))}))
  ((other = ${alt:+"${nested:-$((++deep))}"}))
  ((total += ${fallback:-\$((literal++))}))
  ((total += ${fallback:-$(echo $((isolated++)))}))
}"#,
    );
    for name in ["total", "inner", "other", "deep"] {
        assert!(
            output
                .iter()
                .any(|finding| finding.contains(&format!("[missing-local] `{name}`"))),
            "{output:?}"
        );
    }
    assert!(
        !output
            .iter()
            .any(|finding| finding.contains("`literal`") || finding.contains("`isolated`")),
        "{output:?}"
    );
}

#[test]
fn retains_known_writes_when_a_nested_operand_cannot_be_analyzed() {
    let output = findings(
        r#"((global += $(( "$variable" ))))
f() {
  ((global++))
  ((total += ${fallback:-$(( "$dynamic" ))}))
  ((direct += $(( ${prefix}name++ )) + $((sibling++))))
}"#,
    );
    for name in ["total", "direct", "sibling"] {
        assert!(
            output
                .iter()
                .any(|line| line.contains(&format!("[missing-local] `{name}`"))),
            "{output:?}"
        );
    }
    assert_eq!(
        output.iter().filter(|line| line.contains("note:")).count(),
        3,
        "{output:?}"
    );
    assert_eq!(output.len(), 6, "{output:?}");
}

#[test]
fn recognizes_direct_parameter_assignments_in_arithmetic_operands() {
    let output = findings(
        r"((shared=${global:=0}))
f() {
  local total known
  ((total += ${count:=1} + ${items[index++]=2}))
  ((total += ${known:=${inner:=1}} + ${global=1}))
  ((total += ${read_only:-1} + ${!indirect:=2}))
}",
    );
    for name in ["count", "items", "index", "inner"] {
        assert!(
            output
                .iter()
                .any(|line| line.contains(&format!("[missing-local] `{name}`"))),
            "{output:?}"
        );
    }
    assert_eq!(output.len(), 4, "{output:?}");
}

#[test]
fn command_prefixes_neither_declare_globals_nor_overwrite_callers() {
    let output = findings("NAME=temporary true\nf() { OTHER=temporary echo ok; NAME=persistent; }");
    assert_eq!(output.len(), 1, "{output:?}");
    assert!(output.first().unwrap().contains("[missing-local] `NAME`"));
}
