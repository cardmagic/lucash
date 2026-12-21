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
