use crate::translate;

const PLACE: &str = "\"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"";

fn opening(receiver: &str, name: &str) -> String {
    format!(
        "__lucash_declare var __lucash_values '' '{receiver}' {PLACE} && for {name} in \"${{__lucash_values[@]}}\"; do"
    )
}

#[test]
fn a_one_line_each_block_on_a_chain_loops_over_the_value_of_the_chain() {
    let source = "const hosts = [\"web1\", \"db1\"]\nhosts.filter(h => h.startsWith(\"web\")).each { |h| echo \"$h\" }\n";

    let translated = translate(source);

    assert_eq!(
        translated.lines().nth(1),
        Some(
            format!(
                "{} echo \"$h\"; done",
                opening("hosts.filter(h => h.startsWith(\"web\"))", "h")
            )
            .as_str()
        )
    );
}

#[test]
fn a_multi_line_each_block_on_a_chain_ends_with_done() {
    let source = "var hosts = []\nhosts.filter(h => h != \"\").each { |h|\n  echo \"$h\"\n}\n";

    let translated = translate(source);

    assert!(
        translated.ends_with(&format!(
            "\n{}\n  echo \"$h\"\ndone\n",
            opening("hosts.filter(h => h != \"\")", "h")
        )),
        "{translated}"
    );
}

#[test]
fn a_do_block_on_a_chain_keeps_its_done() {
    let source =
        "const hosts = []\n  hosts.filter(h => h != \"\").each do |h|\n  echo \"$h\"\ndone\n";

    let translated = translate(source);

    assert!(
        translated.ends_with(&format!(
            "\n  {}\n  echo \"$h\"\ndone\n",
            opening("hosts.filter(h => h != \"\")", "h")
        )),
        "{translated}"
    );
}

#[test]
fn an_each_block_on_an_index_of_a_declared_name_loops_over_the_element() {
    let source = "const groups = []\ngroups[0].each { |h| echo \"$h\" }\n";

    let translated = translate(source);

    assert_eq!(
        translated.lines().nth(1),
        Some(format!("{} echo \"$h\"; done", opening("groups[0]", "h")).as_str())
    );
}

#[test]
fn a_single_quote_in_a_chain_is_escaped_for_bash() {
    let source = "const hosts = []\nhosts.filter(h => h != 'x').each { |h| echo }\n";

    let translated = translate(source);

    assert!(
        translated.contains("'hosts.filter(h => h != '\\''x'\\'')'"),
        "{translated}"
    );
}

#[test]
fn a_chain_on_an_undeclared_name_stays_bash() {
    let source = "hosts.filter(h => h != \"\").each { |h| echo \"$h\" }\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_chain_that_does_not_start_with_a_name_stays_bash() {
    let source = "const hosts = []\n./hosts.each { |h| echo }\n";

    assert!(translate(source).ends_with("\n./hosts.each { |h| echo }\n"));
}
