use crate::translate;

#[test]
fn a_for_of_loop_over_a_name_becomes_a_bash_for_loop_and_its_brace_becomes_done() {
    let source = "for (const host of hosts) {\n  echo \"$host\"\n}\n";

    assert_eq!(
        translate(source),
        "for host in \"${hosts[@]}\"; do\n  echo \"$host\"\ndone\n"
    );
}

#[test]
fn only_the_brace_of_the_loop_becomes_done_when_blocks_nest() {
    let source = "show() {\n  for (const host of hosts) {\n    { echo \"$host\"; }\n  }\n}\n";

    assert_eq!(
        translate(source),
        "show() {\n  for host in \"${hosts[@]}\"; do\n    { echo \"$host\"; }\n  done\n}\n"
    );
}

#[test]
fn the_brace_of_a_typed_function_stays_a_brace() {
    let source =
        "function greet(name: string) {\n  for (const host of hosts) {\n    echo\n  }\n}\n";

    let translated = translate(source);

    assert!(translated.ends_with("  done\n}\n"), "{translated}");
}
