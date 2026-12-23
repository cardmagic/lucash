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

#[test]
fn a_one_line_each_block_on_a_declared_name_becomes_a_bash_for_loop() {
    let source = "const web = hosts\nweb.each { |h| ./deploy.sh \"$h\" }\n";

    assert!(
        translate(source).ends_with("\nfor h in \"${web[@]}\"; do ./deploy.sh \"$h\"; done\n"),
        "{}",
        translate(source)
    );
}

#[test]
fn a_multi_line_each_block_on_a_declared_name_ends_with_done() {
    let source = "var web = hosts\nweb.each { |h|\n  echo \"$h\"\n}\n";

    assert!(
        translate(source).ends_with("\nfor h in \"${web[@]}\"; do\n  echo \"$h\"\ndone\n"),
        "{}",
        translate(source)
    );
}

#[test]
fn an_each_block_on_an_undeclared_name_stays_bash() {
    let source = "web.each { |h| echo \"$h\" }\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_name_that_one_session_call_declares_stays_declared_in_the_next_call() {
    crate::translate_in_session("const session_hosts = hosts\n");

    let translated = crate::translate_in_session("session_hosts.each { |h| echo \"$h\" }\n");

    assert_eq!(
        translated,
        "for h in \"${session_hosts[@]}\"; do echo \"$h\"; done\n"
    );
}

#[test]
fn a_one_line_typed_function_becomes_a_one_line_bash_function() {
    let source = "function wait_for(seconds: number) { sleep \"$seconds\"; }\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define wait_for seconds 'number' required ''; function wait_for { __lucash_local seconds=\"$1\"; \
         __lucash_check_argument wait_for 1 seconds 'number' \"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\" || return 2; \
         sleep \"$seconds\"; }\n"
    );
}

#[test]
fn a_one_line_typed_function_leaves_no_block_open() {
    let source = "function greet(name: string) { echo \"$name\"; }\nfor (const host of hosts) {\n  greet \"$host\"\n}\n";

    assert!(
        translate(source).ends_with("\ndone\n"),
        "{}",
        translate(source)
    );
}

#[test]
fn a_one_line_each_block_with_a_semicolon_before_its_brace_ends_with_one_separator() {
    let source = "const web = hosts\nweb.each { |h| echo \"$h\"; }\n";

    assert!(
        translate(source).ends_with("\nfor h in \"${web[@]}\"; do echo \"$h\"; done\n"),
        "{}",
        translate(source)
    );
}

#[test]
fn a_one_line_each_block_that_ends_with_an_escaped_semicolon_keeps_it_as_a_word() {
    let source = "const web = hosts\nweb.each { |h| find \"$h\" -exec touch {} \\; }\n";

    assert!(
        translate(source)
            .ends_with("\nfor h in \"${web[@]}\"; do find \"$h\" -exec touch {} \\;; done\n"),
        "{}",
        translate(source)
    );
}
