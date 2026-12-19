use crate::translate;

#[test]
fn a_do_block_on_a_declared_name_opens_a_bash_for_loop_and_keeps_its_done() {
    let source = "const web = hosts\nweb.each do |h|\n  ./deploy.sh \"$h\"\ndone\n";

    assert!(
        translate(source).ends_with("\nfor h in \"${web[@]}\"; do\n  ./deploy.sh \"$h\"\ndone\n"),
        "{}",
        translate(source)
    );
}

#[test]
fn a_one_line_do_block_keeps_its_body_and_its_done() {
    let source = "const web = hosts\nweb.each do |h| ./deploy.sh \"$h\"; done\n";

    assert!(
        translate(source).ends_with("\nfor h in \"${web[@]}\"; do ./deploy.sh \"$h\"; done\n"),
        "{}",
        translate(source)
    );
}

#[test]
fn a_brace_in_a_do_block_stays_a_brace() {
    let source =
        "const web = hosts\nweb.each do |h|\n  show() {\n    echo \"$h\"\n  }\n  show\ndone\n";

    assert!(
        translate(source).ends_with("; do\n  show() {\n    echo \"$h\"\n  }\n  show\ndone\n"),
        "{}",
        translate(source)
    );
}

#[test]
fn a_do_block_on_an_undeclared_name_stays_bash() {
    let source = "web.each do |h|\n  echo \"$h\"\ndone\n";

    assert_eq!(translate(source), source);
}
