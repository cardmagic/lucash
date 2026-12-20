use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("main.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

const IT: &str = "function it(name: string, body: block): boolean {\n  \"$body\"\n}\n";

const WITH_OPTIONS: &str =
    "function it(name: string, ...options: string[], body: block): boolean {\n  \"$body\"\n}\n";

#[test]
fn a_call_with_a_block_has_no_error() {
    assert_eq!(
        messages(&format!("{IT}it first do\n  echo x\ndone\n")),
        Vec::<String>::new()
    );
}

#[test]
fn a_call_without_a_block_is_an_error_at_its_name() {
    assert_eq!(
        messages(&format!("{IT}it first\n")),
        ["main.lsh:4:1: error: the call of `it` has no block; add `do … done`"]
    );
}

#[test]
fn a_call_without_a_block_after_a_rest_parameter_is_an_error() {
    assert_eq!(
        messages(&format!("{WITH_OPTIONS}it first\n")),
        ["main.lsh:4:1: error: the call of `it` has no block; add `do … done`"]
    );
}

#[test]
fn a_call_with_options_and_a_block_has_no_error() {
    assert_eq!(
        messages(&format!(
            "{WITH_OPTIONS}it first --timeout 2s {{ echo x }}\n"
        )),
        Vec::<String>::new()
    );
}

#[test]
fn a_call_that_passes_a_variable_at_the_block_has_no_error() {
    assert_eq!(
        messages(&format!("{IT}hook=x\nit first \"$hook\"\n")),
        Vec::<String>::new()
    );
}
