use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn none() -> Vec<String> {
    Vec::new()
}

#[test]
fn a_name_of_a_union_type_is_not_assignable_to_one_member() {
    let source =
        "var v: string | number = 3\nconst s: string = v\nconst t: string | number | null = v\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:2:1: error: `s` must be a string, but the value is string | number"]
    );
}

#[test]
fn a_literal_value_is_checked_against_the_declared_type() {
    let source = "const port: number = \"80\"\nconst mode: \"fast\" | \"slow\" = \"fast\"\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:1:1: error: `port` must be a number, but the value is \"80\""]
    );
}

#[test]
fn a_record_literal_is_checked_against_an_object_type() {
    let source = "type Server = { host: string; port?: number }\nconst first: Server = { host: \"web1\" }\nconst second: Server = { port: 22 }\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:3:1: error: `second` must be a { host: string; port?: number }, but the value is a { port: number }"
        ]
    );
}

#[test]
fn an_array_literal_has_the_union_of_its_element_types() {
    let source = "const hosts: string[] = [\"web1\", 2]\nconst empty: number[] = []\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:1:1: error: `hosts` must be a string[], but the value is a (string | number)[]"
        ]
    );
}

#[test]
fn an_untyped_var_widens_a_literal_and_an_untyped_const_keeps_it() {
    let source = "var mode = \"fast\"\nconst kept = \"fast\"\nconst first: \"fast\" | \"slow\" = mode\nconst second: \"fast\" | \"slow\" = kept\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:3:1: error: `first` must be \"fast\" | \"slow\", but the value is a string"]
    );
}

#[test]
fn a_comparison_and_a_method_call_have_their_result_types() {
    let source = "const hosts: string[] = [\"web1\"]\nconst ok: boolean = 1 < 2\nconst text: string = 2 > 1\nconst web: string[] = hosts.filter(h => h.startsWith(\"w\"))\nconst flag: boolean = hosts.filter(h => true)\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:3:1: error: `text` must be a string, but the value is a boolean",
            "deploy.lsh:5:1: error: `flag` must be a boolean, but the value is a string[]"
        ]
    );
}

#[test]
fn unknown_needs_a_check_and_any_needs_none() {
    let source = "const raw: unknown = 3\nconst loose: any = 3\nconst first: number = raw\nconst second: string = loose\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:3:1: error: `first` must be a number, but the value is unknown"]
    );
}

#[test]
fn a_name_that_lsc_does_not_know_has_no_check() {
    assert_eq!(messages("const port: number = PORT\n"), none());
}

#[test]
fn a_method_result_and_a_widened_array_have_their_types() {
    let source = "const names: string[] = [\"a\", \"b\"]\nconst joined: string = names.join(\",\")\nvar flags = [true, false]\nconst first: boolean[] = flags\nconst count: number = names.join(\",\").split(\",\")\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:5:1: error: `count` must be a number, but the value is a string[]"]
    );
}

#[test]
fn a_text_with_an_expansion_converts_at_runtime_so_it_has_no_error() {
    let source = "text=8080\nconst port: number = \"$text\"\nconst hosts: string[] = \"$text\"\nconst word: number = \"web\"\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:4:1: error: `word` must be a number, but the value is \"web\""]
    );
}

#[test]
fn positional_expansions_convert_at_runtime_but_literal_dollars_do_not() {
    let source = r#"const first: number = "$1"
const age: number = "$2"
const tenth: number = "${10}"
const literal: number = '$2'
const escaped: number = "\$2"
"#;
    let errors = messages(source);
    assert_eq!(errors.len(), 2, "{errors:?}");
    assert!(errors[0].starts_with("deploy.lsh:4:1: error:"));
    assert!(errors[1].starts_with("deploy.lsh:5:1: error:"));
}
