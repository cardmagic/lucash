use crate::{blocks::Closing, translate, translated::Translated};

const LOCATION: &str = "\"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"";

#[test]
fn a_typed_local_assigns_the_value_and_attaches_the_type() {
    assert_eq!(
        translate("  local count: number = 0\n"),
        format!("  __lucash_value_count=0 __lucash_type local count 'number' {LOCATION} value\n")
    );
}

#[test]
fn a_typed_declaration_without_a_value_declares_the_name() {
    assert_eq!(
        translate("declare name: string\n"),
        format!("declare name; __lucash_type declare name 'string' {LOCATION}\n")
    );
}

#[test]
fn a_typed_readonly_keeps_the_bash_text_of_its_value() {
    assert_eq!(
        translate("readonly limit: number = $(wc -l < hosts)\n"),
        format!(
            "readonly limit=$(wc -l < hosts); __lucash_type readonly limit 'number' {LOCATION}\n"
        )
    );
}

#[test]
fn a_typed_local_with_a_generic_type_quotes_the_type() {
    assert_eq!(
        translate("local ports: Record<string, number>\n"),
        format!("local ports; __lucash_type local ports 'Record<string, number>' {LOCATION}\n")
    );
}

#[test]
fn bash_forms_of_local_and_declare_stay_bash() {
    for source in [
        "local count=0\n",
        "local count\n",
        "declare -A ports\n",
        "declare -i count=1\n",
        "readonly limit=10\n",
        "local count: \n",
        "local 1count: number = 0\n",
    ] {
        assert_eq!(translate(source), source, "{source}");
    }
}

#[test]
fn a_typed_local_after_the_brace_of_a_one_line_function_attaches_its_type() {
    assert_eq!(
        translate("count() { local n: number = 1; n=abc; echo \"n=$n\"; }\n"),
        format!(
            "count() {{ __lucash_value_n=1 __lucash_type local n 'number' {LOCATION} value; n=abc; echo \"n=$n\"; }}\n"
        )
    );
}

#[test]
fn typed_declarations_after_then_do_and_a_semicolon_attach_their_types() {
    assert_eq!(
        translate("if true; then declare d: string = x; fi\n"),
        format!(
            "if true; then __lucash_value_d=x __lucash_type declare d 'string' {LOCATION} value; fi\n"
        )
    );
    assert_eq!(
        translate("for i in 1; do typeset t: number = 2; done\n"),
        format!(
            "for i in 1; do __lucash_value_t=2 __lucash_type typeset t 'number' {LOCATION} value; done\n"
        )
    );
    assert_eq!(
        translate("echo start; readonly r: number = 3\n"),
        format!("echo start; readonly r=3; __lucash_type readonly r 'number' {LOCATION}\n")
    );
}

#[test]
fn a_typed_local_at_the_start_of_a_line_ends_at_its_separator() {
    assert_eq!(
        translate("local a: number = 1; local b: string = \"x; y\"\n"),
        format!(
            "__lucash_value_a=1 __lucash_type local a 'number' {LOCATION} value; __lucash_value_b=\"x; y\" __lucash_type local b 'string' {LOCATION} value\n"
        )
    );
}

#[test]
fn a_typed_local_in_quotes_or_as_an_argument_stays_bash() {
    for source in [
        "echo \"x; local n: number = 1\"\n",
        "echo local n: number = 1\n",
        "f() { echo 'local n: number = 1'; }\n",
        "# local n: number = 1\n",
    ] {
        assert_eq!(translate(source), source, "{source}");
    }
}

#[test]
fn a_type_with_operator_characters_after_a_separator_stays_whole() {
    assert_eq!(
        translate("f() { local id: string | number = 7; local m: Record<string, number>; }\n"),
        format!(
            "f() {{ __lucash_value_id=7 __lucash_type local id 'string | number' {LOCATION} value; local m; __lucash_type local m 'Record<string, number>' {LOCATION}; }}\n"
        )
    );
}

#[test]
fn a_comment_after_a_typed_local_stays_after_the_type() {
    assert_eq!(
        translate("local count: number = 1 # hosts\n"),
        format!(
            "__lucash_value_count=1 __lucash_type local count 'number' {LOCATION} value # hosts\n"
        )
    );
}

#[test]
fn a_typed_local_before_the_brace_of_a_block_keeps_the_place_of_the_brace() {
    let bash = String::from("local n: number = 1; while true; do {");
    let brace = bash.len() - 1;

    let translated = Translated {
        bash,
        block: Some((brace, Closing::Done)),
    }
    .with_typed_locals();

    let offset = translated.block.map(|(offset, _closing)| offset).unwrap();
    assert_eq!(translated.bash.get(offset..), Some("{"));
}

#[test]
fn a_semicolon_in_an_object_type_does_not_end_a_typed_declaration_after_a_brace() {
    let line = "f() { declare server: { host: string; port?: number } = '{}'; echo ok; }\n";

    assert_eq!(
        crate::translate(line),
        "f() { __lucash_value_server='{}' __lucash_type declare server '{ host: string; port?: number }' \"${BASH_SOURCE[0]:-$0}\" \"$LINENO\" value; echo ok; }\n"
    );
}

#[test]
fn a_typed_local_with_an_array_value_in_parentheses_stays_a_bash_declaration() {
    assert_eq!(
        translate("local names: string[] = (a \"b c\")\n"),
        format!("local names=(a \"b c\"); __lucash_type local names 'string[]' {LOCATION}\n")
    );
}

#[test]
fn a_typed_local_with_a_value_of_several_words_stays_a_bash_declaration() {
    assert_eq!(
        translate("local greeting: string = hello world\n"),
        format!("local greeting=hello world; __lucash_type local greeting 'string' {LOCATION}\n")
    );
}

#[test]
fn a_typed_local_with_a_quoted_value_of_several_words_checks_the_value_first() {
    assert_eq!(
        translate("local greeting: string = \"hello world\"\n"),
        format!(
            "__lucash_value_greeting=\"hello world\" __lucash_type local greeting 'string' {LOCATION} value\n"
        )
    );
}
