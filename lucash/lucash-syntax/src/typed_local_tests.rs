use crate::translate;

const LOCATION: &str = "\"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"";

#[test]
fn a_typed_local_assigns_the_value_and_attaches_the_type() {
    assert_eq!(
        translate("  local count: number = 0\n"),
        format!("  local count=0; __lucash_type local count 'number' {LOCATION}\n")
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
