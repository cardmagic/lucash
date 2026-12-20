use std::collections::BTreeMap;

use crate::{
    translate,
    types::{Type, parse, resolve},
};

const LOCATION: &str = "\"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"";

#[test]
fn a_type_alias_line_calls_the_alias_builtin() {
    assert_eq!(
        translate("type Port = number\n"),
        format!("__lucash_type_alias Port 'number' {LOCATION}\n")
    );
    assert_eq!(
        translate("  type Stage = \"build\" | 'deploy'\n"),
        format!("  __lucash_type_alias Stage '\"build\" | '\\''deploy'\\''' {LOCATION}\n")
    );
}

#[test]
fn an_exported_type_alias_also_calls_the_export_builtin() {
    assert_eq!(
        translate("export type Port = number\n"),
        format!("__lucash_type_alias Port 'number' {LOCATION}; __lucash_export Port\n")
    );
}

#[test]
fn the_type_builtin_of_bash_stays_bash() {
    for line in [
        "type ls\n",
        "type -t cd\n",
        "type Port=number\n",
        "type a b = c\n",
        "type Port =\n",
        "type my-tool = x\n",
    ] {
        assert_eq!(translate(line), line);
    }
}

fn table(entries: &[(&str, &str)]) -> BTreeMap<String, Type> {
    entries
        .iter()
        .map(|(name, text)| ((*name).to_owned(), parse(text).unwrap()))
        .collect()
}

fn resolved(text: &str, aliases: &BTreeMap<String, Type>) -> Result<String, String> {
    let declared = parse(text).map_err(|error| error.to_string())?;
    resolve(&declared, &|name| aliases.get(name).cloned()).map(|resolved| resolved.to_string())
}

#[test]
fn resolve_puts_the_type_of_each_alias_in_its_place() {
    let aliases = table(&[("Port", "number"), ("Stage", "\"build\" | \"deploy\"")]);

    assert_eq!(
        resolved("{ port: Port; stages: Stage[] }", &aliases),
        Ok(String::from(
            "{ port: number; stages: (\"build\" | \"deploy\")[] }"
        ))
    );
    assert_eq!(
        resolved("Stage | null", &aliases),
        Ok(String::from("\"build\" | \"deploy\" | null"))
    );
}

#[test]
fn resolve_reports_a_name_without_an_alias() {
    assert_eq!(
        resolved("Record<string, Prot>", &table(&[("Port", "number")])),
        Err(String::from("unknown type `Prot`"))
    );
}

#[test]
fn aliases_lists_each_alias_line_with_its_line_and_its_export() {
    let source = "type Port = number\necho hi\n  export type Stage = \"a\" | \"b\"\ntype ls\n";

    assert_eq!(
        crate::type_alias::aliases(source),
        vec![
            crate::type_alias::AliasLine {
                name: String::from("Port"),
                type_text: String::from("number"),
                exported: false,
                line: 1,
            },
            crate::type_alias::AliasLine {
                name: String::from("Stage"),
                type_text: String::from("\"a\" | \"b\""),
                exported: true,
                line: 3,
            },
        ]
    );
}
