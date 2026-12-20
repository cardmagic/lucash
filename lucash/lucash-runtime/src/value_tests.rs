use std::collections::BTreeMap;

use brush_core::ShellValue;

use crate::{
    evaluate::{Names, evaluate},
    inferred::infer,
    tags::{Tag, read},
    value::Value,
};

struct NoNames;

impl Names for NoNames {
    fn value_of(&self, _name: &str) -> Option<Value> {
        None
    }
}

fn parsed(expression: &str) -> Value {
    let expression = lucash_syntax::expression::parse(expression).unwrap();
    evaluate(&expression, &NoNames).unwrap()
}

fn indexed(texts: &[&str]) -> BTreeMap<u64, String> {
    (0..)
        .zip(texts.iter().map(|text| String::from(*text)))
        .collect()
}

#[test]
fn a_nested_array_goes_into_its_bash_element_as_json_text() {
    let shell_value = parsed("[[1, 2], { a: \"x\" }, null, 3]").to_shell_value();

    assert!(matches!(
        shell_value,
        ShellValue::IndexedArray(elements)
            if elements == indexed(&["[1,2]", "{\"a\":\"x\"}", "", "3"])
    ));
}

#[test]
fn a_nested_value_of_a_record_goes_into_its_bash_value_as_json_text() {
    let shell_value = parsed("{ ports: [80, 443] }").to_shell_value();
    let expected = BTreeMap::from([(String::from("ports"), String::from("[80,443]"))]);

    assert!(matches!(
        shell_value,
        ShellValue::AssociativeArray(entries) if entries == expected
    ));
}

#[test]
fn infer_names_the_type_of_a_value() {
    let inferred = |expression: &str| infer(&parsed(expression));

    assert_eq!(inferred("\"a\"").as_deref(), Some("string"));
    assert_eq!(inferred("1.5").as_deref(), Some("number"));
    assert_eq!(inferred("true").as_deref(), Some("boolean"));
    assert_eq!(inferred("null").as_deref(), Some("null"));
    assert_eq!(inferred("[[1], [2, 3]]").as_deref(), Some("number[][]"));
    assert_eq!(
        inferred("[1, \"a\", 2, null]").as_deref(),
        Some("(number | string | null)[]")
    );
    assert_eq!(
        inferred("{ a: [true] }").as_deref(),
        Some("Record<string, boolean[]>")
    );
    assert_eq!(
        inferred("{ host: \"web1\", \"the port\": 80 }").as_deref(),
        Some("{ host: string; \"the port\": number }")
    );
    assert_eq!(
        inferred("[{ a: 1 }]").as_deref(),
        Some("Record<string, number>[]")
    );
}

#[test]
fn infer_gives_no_type_for_an_empty_array_or_record() {
    assert_eq!(infer(&parsed("[]")), None);
    assert_eq!(infer(&parsed("{}")), None);
    assert_eq!(infer(&parsed("[[], [1]]")), None);
}

#[test]
fn a_tag_is_a_declared_type_or_an_inferred_type() {
    assert_eq!(
        Tag::parse("ports:number[]"),
        Some(Tag::Declared {
            name: "ports",
            type_text: "number[]"
        })
    );
    assert_eq!(
        Tag::parse("count=number"),
        Some(Tag::Inferred {
            name: "count",
            type_text: "number"
        })
    );
    assert_eq!(Tag::parse("count"), None);
    assert_eq!(Tag::inferred("count", "number"), "count=number");
}

#[test]
fn the_check_of_an_inferred_tag_allows_each_value() {
    let text = ShellValue::String(String::from("abc"));

    assert_eq!(crate::tags::check("count=number", &text), Ok(()));
    assert!(crate::tags::check("count:number", &text).is_err());
}

#[test]
fn read_restores_numbers_booleans_null_and_nested_values() {
    let shell = |expression: &str| parsed(expression).to_shell_value();

    assert_eq!(read(Some("total=number"), &shell("6")), Some(parsed("6")));
    assert_eq!(
        read(Some("flags=boolean[]"), &shell("[true, false]")),
        Some(parsed("[true, false]"))
    );
    assert_eq!(
        read(Some("nothing=null"), &shell("null")),
        Some(Value::Null)
    );
    assert_eq!(
        read(Some("matrix=number[][]"), &shell("[[1, 2], [3]]")),
        Some(parsed("[[1, 2], [3]]"))
    );
    assert_eq!(
        read(
            Some("ports:Record<string, number[]>"),
            &shell("{ web: [80] }")
        ),
        Some(parsed("{ web: [80] }"))
    );
}

#[test]
fn read_keeps_text_that_does_not_have_the_type_and_text_without_a_tag() {
    let text = ShellValue::String(String::from("abc"));

    assert_eq!(
        read(Some("count=number"), &text),
        Some(Value::Text(String::from("abc")))
    );
    assert_eq!(
        read(Some("nothing=null"), &text),
        Some(Value::Text(String::from("abc")))
    );
    assert_eq!(
        read(None, &ShellValue::String(String::from("7"))),
        Some(Value::Text(String::from("7")))
    );
}

#[test]
fn json_text_gives_the_json_of_a_variable_or_of_one_element() {
    use crate::boundary::json_text;
    let ports = parsed("{ web: [80, 443] }").to_shell_value();
    let hosts = parsed("[\"a\", \"b\"]").to_shell_value();
    let word = ShellValue::String(String::from("x"));

    assert_eq!(
        json_text(Some("ports=Record<string, number[]>"), Some(&ports), None),
        "{\"web\":[80,443]}"
    );
    assert_eq!(
        json_text(
            Some("ports=Record<string, number[]>"),
            Some(&ports),
            Some("web")
        ),
        "[80,443]"
    );
    assert_eq!(json_text(None, Some(&hosts), Some("1")), "\"b\"");
    assert_eq!(json_text(None, Some(&hosts), Some("9")), "null");
    assert_eq!(json_text(None, Some(&word), Some("0")), "\"x\"");
    assert_eq!(json_text(None, Some(&word), Some("1")), "null");
    assert_eq!(json_text(None, None, None), "null");
}
