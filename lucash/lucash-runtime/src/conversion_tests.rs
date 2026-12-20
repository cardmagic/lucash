use lucash_syntax::types::parse;

use crate::{
    conversion::{describe, from_shell, from_text},
    value::Value,
};

fn text(value: &str) -> Value {
    Value::Text(value.to_owned())
}

fn number(value: &str) -> Value {
    Value::Number(value.to_owned())
}

fn converted(type_text: &str, value: &str) -> Option<Value> {
    from_text(&parse(type_text).unwrap(), value)
}

fn shell(type_text: &str, value: &Value) -> Option<Value> {
    from_shell(&parse(type_text).unwrap(), value)
}

fn why(type_text: &str, value: &Value) -> String {
    describe(&parse(type_text).unwrap(), value)
}

#[test]
fn text_converts_to_the_value_of_the_member_that_takes_it() {
    assert_eq!(converted("number", "8080"), Some(number("8080")));
    assert_eq!(converted("boolean", "true"), Some(Value::Boolean(true)));
    assert_eq!(converted("string", "8080"), Some(text("8080")));
    assert_eq!(converted("number | null", "null"), Some(Value::Null));
    assert_eq!(converted("\"web1\" | 8080", "8080"), Some(number("8080")));
    assert_eq!(converted("number", "many"), None);
}

#[test]
fn json_text_converts_to_an_array_or_a_record_of_its_shape() {
    assert_eq!(
        converted("number[]", "[1, 2]"),
        Some(Value::Array(vec![number("1"), number("2")]))
    );
    assert_eq!(
        converted("{ host: string }", "{\"host\": \"web1\", \"zone\": 2}"),
        Some(Value::Record(vec![
            (String::from("host"), text("web1")),
            (String::from("zone"), number("2"))
        ]))
    );
    assert_eq!(converted("string[]", "[1]"), None);
    assert_eq!(converted("string[]", "web1"), None);
}

#[test]
fn each_element_of_a_bash_array_converts_as_text() {
    let ids = Value::Array(vec![text("1"), text("2")]);

    assert_eq!(
        shell("number[]", &ids),
        Some(Value::Array(vec![number("1"), number("2")]))
    );
    assert_eq!(shell("boolean[]", &ids), None);
}

#[test]
fn each_value_of_a_bash_associative_array_converts_to_its_field() {
    let server = Value::Record(vec![
        (String::from("host"), text("web1")),
        (String::from("port"), text("8080")),
    ]);

    assert_eq!(
        shell("{ host: string; port: number }", &server),
        Some(Value::Record(vec![
            (String::from("host"), text("web1")),
            (String::from("port"), number("8080"))
        ]))
    );
    assert_eq!(shell("{ host: string; port: boolean }", &server), None);
    assert!(shell("Record<string, string>", &server).is_some());
}

#[test]
fn an_empty_bash_array_is_null() {
    assert_eq!(shell("null", &Value::Array(Vec::new())), Some(Value::Null));
}

#[test]
fn a_value_of_a_lucash_expression_keeps_its_kind() {
    assert_eq!(shell("number", &number("3")), Some(number("3")));
    assert_eq!(shell("string", &number("3")), None);
}

#[test]
fn the_reason_for_a_text_that_does_not_convert_names_the_text() {
    assert_eq!(why("number", &text("many")), "\"many\" is not a number");
    assert_eq!(
        why("\"web1\" | \"db1\"", &text("web3")),
        "\"web3\" is not \"web1\" | \"db1\""
    );
    assert_eq!(why("number[]", &text("web1")), "\"web1\" is not JSON text");
    assert_eq!(
        why("number[]", &text("[1, \"x\"]")),
        "the element \"x\" is not a number"
    );
}

#[test]
fn the_reason_for_an_array_or_a_record_names_the_part_that_does_not_convert() {
    let ids = Value::Array(vec![text("1"), text("x")]);
    let server = Value::Record(vec![(String::from("host"), text("web1"))]);

    assert_eq!(why("number[]", &ids), "the element \"x\" is not a number");
    assert_eq!(
        why("{ host: string; port: number }", &server),
        "the field `port` is missing"
    );
    assert_eq!(
        why("{ host: number }", &server),
        "the field `host` is not a number"
    );
    assert_eq!(
        why("Record<\"db1\", string>", &server),
        "the key \"host\" is not \"db1\""
    );
    assert_eq!(
        why("number", &Value::Array(Vec::new())),
        "the value is an array"
    );
}

#[test]
fn a_number_with_space_around_it_converts_to_the_number_without_the_space() {
    assert_eq!(converted("number", "      42\n"), Some(number("42")));
    assert_eq!(converted("number | string", " 2.5 "), Some(number("2.5")));
    assert_eq!(converted("number", "4 2"), None);
}

#[test]
fn the_shell_form_of_a_padded_number_is_the_number_without_the_space() {
    assert_eq!(
        crate::conversion::shell_form(&text("  42"), &number("42"))
            .and_then(|form| Value::from_shell_value(&form)),
        Some(text("42"))
    );
    assert!(crate::conversion::shell_form(&text("42"), &number("42")).is_none());
}
