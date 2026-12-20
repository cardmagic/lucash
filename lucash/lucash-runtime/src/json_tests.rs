use crate::{
    evaluate::{Names, evaluate},
    json,
    value::Value,
};

struct NoNames;

impl Names for NoNames {
    fn value_of(&self, _name: &str) -> Option<Value> {
        None
    }
}

fn nested() -> Value {
    Value::Array(vec![
        Value::Number(String::from("1")),
        Value::Text(String::from("a\"b\n")),
        Value::Boolean(true),
        Value::Null,
        Value::Record(vec![(
            String::from("ports"),
            Value::Array(vec![Value::Number(String::from("2.5"))]),
        )]),
    ])
}

#[test]
fn null_evaluates_to_the_null_value() {
    let expression = lucash_syntax::expression::parse("null").unwrap();
    assert_eq!(evaluate(&expression, &NoNames), Ok(Value::Null));
}

#[test]
fn null_gives_empty_text_and_an_empty_bash_array() {
    assert_eq!(Value::Null.word_text(), "");
    assert_eq!(Value::Null.kind(), "null");
    assert!(matches!(
        Value::Null.to_shell_value(),
        Ok(brush_core::ShellValue::IndexedArray(elements)) if elements.is_empty()
    ));
}

#[test]
fn json_text_becomes_a_value_with_the_same_shape() {
    assert_eq!(
        json::parse(r#"[1, "a\"b\n", true, null, {"ports": [2.5]}]"#),
        Ok(nested())
    );
}

#[test]
fn a_value_becomes_json_text() {
    assert_eq!(
        json::text(&nested()),
        r#"[1,"a\"b\n",true,null,{"ports":[2.5]}]"#
    );
}

#[test]
fn json_text_escapes_control_characters() {
    assert_eq!(
        json::text(&Value::Text(String::from("tab\there\u{1}"))),
        r#""tab\there\u0001""#
    );
}

#[test]
fn text_that_is_not_json_is_an_error() {
    assert!(json::parse("[1,").is_err());
}

#[test]
fn a_number_that_is_not_a_json_number_becomes_a_json_string() {
    assert_eq!(json::text(&Value::Number(String::from("007"))), "\"007\"");
    assert_eq!(json::text(&Value::Number(String::from("+5"))), "\"+5\"");
    assert_eq!(json::text(&Value::Number(String::from("-2.5"))), "-2.5");
    assert_eq!(json::text(&Value::Number(String::from("0.5"))), "0.5");
    assert_eq!(json::text(&Value::Number(String::from("1e3"))), "1e3");
    assert_eq!(json::text(&Value::Number(String::from("1."))), "\"1.\"");
}

#[test]
fn the_json_builtin_needs_one_name() {
    use brush_core::builtins::{Invocation, ParseArgs};

    let invocation = Invocation::new("__lucash_json", ["a", "b"]);

    assert!(crate::json_builtin::Json::parse(invocation).is_err());
}
