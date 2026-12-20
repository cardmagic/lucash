use crate::{
    evaluate::{Names, evaluate},
    value::Value,
};

struct NoNames;

impl Names for NoNames {
    fn value_of(&self, _name: &str) -> Option<Value> {
        None
    }
}

fn value_of(expression: &str) -> Result<Value, String> {
    let expression =
        lucash_syntax::expression::parse(expression).map_err(|error| error.to_string())?;
    evaluate(&expression, &NoNames).map_err(|error| error.to_string())
}

fn text(value: &str) -> Value {
    Value::Text(String::from(value))
}

fn number(value: &str) -> Value {
    Value::Number(String::from(value))
}

fn error(message: &str) -> Result<Value, String> {
    Err(String::from(message))
}

#[test]
fn a_member_of_a_record_gives_its_value_or_null() {
    assert_eq!(value_of("{ host: \"web1\" }.host"), Ok(text("web1")));
    assert_eq!(value_of("{ host: \"web1\" }[\"host\"]"), Ok(text("web1")));
    assert_eq!(value_of("{ host: \"web1\" }.port"), Ok(Value::Null));
}

#[test]
fn an_index_of_an_array_gives_its_element_or_null() {
    assert_eq!(value_of("[\"a\", \"b\"][1]"), Ok(text("b")));
    assert_eq!(value_of("[\"a\", \"b\"][2]"), Ok(Value::Null));
    assert_eq!(value_of("[\"a\", \"b\"][-1]"), Ok(Value::Null));
    assert_eq!(value_of("[[1, 2], [3]][0][1]"), Ok(number("2")));
}

#[test]
fn an_index_of_a_string_gives_its_character() {
    assert_eq!(value_of("\"héllo\"[1]"), Ok(text("é")));
    assert_eq!(value_of("\"ab\"[5]"), Ok(Value::Null));
}

#[test]
fn length_is_a_property_of_arrays_and_strings() {
    assert_eq!(value_of("[1, 2, 3].length"), Ok(number("3")));
    assert_eq!(value_of("\"héllo\".length"), Ok(number("5")));
    assert_eq!(value_of("{ length: 7 }.length"), Ok(number("7")));
    assert_eq!(
        value_of("[1].length()"),
        error("`length` is a property: use `.length` without parentheses")
    );
}

#[test]
fn question_dot_gives_null_for_the_whole_chain_after_null() {
    assert_eq!(value_of("null?.host"), Ok(Value::Null));
    assert_eq!(value_of("null?.host.name.length"), Ok(Value::Null));
    assert_eq!(value_of("null?.[0]"), Ok(Value::Null));
    assert_eq!(value_of("null?.trim()"), Ok(Value::Null));
    assert_eq!(value_of("{ a: { b: 1 } }?.a?.b"), Ok(number("1")));
}

#[test]
fn an_access_without_question_dot_on_null_is_an_error() {
    assert_eq!(
        value_of("null.host"),
        error("null has no property `host`: use `?.`")
    );
    assert_eq!(
        value_of("null[0]"),
        error("null has no elements: use `?.[`")
    );
}

#[test]
fn an_access_that_the_value_does_not_have_is_an_error_that_names_the_kind() {
    assert_eq!(
        value_of("[1].host"),
        error("an array has no property `host`")
    );
    assert_eq!(value_of("1[0]"), error("a number has no elements"));
    assert_eq!(
        value_of("[1][\"0\"]"),
        error("the index of an array must be a number, but the value is a string")
    );
    assert_eq!(
        value_of("[1][0.5]"),
        error("the index of an array must be a whole number, but it is 0.5")
    );
    assert_eq!(
        value_of("{ a: 1 }[0]"),
        error("the key of a record must be a string, but the value is a number")
    );
}
