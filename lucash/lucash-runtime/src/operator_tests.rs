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

#[test]
fn true_and_false_evaluate_to_booleans() {
    assert_eq!(value_of("true"), Ok(Value::Boolean(true)));
    assert_eq!(value_of("false"), Ok(Value::Boolean(false)));
}

#[test]
fn not_gives_the_other_boolean() {
    assert_eq!(value_of("!true"), Ok(Value::Boolean(false)));
    assert_eq!(value_of("!(false)"), Ok(Value::Boolean(true)));
}

#[test]
fn not_of_a_value_that_is_not_a_boolean_is_an_error_that_names_the_kind() {
    assert_eq!(
        value_of("!\"web1\""),
        Err(String::from(
            "`!` needs a boolean, but the value is a string"
        ))
    );
}

#[test]
fn a_comparison_gives_a_boolean() {
    assert_eq!(value_of("1 < 2"), Ok(Value::Boolean(true)));
    assert_eq!(value_of("\"b\" > \"a\""), Ok(Value::Boolean(true)));
    assert_eq!(value_of("1 == \"1\""), Ok(Value::Boolean(false)));
}

#[test]
fn and_and_or_give_a_boolean() {
    assert_eq!(value_of("true && false"), Ok(Value::Boolean(false)));
    assert_eq!(value_of("false || true"), Ok(Value::Boolean(true)));
    assert_eq!(value_of("1 < 2 && 2 < 3"), Ok(Value::Boolean(true)));
}

#[test]
fn and_and_or_do_not_evaluate_a_right_side_that_cannot_change_the_value() {
    assert_eq!(value_of("false && missing"), Ok(Value::Boolean(false)));
    assert_eq!(value_of("true || missing"), Ok(Value::Boolean(true)));
}

#[test]
fn and_with_a_side_that_is_not_a_boolean_is_an_error_that_names_the_side() {
    assert_eq!(
        value_of("1 && true"),
        Err(String::from(
            "`&&` needs a boolean, but the left side is a number"
        ))
    );
    assert_eq!(
        value_of("false || \"web1\""),
        Err(String::from(
            "`||` needs a boolean, but the right side is a string"
        ))
    );
}

#[test]
fn a_comparison_of_an_array_is_an_error() {
    assert_eq!(
        value_of("[1] == [1]"),
        Err(String::from("`==` cannot compare an array"))
    );
}

#[test]
fn an_order_of_two_kinds_is_an_error() {
    assert_eq!(
        value_of("1 < \"web1\""),
        Err(String::from(
            "`<` compares two numbers or two strings, but the values are a number and a string"
        ))
    );
}

#[test]
fn null_is_equal_only_to_null() {
    assert_eq!(value_of("null == null"), Ok(Value::Boolean(true)));
    assert_eq!(value_of("null != \"\""), Ok(Value::Boolean(true)));
    assert_eq!(value_of("0 == null"), Ok(Value::Boolean(false)));
}

#[test]
fn null_has_no_order() {
    assert!(value_of("null < 1").is_err());
}
