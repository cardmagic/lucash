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

fn number(text: &str) -> Value {
    Value::Number(String::from(text))
}

#[test]
fn arithmetic_on_numbers_gives_a_number() {
    assert_eq!(value_of("1 + 2 * 3"), Ok(number("7")));
    assert_eq!(value_of("(1 + 2) * 3"), Ok(number("9")));
    assert_eq!(value_of("7 / 2"), Ok(number("3.5")));
    assert_eq!(value_of("8 / 2 - 10 % 4"), Ok(number("2")));
}

#[test]
fn plus_joins_two_strings() {
    assert_eq!(
        value_of("\"web\" + \"1\""),
        Ok(Value::Text(String::from("web1")))
    );
}

#[test]
fn arithmetic_on_two_kinds_is_an_error_that_names_the_kinds() {
    assert_eq!(
        value_of("\"web\" + 1"),
        Err(String::from(
            "`+` adds two numbers or joins two strings, but the values are a string and a number"
        ))
    );
    assert_eq!(
        value_of("[1] - 1"),
        Err(String::from("`-` cannot calculate with an array"))
    );
}

#[test]
fn minus_before_a_value_negates_a_number() {
    assert_eq!(value_of("-(2 - 5)"), Ok(number("3")));
    assert_eq!(
        value_of("-\"web\""),
        Err(String::from(
            "`-` needs a number, but the value is a string"
        ))
    );
}

#[test]
fn division_by_zero_is_an_error() {
    assert_eq!(value_of("1 / 0"), Err(String::from("division by zero")));
}

fn text(value: &str) -> Value {
    Value::Text(String::from(value))
}

#[test]
fn coalesce_gives_the_left_value_unless_it_is_null() {
    assert_eq!(value_of("null ?? \"default\""), Ok(text("default")));
    assert_eq!(value_of("\"set\" ?? missing"), Ok(text("set")));
    assert_eq!(value_of("false ?? true"), Ok(Value::Boolean(false)));
}

#[test]
fn a_conditional_gives_the_value_that_its_condition_chooses() {
    assert_eq!(value_of("1 < 2 ? \"yes\" : missing"), Ok(text("yes")));
    assert_eq!(value_of("false ? missing : \"no\""), Ok(text("no")));
}

#[test]
fn a_conditional_needs_a_boolean_condition() {
    assert_eq!(
        value_of("1 ? \"yes\" : \"no\""),
        Err(String::from(
            "the condition of `?` needs a boolean, but the value is a number"
        ))
    );
}

#[test]
fn typeof_gives_the_kind_of_a_value_as_a_string() {
    let cases = [
        ("typeof \"a\"", "string"),
        ("typeof 1.5", "number"),
        ("typeof (1 < 2)", "boolean"),
        ("typeof null", "null"),
        ("typeof [1]", "object"),
        ("typeof { a: 1 }", "object"),
    ];
    for (expression, kind) in cases {
        assert_eq!(value_of(expression), Ok(text(kind)), "{expression}");
    }
    assert_eq!(value_of("typeof 1 == \"number\""), Ok(Value::Boolean(true)));
}
