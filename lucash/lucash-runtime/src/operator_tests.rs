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
