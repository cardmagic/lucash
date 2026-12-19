use crate::expression::{Expression, parse};

fn name(text: &str) -> Expression {
    Expression::Name(String::from(text))
}

fn boxed(expression: Expression) -> Box<Expression> {
    Box::new(expression)
}

#[test]
fn true_and_false_parse_to_booleans() {
    assert_eq!(parse("true"), Ok(Expression::Boolean(true)));
    assert_eq!(parse("false"), Ok(Expression::Boolean(false)));
}

#[test]
fn a_name_that_starts_with_true_is_a_name() {
    assert_eq!(
        parse("trueish"),
        Ok(Expression::Name(String::from("trueish")))
    );
}

#[test]
fn parentheses_group_an_expression() {
    assert_eq!(parse("( ready )"), Ok(name("ready")));
}

#[test]
fn an_unclosed_parenthesis_is_an_error() {
    assert_eq!(
        parse("(ready").unwrap_err().to_string(),
        "the expression ends too early"
    );
}

#[test]
fn not_applies_to_the_expression_after_it() {
    assert_eq!(parse("!ready"), Ok(Expression::Not(boxed(name("ready")))));
    assert_eq!(
        parse("! !ready"),
        Ok(Expression::Not(Box::new(Expression::Not(boxed(name(
            "ready"
        ))))))
    );
}

#[test]
fn not_applies_to_the_result_of_a_method_call() {
    assert_eq!(
        parse("!host.startsWith(\"web\")"),
        Ok(Expression::Not(Box::new(Expression::Call {
            receiver: boxed(name("host")),
            method: String::from("startsWith"),
            arguments: vec![Expression::Text(String::from("web"))],
        })))
    );
}

#[test]
fn not_without_an_operand_is_an_error() {
    assert_eq!(
        parse("!").unwrap_err().to_string(),
        "the expression ends too early"
    );
}
