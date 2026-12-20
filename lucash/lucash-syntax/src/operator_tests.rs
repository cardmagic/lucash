use crate::{
    expression::{Expression, parse},
    operators::Operator,
};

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

fn binary(operator: Operator, left: Expression, right: Expression) -> Expression {
    Expression::Binary {
        operator,
        left: boxed(left),
        right: boxed(right),
    }
}

fn number(text: &str) -> Expression {
    Expression::Number(String::from(text))
}

#[test]
fn each_comparison_operator_parses_to_its_operator() {
    let operators = [
        ("==", Operator::Equal),
        ("!=", Operator::NotEqual),
        ("<", Operator::Less),
        ("<=", Operator::LessOrEqual),
        (">", Operator::Greater),
        (">=", Operator::GreaterOrEqual),
    ];
    for (symbol, operator) in operators {
        assert_eq!(
            parse(&format!("count {symbol} 1")),
            Ok(binary(operator, name("count"), number("1"))),
            "{symbol}"
        );
    }
}

#[test]
fn and_comes_before_or() {
    assert_eq!(
        parse("a && b || c"),
        Ok(binary(
            Operator::Or,
            binary(Operator::And, name("a"), name("b")),
            name("c")
        ))
    );
    assert_eq!(
        parse("a || b && c"),
        Ok(binary(
            Operator::Or,
            name("a"),
            binary(Operator::And, name("b"), name("c"))
        ))
    );
}

#[test]
fn a_comparison_comes_before_and() {
    assert_eq!(
        parse("low <= count && count < 20"),
        Ok(binary(
            Operator::And,
            binary(Operator::LessOrEqual, name("low"), name("count")),
            binary(Operator::Less, name("count"), number("20"))
        ))
    );
}

#[test]
fn not_comes_before_a_comparison() {
    assert_eq!(
        parse("!ready == done"),
        Ok(binary(
            Operator::Equal,
            Expression::Not(boxed(name("ready"))),
            name("done")
        ))
    );
}

#[test]
fn parentheses_change_the_order() {
    assert_eq!(
        parse("(a || b) && c"),
        Ok(binary(
            Operator::And,
            binary(Operator::Or, name("a"), name("b")),
            name("c")
        ))
    );
}

#[test]
fn a_comparison_of_a_comparison_is_an_error() {
    assert_eq!(
        parse("1 < count < 20").unwrap_err().to_string(),
        "a comparison cannot be the operand of a second comparison: use parentheses"
    );
}

#[test]
fn one_equals_sign_is_an_error() {
    assert_eq!(
        parse("count = 1").unwrap_err().to_string(),
        "unexpected `=` in expression"
    );
}

#[test]
fn an_arrow_function_body_can_hold_a_comparison() {
    assert_eq!(
        parse("n => n > 1"),
        Ok(Expression::Arrow {
            parameters: vec![String::from("n")],
            body: boxed(binary(Operator::Greater, name("n"), number("1"))),
        })
    );
}

#[test]
fn typeof_binds_before_a_comparison_and_a_name_can_start_with_typeof() {
    assert_eq!(
        parse("typeof value == \"number\""),
        Ok(binary(
            Operator::Equal,
            Expression::TypeOf(boxed(name("value"))),
            Expression::Text(String::from("number"))
        ))
    );
    assert_eq!(
        parse("typeof(value).length"),
        Ok(Expression::TypeOf(boxed(Expression::Member {
            object: boxed(name("value")),
            key: String::from("length"),
        })))
    );
    assert_eq!(parse("typeofs"), Ok(name("typeofs")));
    assert_eq!(
        parse("typeof").unwrap_err().to_string(),
        "the expression ends too early"
    );
}
