use crate::expression::{Expression, parse};

fn arrow(parameters: &[&str], body: &str) -> Expression {
    Expression::Arrow {
        parameters: parameters.iter().map(|name| String::from(*name)).collect(),
        body: Box::new(parse(body).unwrap()),
    }
}

#[test]
fn an_arrow_function_can_have_zero_one_or_more_parameters() {
    assert_eq!(parse("x => x * 2"), Ok(arrow(&["x"], "x * 2")));
    assert_eq!(parse("(x) => x"), Ok(arrow(&["x"], "x")));
    assert_eq!(
        parse("(sum, n) => sum + n"),
        Ok(arrow(&["sum", "n"], "sum + n"))
    );
    assert_eq!(parse("( ) => 1"), Ok(arrow(&[], "1")));
}

#[test]
fn parentheses_without_an_arrow_stay_a_group() {
    assert_eq!(parse("(x)"), Ok(Expression::Name(String::from("x"))));
    assert!(parse("(a, b)").is_err());
    assert!(parse("()").is_err());
}

#[test]
fn an_arrow_function_is_an_argument_of_a_method() {
    assert_eq!(
        parse("xs.reduce((sum, n) => sum + n, 0)"),
        Ok(Expression::Call {
            receiver: Box::new(Expression::Name(String::from("xs"))),
            method: String::from("reduce"),
            arguments: vec![
                arrow(&["sum", "n"], "sum + n"),
                Expression::Number(String::from("0"))
            ],
        })
    );
}
