use crate::expression::{Expression, parse};

#[test]
fn an_array_of_strings_parses_to_an_array_of_text() {
    assert_eq!(
        parse("[\"web1\", \"web2\", \"db1\"]"),
        Ok(Expression::Array(vec![
            Expression::Text(String::from("web1")),
            Expression::Text(String::from("web2")),
            Expression::Text(String::from("db1")),
        ]))
    );
}

#[test]
fn an_unclosed_array_is_an_error() {
    assert!(parse("[\"web1\"").is_err());
}
