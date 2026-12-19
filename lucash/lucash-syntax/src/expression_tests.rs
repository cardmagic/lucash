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

#[test]
fn a_record_with_bare_keys_and_numbers_parses_to_a_record() {
    assert_eq!(
        parse("{ web1: 8080, db1: 5432 }"),
        Ok(Expression::Record(vec![
            (
                String::from("web1"),
                Expression::Number(String::from("8080"))
            ),
            (
                String::from("db1"),
                Expression::Number(String::from("5432"))
            ),
        ]))
    );
}

#[test]
fn a_record_without_a_colon_after_a_key_is_an_error() {
    assert!(parse("{ web1 8080 }").is_err());
}

#[test]
fn a_method_call_with_an_arrow_function_parses_to_a_call_tree() {
    let starts_with_web = Expression::Call {
        receiver: Box::new(Expression::Name(String::from("h"))),
        method: String::from("startsWith"),
        arguments: vec![Expression::Text(String::from("web"))],
    };

    assert_eq!(
        parse("hosts.filter(h => h.startsWith(\"web\"))"),
        Ok(Expression::Call {
            receiver: Box::new(Expression::Name(String::from("hosts"))),
            method: String::from("filter"),
            arguments: vec![Expression::Arrow {
                parameter: String::from("h"),
                body: Box::new(starts_with_web),
            }],
        })
    );
}

#[test]
fn null_parses_to_the_null_literal() {
    assert_eq!(parse("null"), Ok(Expression::Null));
}
