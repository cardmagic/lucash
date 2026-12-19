use crate::types::{Type, parse};

#[test]
fn a_primitive_type_name_parses_to_that_type() {
    assert_eq!(parse("string"), Ok(Type::String));
    assert_eq!(parse("number"), Ok(Type::Number));
    assert_eq!(parse("boolean"), Ok(Type::Boolean));
}

#[test]
fn brackets_after_a_type_make_an_array_type() {
    assert_eq!(parse("string[]"), Ok(Type::Array(Box::new(Type::String))));
}

#[test]
fn record_with_two_type_arguments_makes_a_record_type() {
    assert_eq!(
        parse("Record<string, number>"),
        Ok(Type::Record(Box::new(Type::String), Box::new(Type::Number)))
    );
}

#[test]
fn an_unknown_type_name_is_an_error() {
    assert!(parse("Host").is_err());
}
