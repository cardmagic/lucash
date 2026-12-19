use brush_core::builtins::{Invocation, ParseArgs};

use crate::{check_argument::CheckArgument, value_types::is_number};

#[test]
fn a_decimal_integer_is_a_number() {
    assert!(is_number("8080"));
    assert!(is_number("-3"));
}

#[test]
fn a_decimal_fraction_is_a_number() {
    assert!(is_number("2.5"));
}

#[test]
fn a_word_is_not_a_number() {
    assert!(!is_number("http"));
}

#[test]
fn text_with_two_decimal_points_is_not_a_number() {
    assert!(!is_number("1.2.3"));
}

#[test]
fn empty_text_is_not_a_number() {
    assert!(!is_number(""));
}

#[test]
fn the_message_names_the_file_line_argument_function_and_value() {
    let invocation = Invocation::new(
        "__lucash_check_argument",
        ["check", "2", "number", "http", "check-hosts", "6"],
    );
    let check = CheckArgument::parse(invocation).unwrap();

    assert_eq!(
        check.message(),
        "check-hosts:6: error: argument 2 of `check` must be a number, but \"http\" is not a number"
    );
}

#[test]
fn an_invocation_without_six_arguments_is_a_usage_error() {
    let invocation = Invocation::new("__lucash_check_argument", ["check", "2"]);

    assert!(CheckArgument::parse(invocation).is_err());
}

#[test]
fn an_array_of_text_becomes_an_indexed_bash_array() {
    let expression = lucash_syntax::expression::parse("[\"web1\", \"web2\"]").unwrap();

    let value = crate::evaluate::evaluate(&expression);

    let expected =
        std::collections::BTreeMap::from([(0, String::from("web1")), (1, String::from("web2"))]);
    assert!(matches!(
        value.to_shell_value(),
        brush_core::ShellValue::IndexedArray(elements) if elements == expected
    ));
}

#[test]
fn a_record_becomes_an_associative_bash_array() {
    let expression = lucash_syntax::expression::parse("{ web1: 8080, db1: 5432 }").unwrap();

    let value = crate::evaluate::evaluate(&expression);

    let expected = std::collections::BTreeMap::from([
        (String::from("web1"), String::from("8080")),
        (String::from("db1"), String::from("5432")),
    ]);
    assert!(matches!(
        value.to_shell_value(),
        brush_core::ShellValue::AssociativeArray(entries) if entries == expected
    ));
}
