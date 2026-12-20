use brush_core::builtins::{Invocation, ParseArgs};

use lucash_syntax::types::is_number;

use crate::check_argument::CheckArgument;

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
fn the_message_names_the_argument_the_function_and_the_value() {
    let invocation = Invocation::new(
        "__lucash_check_argument",
        ["check", "2", "port", "number", "check-hosts", "6"],
    );
    let check = CheckArgument::parse(invocation).unwrap();

    assert_eq!(
        check.message(&type_of("number"), "http"),
        "argument 2 of `check` must be a number, but \"http\" is not a number"
    );
}

#[test]
fn the_message_for_json_text_names_the_part_that_does_not_convert() {
    let invocation = Invocation::new(
        "__lucash_check_argument",
        ["deploy", "1", "hosts", "string[]", "deploy.lsh", "4"],
    );
    let check = CheckArgument::parse(invocation).unwrap();

    assert_eq!(
        check.message(&type_of("string[]"), "[\"web1\", 2]"),
        "argument 1 of `deploy` must be a string[], but an element is a number"
    );
}

#[test]
fn the_message_of_a_block_argument_says_that_it_names_no_function() {
    let invocation = Invocation::new(
        "__lucash_check_argument",
        ["run-block", "1", "body", "block", "main.lsh", "4"],
    );
    let check = CheckArgument::parse(invocation).unwrap();

    assert_eq!(
        check.message(&type_of("block"), "nothing"),
        "argument 1 of `run-block` must be a block, but \"nothing\" names no function"
    );
}

#[test]
fn the_message_of_an_empty_block_argument_asks_for_a_block() {
    let invocation = Invocation::new(
        "__lucash_check_argument",
        ["it", "2", "body", "block", "main.lsh", "4"],
    );
    let check = CheckArgument::parse(invocation).unwrap();

    assert_eq!(
        check.message(&type_of("block"), ""),
        "`it` needs a block: add `do … done`"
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

    let value = crate::evaluate::evaluate(&expression, &NoNames).unwrap();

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

    let value = crate::evaluate::evaluate(&expression, &NoNames).unwrap();

    let expected = std::collections::BTreeMap::from([
        (String::from("web1"), String::from("8080")),
        (String::from("db1"), String::from("5432")),
    ]);
    assert!(matches!(
        value.to_shell_value(),
        brush_core::ShellValue::AssociativeArray(entries) if entries == expected
    ));
}

fn value_of(expression: &str) -> crate::value::Value {
    crate::evaluate::evaluate(
        &lucash_syntax::expression::parse(expression).unwrap(),
        &NoNames,
    )
    .unwrap()
}

fn type_of(text: &str) -> lucash_syntax::types::Type {
    lucash_syntax::types::parse(text).unwrap()
}

#[test]
fn a_number_type_accepts_a_number_and_rejects_text() {
    assert!(crate::type_check::accepts(
        &type_of("number"),
        &value_of("8080")
    ));
    assert!(!crate::type_check::accepts(
        &type_of("number"),
        &value_of("\"x\"")
    ));
}

#[test]
fn an_array_type_accepts_only_an_array_whose_elements_all_match() {
    let strings = type_of("string[]");

    assert!(crate::type_check::accepts(
        &strings,
        &value_of("[\"web1\", \"db1\"]")
    ));
    assert!(!crate::type_check::accepts(
        &strings,
        &value_of("[\"web1\", 1]")
    ));
    assert!(!crate::type_check::accepts(&strings, &value_of("\"web1\"")));
}

#[test]
fn a_record_type_accepts_only_a_record_whose_values_all_match() {
    let ports = type_of("Record<string, number>");

    assert!(crate::type_check::accepts(
        &ports,
        &value_of("{ web1: 8080 }")
    ));
    assert!(!crate::type_check::accepts(
        &ports,
        &value_of("{ web1: \"x\" }")
    ));
}

#[test]
fn the_kind_of_a_value_names_it_for_error_messages() {
    assert_eq!(value_of("\"x\"").kind(), "a string");
    assert_eq!(value_of("1").kind(), "a number");
    assert_eq!(value_of("[1]").kind(), "an array");
    assert_eq!(value_of("{ a: 1 }").kind(), "a record");
}

struct NoNames;

impl crate::evaluate::Names for NoNames {
    fn value_of(&self, _name: &str) -> Option<crate::value::Value> {
        None
    }
}

struct Hosts;

impl crate::evaluate::Names for Hosts {
    fn value_of(&self, name: &str) -> Option<crate::value::Value> {
        let text = |host: &str| crate::value::Value::Text(String::from(host));
        (name == "hosts")
            .then(|| crate::value::Value::Array(vec![text("web1"), text("web2"), text("db1")]))
    }
}

#[test]
fn filter_keeps_the_elements_for_which_the_function_returns_true() {
    let expression =
        lucash_syntax::expression::parse("hosts.filter(h => h.startsWith(\"web\"))").unwrap();

    let value = crate::evaluate::evaluate(&expression, &Hosts).unwrap();

    assert_eq!(value, value_of("[\"web1\", \"web2\"]"));
}

#[test]
fn an_undeclared_name_is_an_error_that_names_it() {
    let expression = lucash_syntax::expression::parse("servers").unwrap();

    let error = crate::evaluate::evaluate(&expression, &NoNames).unwrap_err();

    assert_eq!(error.to_string(), "`servers` is not declared");
}
