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

fn error_of(expression: &str) -> String {
    let expression = lucash_syntax::expression::parse(expression).unwrap();
    evaluate(&expression, &NoNames).unwrap_err().to_string()
}

#[test]
fn a_method_that_the_value_does_not_have_is_an_error_that_names_the_kind() {
    assert_eq!(
        error_of("\"web1\".filter(h => h)"),
        "a string has no method `filter`"
    );
}

#[test]
fn filter_without_an_arrow_function_is_an_error() {
    assert_eq!(
        error_of("[\"web1\"].filter(\"web\")"),
        "`filter` needs one arrow function"
    );
}

#[test]
fn starts_with_with_a_number_is_an_error_that_names_the_kind() {
    assert_eq!(
        error_of("\"web1\".startsWith(1)"),
        "`startsWith` needs a string, but the argument is a number"
    );
}

#[test]
fn starts_with_without_one_argument_is_an_error() {
    assert_eq!(
        error_of("\"web1\".startsWith()"),
        "`startsWith` needs one argument"
    );
}

#[test]
fn an_arrow_function_outside_a_method_is_an_error() {
    assert_eq!(
        error_of("h => h"),
        "an arrow function can only be the argument of a method"
    );
}

#[test]
fn starts_with_returns_a_boolean_that_a_boolean_type_accepts() {
    let expression = lucash_syntax::expression::parse("\"web1\".startsWith(\"web\")").unwrap();
    let value = evaluate(&expression, &NoNames).unwrap();

    assert_eq!(value, Value::Boolean(true));
    assert_eq!(value.kind(), "a boolean");
    let boolean = lucash_syntax::types::parse("boolean").unwrap();
    assert!(crate::type_check::accepts(&boolean, &value));
}

#[test]
fn an_associative_bash_array_becomes_a_record_of_text() {
    let shell_value =
        brush_core::ShellValue::AssociativeArray(std::collections::BTreeMap::from([(
            String::from("web1"),
            String::from("8080"),
        )]));

    assert_eq!(
        Value::from_shell_value(&shell_value),
        Some(Value::Record(vec![(
            String::from("web1"),
            Value::Text(String::from("8080"))
        )]))
    );
}

#[test]
fn an_unset_bash_value_has_no_lucash_value() {
    let unset = brush_core::ShellValue::Unset(brush_core::variables::ShellValueUnsetType::Untyped);

    assert_eq!(Value::from_shell_value(&unset), None);
}

struct HostsAndPrefix;

impl Names for HostsAndPrefix {
    fn value_of(&self, name: &str) -> Option<Value> {
        let text = |host: &str| Value::Text(String::from(host));
        match name {
            "hosts" => Some(Value::Array(vec![text("web1"), text("db1")])),
            "prefix" => Some(text("db")),
            _ => None,
        }
    }
}

#[test]
fn an_arrow_function_sees_the_names_outside_its_parameter() {
    let expression =
        lucash_syntax::expression::parse("hosts.filter(h => h.startsWith(prefix))").unwrap();

    assert_eq!(
        evaluate(&expression, &HostsAndPrefix).unwrap(),
        Value::Array(vec![Value::Text(String::from("db1"))])
    );
}

#[test]
fn a_nested_array_cannot_become_a_bash_value_yet() {
    let nested = Value::Array(vec![Value::Array(vec![Value::Text(String::from("a"))])]);

    assert_eq!(
        nested.to_shell_value().unwrap_err(),
        "nested arrays and records are not supported yet"
    );
}

#[test]
fn a_bash_string_becomes_text() {
    let shell_value = brush_core::ShellValue::String(String::from("web1"));

    assert_eq!(
        Value::from_shell_value(&shell_value),
        Some(Value::Text(String::from("web1")))
    );
}

#[test]
fn each_builtin_describes_itself_for_help() {
    use brush_core::builtins::{ContentOptions, ContentType, ParseArgs};

    let options = ContentOptions::default();
    let declare = crate::declare::Declare::content(
        "__lucash_declare",
        ContentType::ShortDescription,
        &options,
    );
    let check = crate::check_argument::CheckArgument::content(
        "__lucash_check_argument",
        ContentType::ShortDescription,
        &options,
    );

    assert!(declare.unwrap().starts_with("__lucash_declare: "));
    assert!(check.unwrap().starts_with("__lucash_check_argument: "));
}

#[test]
fn an_arrow_function_gets_the_element_and_its_index() {
    let expression =
        lucash_syntax::expression::parse("[\"a\", \"b\", \"c\"].filter((x, i) => i > 0)").unwrap();

    assert_eq!(
        evaluate(&expression, &NoNames),
        Ok(Value::Array(vec![
            Value::Text(String::from("b")),
            Value::Text(String::from("c"))
        ]))
    );
}

#[test]
fn an_arrow_function_with_too_many_parameters_is_an_error() {
    assert_eq!(
        error_of("[1].filter((a, b, c) => true)"),
        "the function of `filter` takes at most 2 parameters, but it has 3"
    );
}
