use std::collections::BTreeMap;

use brush_core::{
    ShellValue,
    builtins::{Invocation, ParseArgs},
};

use crate::{condition::Condition, evaluate::Names, tags::read as typed_read, value::Value};

struct Replicas;

impl Names for Replicas {
    fn value_of(&self, name: &str) -> Option<Value> {
        (name == "replicas").then(|| Value::Number(String::from("3")))
    }
}

fn condition(expression: &str) -> Condition {
    let invocation = Invocation::new("__lucash_condition", [expression, "deploy.lsh", "4"]);
    Condition::parse(invocation).unwrap()
}

#[test]
fn a_true_comparison_is_a_true_condition() {
    assert_eq!(condition("replicas > 2").value(&Replicas), Ok(true));
}

#[test]
fn a_false_comparison_is_a_false_condition() {
    assert_eq!(condition("replicas == 2").value(&Replicas), Ok(false));
}

#[test]
fn a_value_that_is_not_a_boolean_is_an_error() {
    assert_eq!(
        condition("replicas").value(&Replicas),
        Err(String::from(
            "the condition `replicas` gives a number, not a boolean"
        ))
    );
}

#[test]
fn a_condition_that_does_not_parse_is_an_error() {
    assert_eq!(
        condition("replicas >").value(&Replicas),
        Err(String::from(
            "cannot read the condition `replicas >`: the expression ends too early"
        ))
    );
}

#[test]
fn a_name_that_is_not_set_is_an_error() {
    assert_eq!(
        condition("ready").value(&Replicas),
        Err(String::from(
            "cannot check the condition `ready`: `ready` is not declared"
        ))
    );
}

#[test]
fn an_invocation_without_three_arguments_is_a_usage_error() {
    let invocation = Invocation::new("__lucash_condition", ["ready"]);

    assert!(Condition::parse(invocation).is_err());
}

#[test]
fn a_variable_with_a_number_type_reads_as_a_number() {
    let value = ShellValue::String(String::from("3"));

    assert_eq!(
        typed_read(Some("replicas:number"), &value),
        Some(Value::Number(String::from("3")))
    );
}

#[test]
fn a_variable_with_a_boolean_type_reads_as_a_boolean() {
    let value = ShellValue::String(String::from("true"));

    assert_eq!(
        typed_read(Some("ready:boolean"), &value),
        Some(Value::Boolean(true))
    );
}

#[test]
fn a_variable_without_a_type_reads_as_text() {
    let value = ShellValue::String(String::from("3"));

    assert_eq!(
        typed_read(None, &value),
        Some(Value::Text(String::from("3")))
    );
}

#[test]
fn an_array_with_a_number_element_type_reads_as_numbers() {
    let value = ShellValue::IndexedArray(BTreeMap::from([(0, String::from("80"))]));

    assert_eq!(
        typed_read(Some("ports:number[]"), &value),
        Some(Value::Array(vec![Value::Number(String::from("80"))]))
    );
}
