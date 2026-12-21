use brush_core::builtins::{Invocation, ParseArgs};

use crate::{contract::convert, ensure::Ensure, require::Require, value::Value};

fn text(value: &str) -> Value {
    Value::Text(value.to_owned())
}

#[test]
fn a_call_from_another_file_names_the_file_of_the_clause() {
    let invocation = Invocation::new(
        "__lucash_require",
        [
            "deploy",
            "3",
            "replicas >= 1",
            "lib/deploy.lsh",
            "main.lsh",
            "12",
            "replicas:number",
        ],
    );
    let require = Require::parse(invocation).unwrap();

    assert_eq!(
        require.broken(),
        "call of `deploy` breaks `requires replicas >= 1` (lib/deploy.lsh:3)"
    );
    assert_eq!(require.call_place().start(None), "main.lsh:12: ");
}

#[test]
fn require_without_its_call_words_is_a_usage_error() {
    let invocation = Invocation::new("__lucash_require", ["deploy", "3", "true"]);

    assert!(Require::parse(invocation).is_err());
}

#[test]
fn ensure_needs_the_separator_and_pairs_of_a_line_and_a_clause() {
    let without_separator = Invocation::new(
        "__lucash_ensure",
        ["probe", "boolean", "probe.lsh", "2", "result"],
    );
    let odd_words = Invocation::new(
        "__lucash_ensure",
        ["probe", "boolean", "probe.lsh", "--", "2"],
    );
    let good = Invocation::new(
        "__lucash_ensure",
        [
            "probe",
            "boolean",
            "probe.lsh",
            "host:string",
            "--",
            "2",
            "result",
        ],
    );

    assert!(Ensure::parse(without_separator).is_err());
    assert!(Ensure::parse(odd_words).is_err());
    assert!(Ensure::parse(good).is_ok());
}

#[test]
fn convert_gives_a_number_or_a_boolean_for_text_of_that_type() {
    assert_eq!(
        convert("number", text("20")),
        Value::Number(String::from("20"))
    );
    assert_eq!(convert("boolean", text("true")), Value::Boolean(true));
    assert_eq!(convert("boolean", text("false")), Value::Boolean(false));
}

#[test]
fn convert_keeps_text_that_does_not_match_the_type() {
    assert_eq!(convert("number", text("web1")), text("web1"));
    assert_eq!(convert("boolean", text("yes")), text("yes"));
    assert_eq!(convert("string", text("20")), text("20"));
}

#[test]
fn convert_keeps_a_value_of_a_type_that_lucash_does_not_know() {
    assert_eq!(convert("any", text("20")), text("20"));
}

#[test]
fn convert_converts_each_element_of_an_array_and_each_value_of_a_record() {
    assert_eq!(
        convert("number[]", Value::Array(vec![text("1"), text("2")])),
        Value::Array(vec![
            Value::Number(String::from("1")),
            Value::Number(String::from("2"))
        ])
    );
    assert_eq!(
        convert(
            "Record<string, number>",
            Value::Record(vec![(String::from("web1"), text("8080"))])
        ),
        Value::Record(vec![(
            String::from("web1"),
            Value::Number(String::from("8080"))
        )])
    );
}

#[test]
fn run_body_needs_a_function_name() {
    let invocation = Invocation::new("__lucash_run_body", Vec::<String>::new());

    assert!(crate::run_body::RunBody::parse(invocation).is_err());
}

#[test]
fn result_is_the_output_without_its_last_newlines_as_the_return_type() {
    use crate::{contract::ClauseNames, evaluate::Names as _};

    let names = ClauseNames::default().with_outcome("0", "number", Some("443\n\n"));
    let text = ClauseNames::default().with_outcome("0", "string", Some("web1\n"));
    let without_output = ClauseNames::default().with_outcome("1", "number", None);

    assert_eq!(
        names.value_of("result"),
        Some(Value::Number(String::from("443")))
    );
    assert_eq!(text.value_of("result"), Some(text_value("web1")));
    assert_eq!(without_output.value_of("result"), None);
    assert_eq!(
        without_output.value_of("status"),
        Some(Value::Number(String::from("1")))
    );
}

fn text_value(value: &str) -> Value {
    Value::Text(value.to_owned())
}

#[test]
fn pending_exits_belong_to_the_innermost_matching_body() {
    use crate::run_body::{Outcome, Pending};
    let mut pending = Pending::default();
    let exiting = |status| Outcome {
        status,
        flow: brush_core::ExecutionControlFlow::ExitShell,
        output: Ok(None),
    };
    pending.record("__lucash_body_outer".into(), exiting(7));
    pending.record("__lucash_body_inner".into(), exiting(0));
    assert!(pending.take("outer").is_none());
    assert_eq!(pending.take("inner").unwrap().status, 0);
    assert_eq!(pending.take("outer").unwrap().status, 7);
    assert!(pending.take("outer").is_none());
}
