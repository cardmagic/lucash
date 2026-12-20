use brush_core::{
    ShellValue,
    builtins::{Invocation, ParseArgs},
};

use crate::{type_declaration::TypeDeclaration, typed_value::check};

fn text(value: &str) -> ShellValue {
    ShellValue::String(value.to_owned())
}

#[test]
fn a_value_of_the_type_passes() {
    assert_eq!(check("count:number", &text("12")), Ok(()));
    assert_eq!(check("ready:boolean", &text("true")), Ok(()));
    assert_eq!(check("name:string", &text("12")), Ok(()));
}

#[test]
fn a_boolean_that_is_not_true_or_false_is_an_error() {
    assert_eq!(
        check("ready:boolean", &text("yes")),
        Err(String::from(
            "`ready` must be a boolean, but \"yes\" is not a boolean"
        ))
    );
}

#[test]
fn a_record_value_of_the_wrong_type_names_the_element() {
    let ports = ShellValue::AssociativeArray(
        [("web1", "8080"), ("db1", "many")]
            .into_iter()
            .map(|(key, value)| (key.to_owned(), value.to_owned()))
            .collect(),
    );

    assert_eq!(
        check("ports:Record<string, number>", &ports),
        Err(String::from(
            "`ports` must be a Record<string, number>, but the element \"many\" is not a number"
        ))
    );
}

#[test]
fn an_array_for_a_scalar_type_names_the_kind() {
    let hosts = ShellValue::indexed_array_from_strs(&["web1"]);

    assert_eq!(
        check("count:number", &hosts),
        Err(String::from(
            "`count` must be a number, but the value is an array"
        ))
    );
}

#[test]
fn a_type_that_lucash_does_not_know_and_a_tag_without_a_type_pass() {
    assert_eq!(check("count:any", &text("x")), Ok(()));
    assert_eq!(check("count", &text("x")), Ok(()));
}

#[test]
fn the_type_builtin_needs_five_words() {
    let invocation = Invocation::new("__lucash_type", ["local", "count", "number"]);

    assert!(TypeDeclaration::parse(invocation).is_err());
}

#[test]
fn the_type_builtin_takes_the_word_value_as_a_sixth_word() {
    let words = ["local", "count", "number", "deploy.lsh", "3"];
    let with_marker = Invocation::new("__lucash_type", words.iter().copied().chain(["value"]));
    let with_other = Invocation::new("__lucash_type", words.iter().copied().chain(["other"]));

    assert!(TypeDeclaration::parse(with_marker).is_ok());
    assert!(TypeDeclaration::parse(with_other).is_err());
}
