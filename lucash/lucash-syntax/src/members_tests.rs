use crate::members::{Kind, method_error, property_error};

#[test]
fn a_string_has_its_methods_and_no_other_method() {
    assert_eq!(method_error(Kind::String, "toUpperCase"), None);
    assert_eq!(
        method_error(Kind::String, "toUpperCas"),
        Some(String::from("a string has no method `toUpperCas`"))
    );
}

#[test]
fn an_array_has_its_methods_and_no_other_method() {
    assert_eq!(method_error(Kind::Array, "filter"), None);
    assert_eq!(
        method_error(Kind::Array, "first"),
        Some(String::from("an array has no method `first`"))
    );
}

#[test]
fn a_record_has_keys_values_and_entries_and_no_other_method() {
    for method in ["keys", "values", "entries"] {
        assert_eq!(method_error(Kind::Record, method), None);
    }
    assert_eq!(
        method_error(Kind::Record, "map"),
        Some(String::from("a record has no method `map`"))
    );
}

#[test]
fn a_number_and_a_boolean_have_no_method() {
    assert_eq!(
        method_error(Kind::Number, "trim"),
        Some(String::from("a number has no method `trim`"))
    );
    assert_eq!(
        method_error(Kind::Boolean, "includes"),
        Some(String::from("a boolean has no method `includes`"))
    );
}

#[test]
fn a_call_of_length_on_a_string_or_an_array_tells_that_length_is_a_property() {
    for kind in [Kind::String, Kind::Array] {
        assert_eq!(
            method_error(kind, "length"),
            Some(String::from(
                "`length` is a property: use `.length` without parentheses"
            ))
        );
    }
}

#[test]
fn a_call_of_length_on_a_value_without_length_gets_no_hint() {
    assert_eq!(
        method_error(Kind::Number, "length"),
        Some(String::from("a number has no method `length`"))
    );
    assert_eq!(
        method_error(Kind::Record, "length"),
        Some(String::from("a record has no method `length`"))
    );
}

#[test]
fn only_a_string_and_an_array_have_properties() {
    assert_eq!(Kind::String.properties(), ["length"]);
    assert_eq!(Kind::Array.properties(), ["length"]);
    for kind in [Kind::Number, Kind::Boolean, Kind::Record] {
        assert_eq!(kind.properties(), Vec::<&str>::new());
    }
}

#[test]
fn a_string_and_an_array_have_only_the_property_length() {
    assert_eq!(property_error(Kind::String, "length"), None);
    assert_eq!(property_error(Kind::Array, "length"), None);
    assert_eq!(
        property_error(Kind::Array, "count"),
        Some(String::from("an array has no property `count`"))
    );
    assert_eq!(
        property_error(Kind::String, "size"),
        Some(String::from("a string has no property `size`"))
    );
}

#[test]
fn a_number_and_a_boolean_have_no_property() {
    assert_eq!(
        property_error(Kind::Number, "length"),
        Some(String::from("a number has no property `length`"))
    );
    assert_eq!(
        property_error(Kind::Boolean, "value"),
        Some(String::from("a boolean has no property `value`"))
    );
}

#[test]
fn a_record_gives_no_property_error_because_its_keys_are_its_data() {
    assert_eq!(property_error(Kind::Record, "anything"), None);
}
