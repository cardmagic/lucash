use crate::types::{Shape, View, accepts, parse};

/// A value for the tests, with the same kinds as a lucash value.
enum Data {
    Null,
    Boolean(bool),
    Number(&'static str),
    Text(&'static str),
    Array(Vec<Self>),
    Record(Vec<(&'static str, Self)>),
}

impl<'value> Shape<'value> for &'value Data {
    fn view(self) -> View<'value, Self> {
        match self {
            Data::Null => View::Null,
            Data::Boolean(flag) => View::Boolean(*flag),
            Data::Number(number) => View::Number(number),
            Data::Text(text) => View::Text(text),
            Data::Array(items) => View::Array(items.iter().collect()),
            Data::Record(entries) => {
                View::Record(entries.iter().map(|(key, item)| (*key, item)).collect())
            }
        }
    }
}

fn fits(type_text: &str, value: &Data) -> bool {
    accepts(&parse(type_text).unwrap(), value)
}

#[test]
fn a_primitive_type_accepts_only_its_kind_of_value() {
    assert!(fits("string", &Data::Text("web1")));
    assert!(fits("number", &Data::Number("8080")));
    assert!(fits("boolean", &Data::Boolean(true)));
    assert!(fits("null", &Data::Null));
    assert!(!fits("string", &Data::Number("1")));
    assert!(!fits("number", &Data::Text("1")));
    assert!(!fits("null", &Data::Text("")));
}

#[test]
fn any_and_unknown_accept_each_value() {
    for type_text in ["any", "unknown"] {
        assert!(fits(type_text, &Data::Null));
        assert!(fits(type_text, &Data::Array(vec![Data::Number("1")])));
    }
}

#[test]
fn a_literal_type_accepts_only_its_exact_value() {
    assert!(fits("\"web1\"", &Data::Text("web1")));
    assert!(!fits("\"web1\"", &Data::Text("web2")));
    assert!(fits("8080", &Data::Number("8080")));
    assert!(!fits("8080", &Data::Text("8080")));
    assert!(fits("true", &Data::Boolean(true)));
    assert!(!fits("true", &Data::Boolean(false)));
}

#[test]
fn a_union_accepts_a_value_of_each_member() {
    assert!(fits("string | number", &Data::Number("1")));
    assert!(fits("string | number", &Data::Text("a")));
    assert!(!fits("string | number", &Data::Null));
    assert!(fits(
        "(\"web1\" | \"db1\")[]",
        &Data::Array(vec![Data::Text("db1"), Data::Text("web1")])
    ));
}

#[test]
fn a_record_type_checks_each_key_and_each_value() {
    let ports = Data::Record(vec![("web1", Data::Number("8080"))]);

    assert!(fits("Record<string, number>", &ports));
    assert!(fits("Record<\"web1\" | \"db1\", number>", &ports));
    assert!(!fits("Record<\"db1\", number>", &ports));
    assert!(!fits("Record<string, string>", &ports));
    assert!(!fits("Record<string, number>", &Data::Array(Vec::new())));
}

#[test]
fn an_object_type_needs_each_field_that_is_not_optional() {
    let object = "{ host: string; port?: number }";

    assert!(fits(
        object,
        &Data::Record(vec![("host", Data::Text("web1"))])
    ));
    assert!(fits(
        object,
        &Data::Record(vec![
            ("port", Data::Number("80")),
            ("host", Data::Text("web1"))
        ])
    ));
    assert!(!fits(
        object,
        &Data::Record(vec![("port", Data::Number("80"))])
    ));
    assert!(!fits(
        object,
        &Data::Record(vec![("host", Data::Text("web1")), ("port", Data::Null)])
    ));
}

#[test]
fn an_object_type_accepts_a_record_with_more_keys() {
    let record = Data::Record(vec![
        ("host", Data::Text("web1")),
        ("zone", Data::Text("east")),
    ]);

    assert!(fits("{ host: string }", &record));
}

#[test]
fn an_alias_that_no_table_resolved_accepts_no_value() {
    assert!(!fits("Port", &Data::Number("80")));
}

fn member_of(type_text: &str, text: &str, json: Option<&Data>) -> Option<String> {
    let expected = parse(type_text).unwrap();
    crate::types::text_member(&expected, text, json).map(ToString::to_string)
}

fn scalar_member(type_text: &str, text: &str) -> Option<String> {
    member_of(type_text, text, None)
}

#[test]
fn text_converts_to_a_primitive_type_by_the_rules_of_its_kind() {
    assert_eq!(
        scalar_member("string", "any text"),
        Some(String::from("string"))
    );
    assert_eq!(
        scalar_member("number", "-2.5"),
        Some(String::from("number"))
    );
    assert_eq!(scalar_member("number", "2x"), None);
    assert_eq!(
        scalar_member("boolean", "false"),
        Some(String::from("boolean"))
    );
    assert_eq!(scalar_member("boolean", "yes"), None);
}

#[test]
fn empty_text_and_the_text_null_convert_to_null() {
    assert_eq!(scalar_member("null", ""), Some(String::from("null")));
    assert_eq!(scalar_member("null", "null"), Some(String::from("null")));
    assert_eq!(scalar_member("null", "none"), None);
}

#[test]
fn a_literal_type_takes_only_its_exact_text() {
    assert_eq!(
        scalar_member("\"web1\"", "web1"),
        Some(String::from("\"web1\""))
    );
    assert_eq!(scalar_member("\"web1\"", "web2"), None);
    assert_eq!(scalar_member("8080", "8080"), Some(String::from("8080")));
    assert_eq!(scalar_member("8080", "08080"), None);
    assert_eq!(scalar_member("true", "true"), Some(String::from("true")));
}

#[test]
fn a_union_takes_the_first_member_that_accepts_the_text() {
    assert_eq!(
        scalar_member("number | string", "8"),
        Some(String::from("number"))
    );
    assert_eq!(
        scalar_member("string | number", "8"),
        Some(String::from("string"))
    );
    assert_eq!(
        scalar_member("number | null", ""),
        Some(String::from("null"))
    );
    assert_eq!(scalar_member("\"a\" | \"b\"", "c"), None);
}

#[test]
fn any_and_unknown_take_each_text() {
    assert_eq!(scalar_member("any", "x"), Some(String::from("any")));
    assert_eq!(scalar_member("unknown", ""), Some(String::from("unknown")));
}

#[test]
fn a_structured_type_takes_json_of_its_shape() {
    let numbers = Data::Array(vec![Data::Number("1"), Data::Number("2")]);

    assert_eq!(
        member_of("number[]", "[1, 2]", Some(&numbers)),
        Some(String::from("number[]"))
    );
    assert_eq!(member_of("string[]", "[1, 2]", Some(&numbers)), None);
    assert_eq!(member_of("number[]", "1, 2", None), None);
    assert_eq!(
        member_of("string | number[]", "[1, 2]", Some(&numbers)),
        Some(String::from("string"))
    );
}

#[test]
fn a_block_accepts_the_text_of_a_name_and_no_other_value() {
    assert!(fits("block", &Data::Text("greet")));
    assert!(!fits("block", &Data::Text("")));
    assert!(!fits("block", &Data::Number("1")));
    assert!(!fits("block", &Data::Null));
}

#[test]
fn a_block_takes_text_that_is_not_empty() {
    assert_eq!(scalar_member("block", "greet"), Some(String::from("block")));
    assert_eq!(scalar_member("block", ""), None);
}
