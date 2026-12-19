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
