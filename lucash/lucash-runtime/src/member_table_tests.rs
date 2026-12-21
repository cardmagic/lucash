use lucash_syntax::members::{Kind, method_error, property_error};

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

const RECEIVERS: [(Kind, &str); 5] = [
    (Kind::String, "\"web1\""),
    (Kind::Number, "8080"),
    (Kind::Boolean, "true"),
    (Kind::Array, "[1, 2]"),
    (Kind::Record, "{ host: \"web1\" }"),
];

fn error_of(expression: &str) -> Option<String> {
    let expression = lucash_syntax::expression::parse(expression).unwrap();
    evaluate(&expression, &NoNames)
        .err()
        .map(|error| error.to_string())
}

#[test]
fn the_runtime_has_each_method_of_the_shared_table() {
    for (kind, receiver) in RECEIVERS {
        for method in kind.methods() {
            let found = error_of(&format!("{receiver}.{method}()")).unwrap_or_default();
            assert!(
                !found.contains("has no method"),
                "{receiver}.{method}(): {found}"
            );
        }
    }
}

#[test]
fn the_runtime_has_each_property_of_the_table() {
    for (kind, receiver) in RECEIVERS {
        for key in kind.properties() {
            let found = error_of(&format!("{receiver}.{key}")).unwrap_or_default();
            assert!(
                !found.contains("has no property"),
                "{receiver}.{key}: {found}"
            );
        }
    }
}

#[test]
fn a_method_that_the_table_does_not_have_gets_the_error_of_the_table() {
    for (kind, receiver) in RECEIVERS {
        for method in ["first", "length", "toUpperCas", "map", "keys"] {
            if kind.has_method(method) {
                continue;
            }
            assert_eq!(
                error_of(&format!("{receiver}.{method}()")),
                method_error(kind, method),
                "{receiver}.{method}()"
            );
        }
    }
}

#[test]
fn a_property_that_the_table_does_not_have_gets_the_error_of_the_table() {
    for (kind, receiver) in RECEIVERS {
        for key in ["size", "length", "host"] {
            let expected = property_error(kind, key);
            if expected.is_none() {
                continue;
            }
            assert_eq!(
                error_of(&format!("{receiver}.{key}")),
                expected,
                "{receiver}.{key}"
            );
        }
    }
}

#[test]
fn the_kind_of_a_value_has_the_noun_of_the_table() {
    let values = [
        (Kind::String, Value::Text(String::new())),
        (Kind::Number, Value::Number(String::from("1"))),
        (Kind::Boolean, Value::Boolean(true)),
        (Kind::Array, Value::Array(Vec::new())),
        (Kind::Record, Value::Record(Vec::new())),
    ];
    for (kind, value) in values {
        assert_eq!(value.kind(), kind.noun());
        assert_eq!(value.member_kind(), Some(kind));
    }
    assert_eq!(Value::Null.member_kind(), None);
}
