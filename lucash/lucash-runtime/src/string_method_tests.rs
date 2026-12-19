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

/// Returns the JSON text of the value of an expression, or its error.
fn json_of(expression: &str) -> String {
    let parsed = lucash_syntax::expression::parse(expression).unwrap();
    evaluate(&parsed, &NoNames).map_or_else(
        |error| format!("error: {error}"),
        |value| crate::json::text(&value),
    )
}

#[test]
fn split_cuts_a_string_at_each_separator() {
    assert_eq!(json_of("\"a,b,\".split(\",\")"), "[\"a\",\"b\",\"\"]");
    assert_eq!(json_of("\"héy\".split(\"\")"), "[\"h\",\"é\",\"y\"]");
    assert_eq!(json_of("\"a b\".split()"), "[\"a b\"]");
}

#[test]
fn trim_and_case_methods_give_new_strings() {
    assert_eq!(json_of("\"  web1  \".trim()"), "\"web1\"");
    assert_eq!(json_of("\"Web\".toUpperCase()"), "\"WEB\"");
    assert_eq!(json_of("\"Web\".toLowerCase()"), "\"web\"");
    assert_eq!(
        json_of("\"web\".trim(1)"),
        "error: `trim` takes no arguments"
    );
}

#[test]
fn ends_with_and_includes_look_for_a_string() {
    assert_eq!(json_of("\"web1.local\".endsWith(\".local\")"), "true");
    assert_eq!(json_of("\"web1.local\".includes(\"1.l\")"), "true");
    assert_eq!(json_of("\"web1\".includes(\"db\")"), "false");
    assert_eq!(
        json_of("\"web1\".endsWith(1)"),
        "error: `endsWith` needs a string, but the argument is a number"
    );
}

#[test]
fn keys_values_and_entries_list_the_parts_of_a_record() {
    let record = "{ web1: 80, db1: 5432 }";

    assert_eq!(json_of(&format!("{record}.keys()")), "[\"web1\",\"db1\"]");
    assert_eq!(json_of(&format!("{record}.values()")), "[80,5432]");
    assert_eq!(
        json_of(&format!("{record}.entries()")),
        "[[\"web1\",80],[\"db1\",5432]]"
    );
    assert_eq!(
        json_of("{}.map(x => x)"),
        "error: a record has no method `map`"
    );
}
