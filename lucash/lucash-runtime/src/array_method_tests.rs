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
fn map_gives_the_value_of_the_function_for_each_element() {
    assert_eq!(json_of("[1, 2, 3].map(n => n * 2)"), "[2,4,6]");
    assert_eq!(
        json_of("[\"a\", \"b\"].map((s, i) => s + i)"),
        "error: `+` adds two numbers or joins two strings, but the values are a string and a number"
    );
    assert_eq!(
        json_of("[\"a\", \"b\"].map((s, i) => \"${s}${i}\")"),
        "[\"a0\",\"b1\"]"
    );
}

#[test]
fn reduce_folds_the_elements_from_a_first_value_or_from_the_first_element() {
    assert_eq!(json_of("[1, 2, 3].reduce((sum, n) => sum + n, 10)"), "16");
    assert_eq!(json_of("[1, 2, 3].reduce((sum, n) => sum + n)"), "6");
    assert_eq!(
        json_of("[\"a\", \"b\"].reduce((text, s, i) => text + s + \"${i}\", \"\")"),
        "\"a0b1\""
    );
    assert_eq!(
        json_of("[].reduce((sum, n) => sum + n)"),
        "error: `reduce` of an empty array needs a first value"
    );
}

#[test]
fn find_some_and_every_test_the_elements() {
    assert_eq!(json_of("[1, 5, 8].find(n => n > 4)"), "5");
    assert_eq!(json_of("[1, 5, 8].find(n => n > 9)"), "null");
    assert_eq!(json_of("[1, 5, 8].some(n => n > 7)"), "true");
    assert_eq!(json_of("[1, 5, 8].every(n => n > 0)"), "true");
    assert_eq!(json_of("[].every(n => false)"), "true");
    assert_eq!(
        json_of("[1].some(n => n)"),
        "error: the function of `some` must give a boolean, but it gives a number"
    );
}

#[test]
fn includes_compares_as_equals_does_and_arrays_by_their_elements() {
    assert_eq!(json_of("[1, \"2\"].includes(2)"), "false");
    assert_eq!(json_of("[1, \"2\"].includes(\"2\")"), "true");
    assert_eq!(json_of("[1.0, 3].includes(1)"), "true");
    assert_eq!(
        json_of("[[1, 2], { a: null }].includes({ a: null })"),
        "true"
    );
}

#[test]
fn join_puts_a_separator_between_the_texts_of_the_elements() {
    assert_eq!(
        json_of("[\"a\", 1, true, null, [2]].join(\"-\")"),
        "\"a-1-true--[2]\""
    );
    assert_eq!(json_of("[1, 2].join()"), "\"1,2\"");
    assert_eq!(
        json_of("[1, 2].join(3)"),
        "error: `join` needs a string, but the argument is a number"
    );
}

#[test]
fn slice_counts_a_negative_position_from_the_end() {
    assert_eq!(json_of("[1, 2, 3, 4].slice(1)"), "[2,3,4]");
    assert_eq!(json_of("[1, 2, 3, 4].slice(1, -1)"), "[2,3]");
    assert_eq!(json_of("[1, 2, 3, 4].slice(-2)"), "[3,4]");
    assert_eq!(json_of("[1, 2, 3, 4].slice(3, 1)"), "[]");
    assert_eq!(json_of("[1, 2].slice()"), "[1,2]");
    assert_eq!(
        json_of("[1, 2].slice(0.5)"),
        "error: `slice` needs a whole number, but it is 0.5"
    );
}

#[test]
fn sort_orders_numbers_or_strings_and_takes_a_function() {
    assert_eq!(json_of("[10, 9, 1.5].sort()"), "[1.5,9,10]");
    assert_eq!(
        json_of("[\"b\", \"a\", \"B\"].sort()"),
        "[\"B\",\"a\",\"b\"]"
    );
    assert_eq!(json_of("[1, 3, 2].sort((a, b) => b - a)"), "[3,2,1]");
    assert_eq!(
        json_of(
            "[{ n: 2, k: \"x\" }, { n: 1, k: \"y\" }, { n: 2, k: \"z\" }].sort((a, b) => a.n - b.n).map(r => r.k)"
        ),
        "[\"y\",\"x\",\"z\"]"
    );
    assert_eq!(
        json_of("[1, \"a\"].sort()"),
        "error: `sort` without a function needs numbers or strings of one kind, but the array has a number and a string"
    );
    assert_eq!(
        json_of("[1, 2].sort((a, b) => a < b)"),
        "error: the function of `sort` must give a number, but it gives a boolean"
    );
}

#[test]
fn each_gives_the_array_after_the_function_runs_for_each_element() {
    assert_eq!(json_of("[1, 2].each(n => n * 2)"), "[1,2]");
}

#[test]
fn a_method_on_null_names_question_dot() {
    assert_eq!(
        json_of("null.map(n => n)"),
        "error: null has no method `map`: use `?.`"
    );
}
