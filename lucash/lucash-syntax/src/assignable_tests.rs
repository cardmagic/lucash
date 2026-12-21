use crate::types::{assignable, parse};

fn fits(source: &str, target: &str) -> bool {
    assignable(&parse(source).unwrap(), &parse(target).unwrap())
}

#[test]
fn a_type_is_assignable_to_itself_and_a_literal_to_its_primitive() {
    for (source, target) in [
        ("string", "string"),
        ("\"web1\"", "string"),
        ("8080", "number"),
        ("true", "boolean"),
        ("null", "null"),
        ("\"web1\"", "\"web1\" | \"db1\""),
    ] {
        assert!(fits(source, target), "{source} to {target}");
    }
    assert!(!fits("string", "\"web1\""));
    assert!(!fits("\"web1\"", "number"));
}

#[test]
fn a_union_is_assignable_only_if_each_member_is() {
    assert!(fits("\"a\" | \"b\"", "string"));
    assert!(fits("number | null", "null | number | string"));
    assert!(!fits("string | number", "string"));
}

#[test]
fn any_goes_both_ways_and_unknown_goes_only_to_any_or_unknown() {
    assert!(fits("any", "number"));
    assert!(fits("number", "any"));
    assert!(fits("number", "unknown"));
    assert!(!fits("unknown", "number"));
    assert!(fits("unknown", "any"));
}

#[test]
fn arrays_and_records_compare_their_elements() {
    assert!(fits("\"a\"[]", "string[]"));
    assert!(!fits("(string | number)[]", "string[]"));
    assert!(fits("Record<string, 8080>", "Record<string, number>"));
    assert!(!fits("string[]", "Record<string, string>"));
}

#[test]
fn an_object_type_is_structural() {
    let server = "{ host: string; port?: number }";

    assert!(fits("{ host: \"web1\"; zone: string }", server));
    assert!(fits("{ host: string; port: 80 }", server));
    assert!(!fits("{ port: number }", server));
    assert!(!fits("{ host: string; port?: string }", server));
    assert!(fits("{ a: number; b: 2 }", "Record<string, number>"));
    assert!(!fits("Record<string, string>", "{ host: string }"));
    assert!(fits("Record<string, string>", "{ host?: string }"));
}

#[test]
fn integer_is_a_number_but_not_the_other_way_round() {
    assert!(fits("integer", "number"));
    assert!(fits("42", "integer"));
    assert!(fits("-42", "integer"));
    assert!(fits("integer[]", "number[]"));
    assert!(!fits("number", "integer"));
    assert!(!fits("1.5", "integer"));
    assert!(!fits("2.0", "integer"));
    assert!(!fits("170141183460469231731687303715884105728", "integer"));
}
