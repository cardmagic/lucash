use crate::{expression, translate, types};

#[test]
fn a_character_that_starts_no_expression_is_an_error_that_names_it() {
    assert_eq!(
        expression::parse("@").unwrap_err().to_string(),
        "unexpected `@` in expression"
    );
}

#[test]
fn an_empty_expression_is_an_error() {
    assert_eq!(
        expression::parse("").unwrap_err().to_string(),
        "the expression ends too early"
    );
}

#[test]
fn text_after_a_whole_expression_is_an_error() {
    assert!(expression::parse("[1] 2").is_err());
}

#[test]
fn an_unclosed_string_is_an_error() {
    assert!(expression::parse("\"web").is_err());
    assert!(expression::parse("\"web\\").is_err());
}

#[test]
fn an_escaped_quote_is_part_of_the_string() {
    assert_eq!(
        expression::parse("\"say \\\"hi\\\"\""),
        Ok(expression::Expression::Text(String::from("say \"hi\"")))
    );
}

#[test]
fn a_method_call_needs_a_name_and_parentheses() {
    assert!(expression::parse("hosts.").is_err());
    assert!(expression::parse("hosts.filter").is_err());
}

#[test]
fn a_record_key_can_be_a_string_but_not_empty() {
    assert_eq!(
        expression::parse("{ \"web-1\": 1 }"),
        Ok(expression::Expression::Record(vec![(
            String::from("web-1"),
            expression::Expression::Number(String::from("1"))
        )]))
    );
    assert!(expression::parse("{ : 1 }").is_err());
}

#[test]
fn empty_lists_parse() {
    assert_eq!(
        expression::parse("[]"),
        Ok(expression::Expression::Array(vec![]))
    );
    assert_eq!(
        expression::parse("{}"),
        Ok(expression::Expression::Record(vec![]))
    );
    assert_eq!(
        expression::parse("hosts.join()"),
        Ok(expression::Expression::Call {
            receiver: Box::new(expression::Expression::Name(String::from("hosts"))),
            method: String::from("join"),
            arguments: vec![],
        })
    );
}

#[test]
fn a_record_type_without_a_value_type_is_an_error() {
    assert_eq!(
        types::parse("Record<string>").unwrap_err().to_string(),
        "`Record<string>` needs a key type and a value type"
    );
}

#[test]
fn a_for_of_line_without_an_opening_brace_stays_bash() {
    let source = "for (const host of hosts)\n";

    assert_eq!(translate(source), source);
}
