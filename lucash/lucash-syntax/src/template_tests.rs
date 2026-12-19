use crate::expression::{Expression, TemplatePart, parse};

fn text(value: &str) -> TemplatePart {
    TemplatePart::Text(String::from(value))
}

fn name(value: &str) -> TemplatePart {
    TemplatePart::Name(String::from(value))
}

#[test]
fn a_dollar_name_in_a_string_parses_to_a_template() {
    assert_eq!(
        parse("\"$HOME/projects\""),
        Ok(Expression::Template(vec![name("HOME"), text("/projects")]))
    );
}

#[test]
fn a_name_in_braces_ends_at_the_closing_brace() {
    assert_eq!(
        parse("\"${place}s and $place\""),
        Ok(Expression::Template(vec![
            name("place"),
            text("s and "),
            name("place"),
        ]))
    );
}

#[test]
fn an_escaped_dollar_stays_text() {
    assert_eq!(
        parse("\"cost \\$place\""),
        Ok(Expression::Text(String::from("cost $place")))
    );
}

#[test]
fn a_dollar_without_a_name_stays_text() {
    assert_eq!(
        parse("\"a $ sign\""),
        Ok(Expression::Text(String::from("a $ sign")))
    );
}

#[test]
fn a_name_in_braces_without_a_closing_brace_is_an_error() {
    assert!(parse("\"${HOME\"").is_err());
}

#[test]
fn braces_without_a_name_are_an_error() {
    assert!(parse("\"${}\"").is_err());
}

fn command(value: &str) -> TemplatePart {
    TemplatePart::Command(String::from(value))
}

#[test]
fn a_command_substitution_with_quotes_in_it_is_one_part() {
    assert_eq!(
        parse("\"$(printf \"\")\""),
        Ok(Expression::Template(vec![command("printf \"\"")]))
    );
    assert_eq!(
        parse("\"a $(echo \"b c\") d\""),
        Ok(Expression::Template(vec![
            text("a "),
            command("echo \"b c\""),
            text(" d"),
        ]))
    );
}

#[test]
fn a_command_substitution_ends_at_its_matching_parenthesis() {
    assert_eq!(
        parse("\"$(echo $(date) (x) ')' \\))\""),
        Ok(Expression::Template(vec![command(
            "echo $(date) (x) ')' \\)"
        )]))
    );
}

#[test]
fn a_command_substitution_without_its_closing_parenthesis_is_an_error() {
    assert_eq!(
        parse("\"$(echo hi\"").unwrap_err().to_string(),
        "the expression ends too early"
    );
}
