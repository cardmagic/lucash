use crate::{
    expression::{Expression, parse},
    operators::Operator,
};

fn name(text: &str) -> Expression {
    Expression::Name(String::from(text))
}

fn binary(operator: Operator, left: Expression, right: Expression) -> Expression {
    Expression::Binary {
        operator,
        left: Box::new(left),
        right: Box::new(right),
    }
}

fn conditional(condition: Expression, then: Expression, otherwise: Expression) -> Expression {
    Expression::Conditional {
        condition: Box::new(condition),
        then: Box::new(then),
        otherwise: Box::new(otherwise),
    }
}

const MIXED: &str = "`??` cannot mix with `&&` or `||` without parentheses: use parentheses";

#[test]
fn coalesce_parses_to_its_operator_and_groups_from_the_left() {
    assert_eq!(
        parse("a ?? b ?? c"),
        Ok(binary(
            Operator::Coalesce,
            binary(Operator::Coalesce, name("a"), name("b")),
            name("c")
        ))
    );
}

#[test]
fn coalesce_comes_after_a_comparison() {
    assert_eq!(
        parse("a ?? b == c"),
        Ok(binary(
            Operator::Coalesce,
            name("a"),
            binary(Operator::Equal, name("b"), name("c"))
        ))
    );
}

#[test]
fn coalesce_with_and_or_or_needs_parentheses() {
    for text in ["a || b ?? c", "a ?? b || c", "a && b ?? c", "a ?? b && c"] {
        assert_eq!(parse(text).unwrap_err().to_string(), MIXED, "{text}");
    }
    assert_eq!(
        parse("(a || b) ?? c"),
        Ok(binary(
            Operator::Coalesce,
            binary(Operator::Or, name("a"), name("b")),
            name("c")
        ))
    );
}

#[test]
fn a_conditional_parses_its_three_parts() {
    assert_eq!(
        parse("count > 1 ? \"many\" : \"one\""),
        Ok(conditional(
            binary(
                Operator::Greater,
                name("count"),
                Expression::Number(String::from("1"))
            ),
            Expression::Text(String::from("many")),
            Expression::Text(String::from("one"))
        ))
    );
}

#[test]
fn a_conditional_groups_from_the_right_and_comes_after_coalesce() {
    assert_eq!(
        parse("a ? b : c ? d : e"),
        Ok(conditional(
            name("a"),
            name("b"),
            conditional(name("c"), name("d"), name("e"))
        ))
    );
    assert_eq!(
        parse("a ?? b ? c : d"),
        Ok(conditional(
            binary(Operator::Coalesce, name("a"), name("b")),
            name("c"),
            name("d")
        ))
    );
}

#[test]
fn a_conditional_without_its_colon_is_an_error() {
    assert_eq!(
        parse("a ? b").unwrap_err().to_string(),
        "the expression ends too early"
    );
}
