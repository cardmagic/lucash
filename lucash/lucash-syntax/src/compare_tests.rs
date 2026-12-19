use crate::operators::{Operator, Scalar, compare};

#[test]
fn numbers_compare_by_value_and_not_by_text() {
    let three = Scalar::Number("3");
    let twenty = Scalar::Number("20");
    assert_eq!(compare(Operator::Less, three, twenty), Ok(true));
    assert_eq!(compare(Operator::GreaterOrEqual, three, twenty), Ok(false));
    assert_eq!(
        compare(Operator::Less, Scalar::Number("-5"), Scalar::Number("0")),
        Ok(true)
    );
}

#[test]
fn a_number_with_a_fraction_equals_the_same_whole_number() {
    assert_eq!(
        compare(Operator::Equal, Scalar::Number("1"), Scalar::Number("1.0")),
        Ok(true)
    );
    assert_eq!(
        compare(Operator::Less, Scalar::Number("1.5"), Scalar::Number("2")),
        Ok(true)
    );
}

#[test]
fn large_whole_numbers_compare_without_loss() {
    assert_eq!(
        compare(
            Operator::Greater,
            Scalar::Number("9007199254740993"),
            Scalar::Number("9007199254740992")
        ),
        Ok(true)
    );
}

#[test]
fn strings_compare_by_their_characters() {
    assert_eq!(
        compare(Operator::Less, Scalar::Text("web"), Scalar::Text("web1")),
        Ok(true)
    );
    assert_eq!(
        compare(Operator::Equal, Scalar::Text("web1"), Scalar::Text("web1")),
        Ok(true)
    );
    assert_eq!(
        compare(Operator::NotEqual, Scalar::Text("web1"), Scalar::Text("")),
        Ok(true)
    );
}

#[test]
fn equality_does_not_change_the_kind_of_a_value() {
    assert_eq!(
        compare(Operator::Equal, Scalar::Number("1"), Scalar::Text("1")),
        Ok(false)
    );
    assert_eq!(
        compare(
            Operator::NotEqual,
            Scalar::Boolean(true),
            Scalar::Text("true")
        ),
        Ok(true)
    );
    assert_eq!(
        compare(
            Operator::Equal,
            Scalar::Boolean(false),
            Scalar::Boolean(false)
        ),
        Ok(true)
    );
}

#[test]
fn an_order_of_two_kinds_is_an_error_that_names_them() {
    assert_eq!(
        compare(Operator::Less, Scalar::Number("1"), Scalar::Text("web1")),
        Err(String::from(
            "`<` compares two numbers or two strings, but the values are a number and a string"
        ))
    );
    assert_eq!(
        compare(
            Operator::Greater,
            Scalar::Boolean(true),
            Scalar::Boolean(false)
        ),
        Err(String::from(
            "`>` compares two numbers or two strings, but the values are a boolean and a boolean"
        ))
    );
}

#[test]
fn and_and_or_are_not_comparisons() {
    assert!(!Operator::And.is_comparison());
    assert!(!Operator::Or.is_comparison());
    assert!(Operator::LessOrEqual.is_comparison());
    assert_eq!(Operator::LessOrEqual.symbol(), "<=");
}

#[test]
fn compare_with_and_or_or_is_an_error() {
    assert_eq!(
        compare(Operator::And, Scalar::Boolean(true), Scalar::Boolean(true)),
        Err(String::from("`&&` is not a comparison"))
    );
}

#[test]
fn a_number_that_is_not_a_number_is_not_equal_and_has_no_order() {
    assert_eq!(
        compare(Operator::Equal, Scalar::Number("-"), Scalar::Number("-")),
        Ok(false)
    );
    assert!(compare(Operator::Less, Scalar::Number("-"), Scalar::Number("1")).is_err());
}
