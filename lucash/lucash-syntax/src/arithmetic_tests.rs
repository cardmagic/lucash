use crate::{
    arithmetic::{Arithmetic, arithmetic, negate},
    expression::{Expression, parse},
    operators::{Operator, Scalar},
};

fn name(text: &str) -> Expression {
    Expression::Name(String::from(text))
}

fn number(text: &str) -> Expression {
    Expression::Number(String::from(text))
}

fn binary(operator: Operator, left: Expression, right: Expression) -> Expression {
    Expression::Binary {
        operator,
        left: Box::new(left),
        right: Box::new(right),
    }
}

fn computed(operator: Operator, left: &str, right: &str) -> Result<Arithmetic, String> {
    arithmetic(operator, Scalar::Number(left), Scalar::Number(right))
}

fn whole(text: &str) -> Arithmetic {
    Arithmetic::Number(String::from(text))
}

#[test]
fn each_arithmetic_operator_parses_to_its_operator() {
    let operators = [
        ("+", Operator::Add),
        ("-", Operator::Subtract),
        ("*", Operator::Multiply),
        ("/", Operator::Divide),
        ("%", Operator::Remainder),
    ];
    for (symbol, operator) in operators {
        assert_eq!(
            parse(&format!("count {symbol} 2")),
            Ok(binary(operator, name("count"), number("2"))),
            "{symbol}"
        );
    }
}

#[test]
fn multiplication_comes_before_addition_and_both_group_from_the_left() {
    assert_eq!(
        parse("a + b * c - d"),
        Ok(binary(
            Operator::Subtract,
            binary(
                Operator::Add,
                name("a"),
                binary(Operator::Multiply, name("b"), name("c"))
            ),
            name("d")
        ))
    );
    assert_eq!(
        parse("a / b % c"),
        Ok(binary(
            Operator::Remainder,
            binary(Operator::Divide, name("a"), name("b")),
            name("c")
        ))
    );
}

#[test]
fn addition_comes_before_a_comparison() {
    assert_eq!(
        parse("count + 1 > limit"),
        Ok(binary(
            Operator::Greater,
            binary(Operator::Add, name("count"), number("1")),
            name("limit")
        ))
    );
}

#[test]
fn a_minus_sign_before_a_name_negates_it_and_before_digits_starts_a_number() {
    assert_eq!(
        parse("-count * 2"),
        Ok(binary(
            Operator::Multiply,
            Expression::Negate(Box::new(name("count"))),
            number("2")
        ))
    );
    assert_eq!(
        parse("1 - -2.5"),
        Ok(binary(Operator::Subtract, number("1"), number("-2.5")))
    );
}

#[test]
fn a_number_has_at_most_one_fraction_part() {
    assert!(parse("1.2.3").is_err());
}

#[test]
fn whole_numbers_stay_exact() {
    assert_eq!(
        computed(
            Operator::Add,
            "170141183460469231731687303715884105000",
            "1"
        ),
        Ok(whole("170141183460469231731687303715884105001"))
    );
    assert_eq!(computed(Operator::Subtract, "2", "5"), Ok(whole("-3")));
    assert_eq!(computed(Operator::Multiply, "-4", "6"), Ok(whole("-24")));
    assert_eq!(computed(Operator::Remainder, "-7", "3"), Ok(whole("-1")));
}

#[test]
fn division_of_whole_numbers_is_whole_only_when_it_is_exact() {
    assert_eq!(computed(Operator::Divide, "8", "2"), Ok(whole("4")));
    assert_eq!(computed(Operator::Divide, "7", "2"), Ok(whole("3.5")));
    assert_eq!(
        computed(Operator::Divide, "1", "3"),
        Ok(whole("0.3333333333333333"))
    );
}

#[test]
fn a_fraction_uses_a_float_and_prints_its_shortest_text() {
    assert_eq!(
        computed(Operator::Add, "0.1", "0.2"),
        Ok(whole("0.30000000000000004"))
    );
    assert_eq!(computed(Operator::Multiply, "1.5", "2"), Ok(whole("3")));
    assert_eq!(computed(Operator::Subtract, "0.5", "0.5"), Ok(whole("0")));
    assert_eq!(computed(Operator::Remainder, "5.5", "2"), Ok(whole("1.5")));
}

#[test]
fn division_by_zero_and_a_result_that_is_too_large_are_errors() {
    assert_eq!(
        computed(Operator::Divide, "1", "0"),
        Err(String::from("division by zero"))
    );
    assert_eq!(
        computed(Operator::Remainder, "1.5", "0"),
        Err(String::from("division by zero"))
    );
    assert_eq!(
        computed(
            Operator::Multiply,
            "170141183460469231731687303715884105727",
            "2"
        ),
        Err(String::from("the result is too large for a number"))
    );
    assert_eq!(
        computed(Operator::Multiply, "1e308", "10"),
        Err(String::from("the result is too large for a number"))
    );
}

#[test]
fn plus_joins_two_strings_and_other_pairs_are_errors() {
    assert_eq!(
        arithmetic(Operator::Add, Scalar::Text("web"), Scalar::Text("1")),
        Ok(Arithmetic::Text(String::from("web1")))
    );
    assert_eq!(
        arithmetic(Operator::Add, Scalar::Text("web"), Scalar::Number("1")),
        Err(String::from(
            "`+` adds two numbers or joins two strings, but the values are a string and a number"
        ))
    );
    assert_eq!(
        arithmetic(Operator::Multiply, Scalar::Text("2"), Scalar::Number("3")),
        Err(String::from(
            "`*` needs two numbers, but the values are a string and a number"
        ))
    );
}

#[test]
fn negate_gives_the_number_with_the_other_sign() {
    assert_eq!(negate("5"), Ok(String::from("-5")));
    assert_eq!(negate("-2.5"), Ok(String::from("2.5")));
    assert_eq!(negate("0"), Ok(String::from("0")));
}
