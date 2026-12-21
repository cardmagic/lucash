//! Numeric terms in the exact-reals model.

use crate::verify_encode::{Checked, Sort, Term};
use lucash_syntax::types;

fn decimal_parts(value: &str) -> (&str, &str) {
    let magnitude = value.strip_prefix(['+', '-']).unwrap_or(value);
    let (whole, fraction) = magnitude.split_once('.').unwrap_or((magnitude, ""));
    let digits = whole.trim_start_matches('0');
    let integer = if digits.is_empty() { "0" } else { digits };
    let significant = fraction.trim_end_matches('0');
    (
        integer,
        if significant.is_empty() {
            "0"
        } else {
            significant
        },
    )
}

fn exact_literal(value: &str) -> bool {
    const MAX_BINARY64_DECIMAL_PLACES: usize = 1074;
    let Ok(parsed) = value.parse::<f64>() else {
        return false;
    };
    let expanded = format!("{:.MAX_BINARY64_DECIMAL_PLACES$}", parsed.abs());
    parsed.is_finite() && decimal_parts(value) == decimal_parts(&expanded)
}

pub fn number(value: &str) -> Checked<Term> {
    if !types::is_number(value) {
        return Err("unsupported number");
    }
    if !exact_literal(value) {
        return Err("numeric literal requires runtime rounding");
    }
    let (integer, fraction) = decimal_parts(value);
    let decimal = format!("{integer}.{fraction}");
    let text = if value.starts_with('-') {
        format!("(- {decimal})")
    } else {
        decimal
    };
    Ok(Term {
        sort: Sort::Real,
        text,
        literal: Some(value.to_owned()),
        integer: types::is_integer(value),
    })
}

fn possibly_min(term: &Term) -> bool {
    term.literal
        .as_ref()
        .is_none_or(|value| value.parse::<i128>() == Ok(i128::MIN))
}

pub fn negate(term: Term) -> Checked<Term> {
    let literal = term.literal.as_ref().map(|value| {
        value.strip_prefix('-').map_or_else(
            || format!("-{}", value.strip_prefix('+').unwrap_or(value)),
            str::to_owned,
        )
    });
    if term.integer && possibly_min(&term) {
        return Err("integer negation overflow");
    }
    let integer = term.integer;
    let operand = term.require(Sort::Real)?;
    Ok(Term {
        sort: Sort::Real,
        text: format!("(- {operand})"),
        literal,
        integer,
    })
}

pub fn divide(left: &Term, right: &Term) -> Checked<Term> {
    if left.sort != Sort::Real || right.sort != Sort::Real {
        return Err("unsupported operand type");
    }
    let quotient = left
        .literal
        .as_deref()
        .zip(right.literal.as_deref())
        .and_then(|(left, right)| crate::integer_types::exact_quotient(left, right))
        .ok_or("unsupported operator")?;
    number(&quotient.to_string())
}

pub fn remainder(left: Term, right: Term) -> Checked<Term> {
    let divisor = right
        .literal
        .as_deref()
        .ok_or("remainder divisor is not a literal")?;
    if !divisor
        .parse::<f64>()
        .is_ok_and(|value| value.abs() >= f64::MIN_POSITIVE)
    {
        return Err("remainder divisor may be zero");
    }
    if left.sort == Sort::Real
        && right.sort == Sort::Real
        && divisor.parse::<i128>() == Ok(-1)
        && possibly_min(&left)
    {
        return Err("integer remainder overflow");
    }
    let integer = left.integer && right.integer;
    let first = left.require(Sort::Real)?;
    let second = right.require(Sort::Real)?;
    let expression = format!(
        "(let ((a {first}) (b {second})) (let ((q (/ a b))) (- a (* b (to_real (ite (< q 0.0) (- (to_int (- q))) (to_int q)))))))"
    );
    Ok(Term {
        integer,
        ..Term::new(Sort::Real, expression)
    })
}

#[cfg(test)]
mod tests {
    #[test]
    fn exact_binary64_literals() {
        for value in ["0", "10", "00.50", "0.25", "-0.0", "9007199254740992"] {
            assert!(super::exact_literal(value), "{value}");
        }
        for value in ["0.1", "9007199254740993", "-9007199254740993"] {
            assert!(!super::exact_literal(value), "{value}");
        }
    }

    #[test]
    fn remainder_chains_have_bounded_encoding_growth() {
        let mut term = super::Term::new(super::Sort::Real, "p0");
        for _ in 0..100 {
            term = super::remainder(term, super::number("1").unwrap()).unwrap();
        }
        assert!(term.text.len() < 20_000, "{}", term.text.len());
    }

    #[test]
    fn overflowing_integer_literals_do_not_produce_a_proof_term() {
        let min = i128::MIN.to_string();
        assert!(matches!(
            super::negate(super::number(&min).unwrap()),
            Err("integer negation overflow")
        ));
        assert!(matches!(
            super::remainder(super::number(&min).unwrap(), super::number("-1").unwrap()),
            Err("integer remainder overflow")
        ));
        assert!(matches!(
            super::divide(&super::number(&min).unwrap(), &super::number("-1").unwrap()),
            Err("unsupported operator")
        ));
    }

    #[test]
    fn symbolic_remainder_does_not_assume_the_absence_of_integer_overflow() {
        for integer in [false, true] {
            let term = super::Term {
                integer,
                ..super::Term::new(super::Sort::Real, "p0")
            };
            assert!(matches!(
                super::remainder(term, super::number("-1").unwrap()),
                Err("integer remainder overflow")
            ));
        }
        let term = super::Term {
            integer: true,
            ..super::Term::new(super::Sort::Real, "p0")
        };
        assert!(matches!(
            super::negate(term),
            Err("integer negation overflow")
        ));
        assert!(
            super::remainder(super::number("7").unwrap(), super::number("-1").unwrap()).is_ok()
        );
    }

    #[test]
    fn canonical_numbers() {
        assert_eq!(super::number("-000.5").unwrap().text, "(- 0.5)");
        assert_eq!(super::number("000").unwrap().text, "0.0");
        assert_eq!(super::number("+0012").unwrap().text, "12.0");
    }
}
