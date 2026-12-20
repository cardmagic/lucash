//! The binary operators of lucash expressions, and the rules for the
//! comparison of two scalar values. `lsc` and the runtime both use these
//! rules, so an operator has one meaning.

use std::cmp::Ordering;

/// An operator between two expressions.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Operator {
    /// `??`
    Coalesce,
    /// `||`
    Or,
    /// `&&`
    And,
    /// `==`
    Equal,
    /// `!=`
    NotEqual,
    /// `<`
    Less,
    /// `<=`
    LessOrEqual,
    /// `>`
    Greater,
    /// `>=`
    GreaterOrEqual,
    /// `+`
    Add,
    /// `-`
    Subtract,
    /// `*`
    Multiply,
    /// `/`
    Divide,
    /// `%`
    Remainder,
}

impl Operator {
    /// Returns the text of the operator, for error messages.
    pub const fn symbol(self) -> &'static str {
        match self {
            Self::Coalesce => "??",
            Self::Or => "||",
            Self::And => "&&",
            Self::Equal => "==",
            Self::NotEqual => "!=",
            Self::Less => "<",
            Self::LessOrEqual => "<=",
            Self::Greater => ">",
            Self::GreaterOrEqual => ">=",
            Self::Add => "+",
            Self::Subtract => "-",
            Self::Multiply => "*",
            Self::Divide => "/",
            Self::Remainder => "%",
        }
    }

    /// Returns `true` for an operator that compares two values.
    pub const fn is_comparison(self) -> bool {
        matches!(
            self,
            Self::Equal
                | Self::NotEqual
                | Self::Less
                | Self::LessOrEqual
                | Self::Greater
                | Self::GreaterOrEqual
        )
    }

    /// Returns `true` for `+`, `-`, `*`, `/`, and `%`.
    pub const fn is_arithmetic(self) -> bool {
        matches!(
            self,
            Self::Add | Self::Subtract | Self::Multiply | Self::Divide | Self::Remainder
        )
    }
}

/// A value that a comparison can use.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Scalar<'value> {
    /// Text.
    Text(&'value str),
    /// A number, kept as its text.
    Number(&'value str),
    /// `true` or `false`.
    Boolean(bool),
    /// `null`.
    Null,
}

impl Scalar<'_> {
    /// Names the kind of the value, for error messages.
    pub const fn kind(self) -> &'static str {
        match self {
            Self::Text(_) => "a string",
            Self::Number(_) => "a number",
            Self::Boolean(_) => "a boolean",
            Self::Null => "null",
        }
    }
}

/// Returns the result of a comparison of two values.
///
/// `==` and `!=` do not change the kind of a value, so values of two kinds
/// are not equal. The order operators compare two numbers or two strings.
pub fn compare(operator: Operator, left: Scalar<'_>, right: Scalar<'_>) -> Result<bool, String> {
    match operator {
        Operator::Equal => Ok(equal(left, right)),
        Operator::NotEqual => Ok(!equal(left, right)),
        Operator::Less => order(operator, left, right).map(Ordering::is_lt),
        Operator::LessOrEqual => order(operator, left, right).map(Ordering::is_le),
        Operator::Greater => order(operator, left, right).map(Ordering::is_gt),
        Operator::GreaterOrEqual => order(operator, left, right).map(Ordering::is_ge),
        Operator::Coalesce
        | Operator::Or
        | Operator::And
        | Operator::Add
        | Operator::Subtract
        | Operator::Multiply
        | Operator::Divide
        | Operator::Remainder => Err(format!("`{}` is not a comparison", operator.symbol())),
    }
}

fn equal(left: Scalar<'_>, right: Scalar<'_>) -> bool {
    match (left, right) {
        (Scalar::Number(left), Scalar::Number(right)) => {
            number_order(left, right) == Some(Ordering::Equal)
        }
        (Scalar::Text(left), Scalar::Text(right)) => left == right,
        (Scalar::Boolean(left), Scalar::Boolean(right)) => left == right,
        (Scalar::Null, Scalar::Null) => true,
        (Scalar::Text(_) | Scalar::Number(_) | Scalar::Boolean(_) | Scalar::Null, _) => false,
    }
}

fn order(operator: Operator, left: Scalar<'_>, right: Scalar<'_>) -> Result<Ordering, String> {
    let error = || {
        format!(
            "`{}` compares two numbers or two strings, but the values are {} and {}",
            operator.symbol(),
            left.kind(),
            right.kind()
        )
    };
    match (left, right) {
        (Scalar::Number(left_text), Scalar::Number(right_text)) => {
            number_order(left_text, right_text).ok_or_else(error)
        }
        (Scalar::Text(left_text), Scalar::Text(right_text)) => Ok(left_text.cmp(right_text)),
        (Scalar::Text(_) | Scalar::Number(_) | Scalar::Boolean(_) | Scalar::Null, _) => {
            Err(error())
        }
    }
}

/// Compares two numbers in decimal text. Two whole numbers compare without
/// loss. Other numbers compare as fractions. Returns `None` for text that is
/// not a number.
pub fn number_order(left: &str, right: &str) -> Option<Ordering> {
    if let (Ok(left), Ok(right)) = (left.parse::<i128>(), right.parse::<i128>()) {
        return Some(left.cmp(&right));
    }
    let left: f64 = left.parse().ok()?;
    let right: f64 = right.parse().ok()?;
    left.partial_cmp(&right)
}
