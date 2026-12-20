//! Reads the operators of an expression, with the precedence of
//! TypeScript.
//!
//! From the first to bind to the last: `!`, `-`, and `typeof` before an
//! operand, then `*`, `/`, and `%`, then `+` and `-`, then the comparisons,
//! then `&&`, then `||` and `??`, then `? :`. A comparison cannot be an
//! operand of a second comparison, and `??` cannot mix with `&&` or `||`.

use crate::{
    expression::{Expression, Parser},
    operators::Operator,
    parse_error::ParseError,
};

const COMPARISONS: [(&str, Operator); 6] = [
    ("==", Operator::Equal),
    ("!=", Operator::NotEqual),
    ("<=", Operator::LessOrEqual),
    (">=", Operator::GreaterOrEqual),
    ("<", Operator::Less),
    (">", Operator::Greater),
];

const ADDITIONS: [(&str, Operator); 2] = [("+", Operator::Add), ("-", Operator::Subtract)];

const MULTIPLICATIONS: [(&str, Operator); 3] = [
    ("*", Operator::Multiply),
    ("/", Operator::Divide),
    ("%", Operator::Remainder),
];

const CHAINED: &str = "a comparison cannot be the operand of a second comparison: use parentheses";

const MIXED: &str = "`??` cannot mix with `&&` or `||` without parentheses: use parentheses";

impl Parser<'_> {
    /// Reads `condition ? then : otherwise`, or an expression without `?`.
    pub(crate) fn conditional(&mut self) -> Result<Expression, ParseError> {
        let condition = self.coalesce()?;
        if !self.operator_follows("?") {
            return Ok(condition);
        }
        let then = self.expression()?;
        self.skip_space();
        self.expect(':')?;
        Ok(Expression::Conditional {
            condition: Box::new(condition),
            then: Box::new(then),
            otherwise: Box::new(self.expression()?),
        })
    }

    /// Reads operands with `??` between them.
    fn coalesce(&mut self) -> Result<Expression, ParseError> {
        let (mut left, mut logic) = self.or()?;
        while self.operator_follows("??") {
            let (right, right_logic) = self.or()?;
            if logic || right_logic {
                return Err(ParseError::new(String::from(MIXED)));
            }
            left = binary(Operator::Coalesce, left, right);
            logic = false;
        }
        Ok(left)
    }

    /// Reads operands with `||` between them. The flag is `true` if `||` or
    /// `&&` joins the operands outside parentheses.
    fn or(&mut self) -> Result<(Expression, bool), ParseError> {
        let (mut left, mut logic) = self.and()?;
        while self.operator_follows("||") {
            let (right, _right_logic) = self.and()?;
            left = binary(Operator::Or, left, right);
            logic = true;
        }
        Ok((left, logic))
    }

    fn and(&mut self) -> Result<(Expression, bool), ParseError> {
        let mut left = self.comparison()?;
        let mut logic = false;
        while self.operator_follows("&&") {
            left = binary(Operator::And, left, self.comparison()?);
            logic = true;
        }
        Ok((left, logic))
    }

    fn comparison(&mut self) -> Result<Expression, ParseError> {
        let left = self.addition()?;
        let Some(operator) = self.one_of(&COMPARISONS) else {
            return Ok(left);
        };
        let right = self.addition()?;
        if self.one_of(&COMPARISONS).is_some() {
            return Err(ParseError::new(String::from(CHAINED)));
        }
        Ok(binary(operator, left, right))
    }

    fn addition(&mut self) -> Result<Expression, ParseError> {
        let mut left = self.multiplication()?;
        while let Some(operator) = self.one_of(&ADDITIONS) {
            left = binary(operator, left, self.multiplication()?);
        }
        Ok(left)
    }

    fn multiplication(&mut self) -> Result<Expression, ParseError> {
        let mut left = self.unary()?;
        while let Some(operator) = self.one_of(&MULTIPLICATIONS) {
            left = binary(operator, left, self.unary()?);
        }
        Ok(left)
    }

    /// Reads `!operand`, `-operand`, `typeof operand`, or a value with its
    /// calls. A `-` before digits starts a negative number.
    fn unary(&mut self) -> Result<Expression, ParseError> {
        self.skip_space();
        if self.characters.next_if_eq(&'!').is_some() {
            return Ok(Expression::Not(Box::new(self.unary()?)));
        }
        if self.keyword_follows("typeof") {
            return Ok(Expression::TypeOf(Box::new(self.unary()?)));
        }
        if self.characters.next_if_eq(&'-').is_none() {
            return self.postfix();
        }
        match self.characters.next_if(char::is_ascii_digit) {
            Some(digit) => Ok(Expression::Number(format!("-{}", self.number(digit)))),
            None => Ok(Expression::Negate(Box::new(self.unary()?))),
        }
    }

    fn one_of(&mut self, operators: &[(&str, Operator)]) -> Option<Operator> {
        operators
            .iter()
            .find(|(symbol, _operator)| self.operator_follows(symbol))
            .map(|(_symbol, operator)| *operator)
    }

    /// Reads the keyword if it comes next as a whole word.
    fn keyword_follows(&mut self, keyword: &str) -> bool {
        let mut lookahead = self.characters.clone();
        let follows = keyword
            .chars()
            .all(|character| lookahead.next() == Some(character))
            && !lookahead
                .peek()
                .is_some_and(|character| *character == '_' || character.is_ascii_alphanumeric());
        if follows {
            self.characters = lookahead;
        }
        follows
    }

    /// Reads the operator if it comes next, after any space.
    pub(crate) fn operator_follows(&mut self, symbol: &str) -> bool {
        self.skip_space();
        let mut lookahead = self.characters.clone();
        let follows = symbol
            .chars()
            .all(|character| lookahead.next() == Some(character));
        if follows {
            self.characters = lookahead;
        }
        follows
    }
}

/// Returns `left operator right`.
pub fn binary(operator: Operator, left: Expression, right: Expression) -> Expression {
    Expression::Binary {
        operator,
        left: Box::new(left),
        right: Box::new(right),
    }
}
