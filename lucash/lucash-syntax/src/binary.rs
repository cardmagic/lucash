//! Reads the binary operators of an expression. `!` binds first, then the
//! comparisons, then `&&`, then `||`. A comparison cannot be an operand of
//! a second comparison.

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

const CHAINED: &str = "a comparison cannot be the operand of a second comparison: use parentheses";

impl Parser<'_> {
    /// Reads operands with `||` between them.
    pub(crate) fn or(&mut self) -> Result<Expression, ParseError> {
        let mut left = self.and()?;
        while self.operator_follows("||") {
            left = binary(Operator::Or, left, self.and()?);
        }
        Ok(left)
    }

    fn and(&mut self) -> Result<Expression, ParseError> {
        let mut left = self.comparison()?;
        while self.operator_follows("&&") {
            left = binary(Operator::And, left, self.comparison()?);
        }
        Ok(left)
    }

    fn comparison(&mut self) -> Result<Expression, ParseError> {
        let left = self.unary()?;
        let Some(operator) = self.comparison_operator() else {
            return Ok(left);
        };
        let right = self.unary()?;
        if self.comparison_operator().is_some() {
            return Err(ParseError::new(String::from(CHAINED)));
        }
        Ok(binary(operator, left, right))
    }

    fn comparison_operator(&mut self) -> Option<Operator> {
        COMPARISONS
            .into_iter()
            .find(|(symbol, _operator)| self.operator_follows(symbol))
            .map(|(_symbol, operator)| operator)
    }

    /// Reads the operator if it comes next, after any space.
    fn operator_follows(&mut self, symbol: &str) -> bool {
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

fn binary(operator: Operator, left: Expression, right: Expression) -> Expression {
    Expression::Binary {
        operator,
        left: Box::new(left),
        right: Box::new(right),
    }
}
