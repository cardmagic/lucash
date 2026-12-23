use brush_parser::{
    ParserOptions, arithmetic,
    ast::{ArithmeticExpr, ArithmeticTarget},
    word::{self, Parameter, ParameterExpr, WordPiece, WordPieceWithSource},
};

use crate::expansions;

#[derive(Default)]
pub(super) struct Writes {
    pub names: Vec<String>,
    pub incomplete: bool,
}

pub(super) fn writes(source: &str) -> Writes {
    let mut result = Writes::default();
    result.inspect(source);
    result
}

impl Writes {
    fn inspect(&mut self, source: &str) {
        let expression = arithmetic::parse(source)
            .ok()
            .or_else(|| arithmetic::parse(&self.with_operands(source)?).ok());
        if let Some(expression) = expression {
            collect(expression, &mut self.names);
        } else {
            self.incomplete = true;
        }
    }

    fn with_operands(&mut self, source: &str) -> Option<String> {
        let parts = word::parse(source, &ParserOptions::default()).ok()?;
        self.expansions(&parts);
        let mut expression = String::new();
        for part in parts {
            match part.piece {
                WordPiece::Text(text) => expression.push_str(&text),
                WordPiece::ParameterExpansion(_)
                | WordPiece::CommandSubstitution(_)
                | WordPiece::BackquotedCommandSubstitution(_)
                | WordPiece::ArithmeticExpression(_) => expression.push_str("(0)"),
                WordPiece::DoubleQuotedSequence(_)
                | WordPiece::GettextDoubleQuotedSequence(_)
                | WordPiece::SingleQuotedText(_)
                | WordPiece::AnsiCQuotedText(_)
                | WordPiece::TildeExpansion(_)
                | WordPiece::EscapeSequence(_) => {
                    self.incomplete = true;
                    expression.push_str("(0)");
                }
            }
        }
        Some(expression)
    }

    fn expansions(&mut self, parts: &[WordPieceWithSource]) {
        for part in expansions::all_pieces(parts) {
            if let WordPiece::ArithmeticExpression(inner) = &part.piece {
                self.inspect(&inner.value);
            }
            if let WordPiece::ParameterExpansion(ParameterExpr::AssignDefaultValues {
                parameter,
                indirect: false,
                ..
            }) = &part.piece
            {
                self.assignment(parameter);
            }
            if let Some(value) = expansions::conditional_word(&part.piece) {
                match word::parse(value, &ParserOptions::default()) {
                    Ok(inner) => self.expansions(&inner),
                    Err(_) => self.incomplete = true,
                }
            }
        }
    }

    fn assignment(&mut self, parameter: &Parameter) {
        match parameter {
            Parameter::Named(name) => self.names.push(name.clone()),
            Parameter::NamedWithIndex { name, index } => {
                self.names.push(name.clone());
                self.inspect(index);
            }
            Parameter::NamedWithAllIndices { .. }
            | Parameter::Special(_)
            | Parameter::Positional(_) => {}
        }
    }
}

fn collect(expression: ArithmeticExpr, names: &mut Vec<String>) {
    match expression {
        ArithmeticExpr::Literal(_) | ArithmeticExpr::Reference(ArithmeticTarget::Variable(_)) => {}
        ArithmeticExpr::Reference(ArithmeticTarget::ArrayElement(_, index, _))
        | ArithmeticExpr::UnaryOp(_, index) => collect(*index, names),
        ArithmeticExpr::BinaryOp(_, left, right) => {
            collect(*left, names);
            collect(*right, names);
        }
        ArithmeticExpr::Conditional(condition, yes, no) => {
            collect(*condition, names);
            collect(*yes, names);
            collect(*no, names);
        }
        ArithmeticExpr::Assignment(target, value)
        | ArithmeticExpr::BinaryAssignment(_, target, value) => {
            write_target(target, names);
            collect(*value, names);
        }
        ArithmeticExpr::UnaryAssignment(_, target) => write_target(target, names),
    }
}

fn write_target(target: ArithmeticTarget, names: &mut Vec<String>) {
    match target {
        ArithmeticTarget::Variable(name) => names.push(name),
        ArithmeticTarget::ArrayElement(name, index, _) => {
            names.push(name);
            collect(*index, names);
        }
    }
}
