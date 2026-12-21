use brush_parser::{
    ParserOptions, arithmetic,
    ast::{ArithmeticExpr, ArithmeticTarget},
    word::{self, WordPiece},
};

use crate::expansions;

pub(super) fn writes(source: &str) -> Option<Vec<String>> {
    let mut names = Vec::new();
    let expression = arithmetic::parse(source)
        .ok()
        .or_else(|| arithmetic::parse(&with_operands(source, &mut names)?).ok())?;
    collect(expression, &mut names);
    Some(names)
}

fn with_operands(source: &str, names: &mut Vec<String>) -> Option<String> {
    let mut expression = String::new();
    for part in word::parse(source, &ParserOptions::default()).ok()? {
        match part.piece {
            WordPiece::Text(text) => expression.push_str(&text),
            WordPiece::ParameterExpansion(_) => {
                parameter_writes(&part.piece, names)?;
                expression.push_str("(0)");
            }
            WordPiece::CommandSubstitution(_) | WordPiece::BackquotedCommandSubstitution(_) => {
                expression.push_str("(0)");
            }
            WordPiece::ArithmeticExpression(inner) => {
                expression.push('(');
                expression.push_str(&with_operands(&inner.value, names)?);
                expression.push(')');
            }
            WordPiece::DoubleQuotedSequence(_)
            | WordPiece::GettextDoubleQuotedSequence(_)
            | WordPiece::SingleQuotedText(_)
            | WordPiece::AnsiCQuotedText(_)
            | WordPiece::TildeExpansion(_)
            | WordPiece::EscapeSequence(_) => return None,
        }
    }
    Some(expression)
}

fn parameter_writes(piece: &WordPiece, names: &mut Vec<String>) -> Option<()> {
    let Some(value) = expansions::conditional_word(piece) else {
        return Some(());
    };
    let parts = word::parse(value, &ParserOptions::default()).ok()?;
    for part in expansions::all_pieces(&parts) {
        if let WordPiece::ArithmeticExpression(inner) = &part.piece {
            names.extend(writes(&inner.value)?);
        } else if let WordPiece::ParameterExpansion(_) = &part.piece {
            parameter_writes(&part.piece, names)?;
        }
    }
    Some(())
}

fn collect(expression: ArithmeticExpr, names: &mut Vec<String>) {
    match expression {
        ArithmeticExpr::Literal(_) | ArithmeticExpr::Reference(ArithmeticTarget::Variable(_)) => {}
        ArithmeticExpr::Reference(ArithmeticTarget::ArrayElement(_, index))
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
        ArithmeticTarget::ArrayElement(name, index) => {
            names.push(name);
            collect(*index, names);
        }
    }
}
