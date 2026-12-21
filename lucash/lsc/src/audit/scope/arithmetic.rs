use brush_parser::{
    arithmetic,
    ast::{ArithmeticExpr, ArithmeticForClauseCommand, ArithmeticTarget},
};

pub(super) fn writes(clause: &ArithmeticForClauseCommand) -> Vec<String> {
    let mut names = Vec::new();
    for header in [&clause.initializer, &clause.condition, &clause.updater]
        .into_iter()
        .flatten()
    {
        if let Ok(expression) = arithmetic::parse(&header.value) {
            collect(expression, &mut names);
        }
    }
    names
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
