//! Finds each simple command in a bash program, at any depth.

use brush_parser::ast::{
    AndOr, AndOrList, Command, CompoundCommand, CompoundList, CompoundListItem, IfClauseCommand,
    Pipeline, Program, SimpleCommand,
};

/// Returns each simple command in the program, in source order.
pub fn simple_commands(program: &Program) -> Vec<&SimpleCommand> {
    let mut commands = Commands::default();
    for list in &program.complete_commands {
        commands.list(list);
    }
    commands.found
}

#[derive(Default)]
struct Commands<'program> {
    found: Vec<&'program SimpleCommand>,
}

impl<'program> Commands<'program> {
    fn list(&mut self, list: &'program CompoundList) {
        for CompoundListItem(and_or, _separator) in &list.0 {
            self.and_or(and_or);
        }
    }

    fn and_or(&mut self, and_or: &'program AndOrList) {
        self.pipeline(&and_or.first);
        for next in &and_or.additional {
            match next {
                AndOr::And(pipeline) | AndOr::Or(pipeline) => self.pipeline(pipeline),
            }
        }
    }

    fn pipeline(&mut self, pipeline: &'program Pipeline) {
        for command in &pipeline.seq {
            match command {
                Command::Simple(simple) => self.found.push(simple),
                Command::Compound(compound, _redirects) => self.compound(compound),
                Command::Function(definition) => self.compound(&definition.body.0),
            }
        }
    }

    fn compound(&mut self, compound: &'program CompoundCommand) {
        match compound {
            CompoundCommand::BraceGroup(group) => self.list(&group.list),
            CompoundCommand::Subshell(subshell) => self.list(&subshell.list),
            CompoundCommand::ForClause(clause) => self.list(&clause.body.list),
            CompoundCommand::ArithmeticForClause(clause) => self.list(&clause.body.list),
            CompoundCommand::WhileClause(clause) | CompoundCommand::UntilClause(clause) => {
                self.list(&clause.0);
                self.list(&clause.1.list);
            }
            CompoundCommand::IfClause(clause) => self.if_clause(clause),
            CompoundCommand::CaseClause(clause) => {
                for list in clause.cases.iter().filter_map(|item| item.cmd.as_ref()) {
                    self.list(list);
                }
            }
            CompoundCommand::Arithmetic(_)
            | CompoundCommand::Coprocess(_)
            | CompoundCommand::ExtendedTest(_) => {}
        }
    }

    fn if_clause(&mut self, clause: &'program IfClauseCommand) {
        self.list(&clause.condition);
        self.list(&clause.then);
        for other in clause.elses.iter().flatten() {
            if let Some(condition) = &other.condition {
                self.list(condition);
            }
            self.list(&other.body);
        }
    }
}
