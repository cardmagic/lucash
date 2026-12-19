//! Finds the commands, the function definitions, the loops, the tests, the
//! `case` commands, and the redirects of a bash program, at any depth. It
//! also looks inside process substitutions.

use brush_parser::ast::{
    AndOr, AndOrList, CaseClauseCommand, Command, CommandPrefixOrSuffixItem, CompoundCommand,
    CompoundList, CompoundListItem, ExtendedTestExprCommand, ForClauseCommand, FunctionDefinition,
    IfClauseCommand, IoFileRedirectTarget, IoRedirect, Pipeline, Program, RedirectList,
    SimpleCommand,
};

/// Returns the parts of the program that the checks read, in source order.
pub fn walk(program: &Program) -> Found<'_> {
    let mut found = Found::default();
    for list in &program.complete_commands {
        found.list(list);
    }
    found
}

/// Returns the parts of the body of one function, in source order.
pub fn walk_function(definition: &FunctionDefinition) -> Found<'_> {
    let mut found = Found::default();
    found.compound(&definition.body.0);
    found
}

/// The parts of a program that the checks read.
#[derive(Default)]
pub struct Found<'program> {
    /// Each simple command, in source order.
    pub commands: Vec<&'program SimpleCommand>,
    /// Each function definition, in source order.
    pub functions: Vec<&'program FunctionDefinition>,
    /// Each `for … in` loop, in source order.
    pub loops: Vec<&'program ForClauseCommand>,
    /// Each `[[ … ]]` test, in source order.
    pub tests: Vec<&'program ExtendedTestExprCommand>,
    /// Each `case` command, in source order.
    pub cases: Vec<&'program CaseClauseCommand>,
    /// Each redirect, in source order.
    pub redirects: Vec<&'program IoRedirect>,
}

impl<'program> Found<'program> {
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
                Command::Simple(simple) => self.simple(simple),
                Command::Compound(compound, redirects) => {
                    self.compound(compound);
                    self.redirect_list(redirects.as_ref());
                }
                Command::Function(definition) => {
                    self.functions.push(definition);
                    self.compound(&definition.body.0);
                    self.redirect_list(definition.body.1.as_ref());
                }
            }
        }
    }

    fn simple(&mut self, command: &'program SimpleCommand) {
        self.commands.push(command);
        let prefix = command.prefix.iter().flat_map(|prefix| prefix.0.iter());
        let suffix = command.suffix.iter().flat_map(|suffix| suffix.0.iter());
        for item in prefix.chain(suffix) {
            match item {
                CommandPrefixOrSuffixItem::IoRedirect(redirect) => self.redirect(redirect),
                CommandPrefixOrSuffixItem::ProcessSubstitution(_kind, subshell) => {
                    self.list(&subshell.list);
                }
                CommandPrefixOrSuffixItem::Word(_)
                | CommandPrefixOrSuffixItem::AssignmentWord(..) => {}
            }
        }
    }

    fn redirect_list(&mut self, list: Option<&'program RedirectList>) {
        for redirect in list.iter().flat_map(|list| list.0.iter()) {
            self.redirect(redirect);
        }
    }

    fn redirect(&mut self, redirect: &'program IoRedirect) {
        self.redirects.push(redirect);
        if let IoRedirect::File(
            _fd,
            _kind,
            IoFileRedirectTarget::ProcessSubstitution(_, subshell),
        ) = redirect
        {
            self.list(&subshell.list);
        }
    }

    fn compound(&mut self, compound: &'program CompoundCommand) {
        match compound {
            CompoundCommand::BraceGroup(group) => self.list(&group.list),
            CompoundCommand::Subshell(subshell) => self.list(&subshell.list),
            CompoundCommand::ForClause(clause) => {
                self.loops.push(clause);
                self.list(&clause.body.list);
            }
            CompoundCommand::ArithmeticForClause(clause) => self.list(&clause.body.list),
            CompoundCommand::WhileClause(clause) | CompoundCommand::UntilClause(clause) => {
                self.list(&clause.0);
                self.list(&clause.1.list);
            }
            CompoundCommand::IfClause(clause) => self.if_clause(clause),
            CompoundCommand::CaseClause(clause) => {
                self.cases.push(clause);
                for list in clause.cases.iter().filter_map(|item| item.cmd.as_ref()) {
                    self.list(list);
                }
            }
            CompoundCommand::ExtendedTest(test) => self.tests.push(test),
            CompoundCommand::Arithmetic(_) | CompoundCommand::Coprocess(_) => {}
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
