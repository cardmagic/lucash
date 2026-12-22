//! Finds the commands, the function definitions, the loops, the tests, the
//! `case` commands, the redirects, and the arithmetic commands of a bash
//! program, at any depth. It also looks inside process substitutions.

use brush_parser::SourceSpan;
use brush_parser::ast::{
    AndOr, AndOrList, CaseClauseCommand, Command, CommandPrefixOrSuffixItem, CompoundCommand,
    CompoundList, CompoundListItem, ExtendedTestExprCommand, ForClauseCommand, FunctionDefinition,
    IfClauseCommand, IoFileRedirectTarget, IoRedirect, Pipeline, Program, RedirectList,
    SeparatorOperator, SimpleCommand, UnexpandedArithmeticExpr,
};

/// Returns the parts of the program that the checks read, in source order.
pub fn walk(program: &Program) -> Found<'_> {
    Walker::default().program(program).found
}

/// Returns the parts of the body of one function, in source order.
pub fn walk_function(definition: &FunctionDefinition) -> Found<'_> {
    Walker::default().body(definition).found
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
    /// The expression of each `(( … ))` command and each part of a
    /// `for (( … ))` loop, with the place of its command.
    pub arithmetic: Vec<(&'program UnexpandedArithmeticExpr, &'program SourceSpan)>,
    /// Each subshell that the walk did not enter. Only `walk_scoped` and
    /// `walk_subshell` keep subshells apart.
    pub subshells: Vec<Subshell<'program>>,
}

/// A part of a program that runs in a subshell, so its assignments do not
/// reach the shell around it.
#[derive(Clone, Copy)]
pub enum Subshell<'program> {
    /// `( … )` or the list of a process substitution.
    List(&'program CompoundList),
    /// A command of a pipeline with two or more commands.
    Command(&'program Command),
}

/// Returns the parts of a program, as `walk` does, but without the
/// subshells, which go into `Found::subshells`.
pub fn walk_scoped(program: &Program) -> Found<'_> {
    Walker::apart().program(program).found
}

/// Returns the parts of a subshell, without the subshells in it.
pub fn walk_subshell<'program>(subshell: &Subshell<'program>) -> Found<'program> {
    let mut walker = Walker::apart();
    match subshell {
        Subshell::List(list) => walker.list(list),
        Subshell::Command(command) => walker.command(command),
    }
    walker.found
}

#[derive(Default)]
struct Walker<'program> {
    found: Found<'program>,
    current_scope_only: bool,
    /// `true` to keep each subshell apart, in `Found::subshells`.
    apart: bool,
    scope: Vec<ScopeItem<'program>>,
}

pub enum ScopeItem<'program> {
    Command(&'program SimpleCommand),
    Function(&'program FunctionDefinition),
    Loop(&'program ForClauseCommand),
    Arithmetic(&'program UnexpandedArithmeticExpr, &'program SourceSpan),
}

pub fn script_scope(program: &Program) -> Vec<ScopeItem<'_>> {
    Walker::single_scope().program(program).scope
}

pub fn function_scope(definition: &FunctionDefinition) -> Vec<ScopeItem<'_>> {
    Walker::single_scope().body(definition).scope
}

impl<'program> Walker<'program> {
    fn single_scope() -> Self {
        Self {
            current_scope_only: true,
            ..Self::default()
        }
    }

    fn apart() -> Self {
        Self {
            apart: true,
            ..Self::default()
        }
    }

    fn program(mut self, program: &'program Program) -> Self {
        for list in &program.complete_commands {
            self.list(list);
        }
        self
    }

    fn body(mut self, definition: &'program FunctionDefinition) -> Self {
        self.compound(&definition.body.0);
        self
    }

    fn list(&mut self, list: &'program CompoundList) {
        for CompoundListItem(and_or, separator) in &list.0 {
            if self.current_scope_only && matches!(separator, SeparatorOperator::Async) {
                continue;
            }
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
        if self.current_scope_only && pipeline.seq.len() > 1 {
            return;
        }
        if self.apart && pipeline.seq.len() > 1 {
            let commands = pipeline.seq.iter().map(Subshell::Command);
            self.found.subshells.extend(commands);
            return;
        }
        for command in &pipeline.seq {
            self.command(command);
        }
    }

    fn command(&mut self, command: &'program Command) {
        match command {
            Command::Simple(simple) => self.simple(simple),
            Command::Compound(compound, redirects) => {
                self.compound(compound);
                self.redirect_list(redirects.as_ref());
            }
            Command::Function(definition) => self.function(definition),
        }
    }

    fn function(&mut self, definition: &'program FunctionDefinition) {
        if self.current_scope_only {
            self.scope.push(ScopeItem::Function(definition));
            return;
        }
        self.found.functions.push(definition);
        self.compound(&definition.body.0);
        self.redirect_list(definition.body.1.as_ref());
    }

    fn simple(&mut self, command: &'program SimpleCommand) {
        if self.current_scope_only {
            self.scope.push(ScopeItem::Command(command));
            return;
        }
        self.found.commands.push(command);
        let prefix = command.prefix.iter().flat_map(|prefix| prefix.0.iter());
        let suffix = command.suffix.iter().flat_map(|suffix| suffix.0.iter());
        for item in prefix.chain(suffix) {
            match item {
                CommandPrefixOrSuffixItem::IoRedirect(redirect) => self.redirect(redirect),
                CommandPrefixOrSuffixItem::ProcessSubstitution(_kind, subshell) => {
                    self.subshell(&subshell.list);
                }
                CommandPrefixOrSuffixItem::Word(_)
                | CommandPrefixOrSuffixItem::AssignmentWord(..) => {}
            }
        }
    }

    fn subshell(&mut self, list: &'program CompoundList) {
        if self.apart {
            self.found.subshells.push(Subshell::List(list));
        } else if !self.current_scope_only {
            self.list(list);
        }
    }

    fn redirect_list(&mut self, list: Option<&'program RedirectList>) {
        for redirect in list.iter().flat_map(|list| list.0.iter()) {
            self.redirect(redirect);
        }
    }

    fn redirect(&mut self, redirect: &'program IoRedirect) {
        self.found.redirects.push(redirect);
        if let IoRedirect::File(
            _fd,
            _kind,
            IoFileRedirectTarget::ProcessSubstitution(_, subshell),
        ) = redirect
        {
            self.subshell(&subshell.list);
        }
    }

    fn compound(&mut self, compound: &'program CompoundCommand) {
        match compound {
            CompoundCommand::BraceGroup(group) => self.list(&group.list),
            CompoundCommand::Subshell(subshell) => self.subshell(&subshell.list),
            CompoundCommand::ForClause(clause) => {
                if self.current_scope_only {
                    self.scope.push(ScopeItem::Loop(clause));
                } else {
                    self.found.loops.push(clause);
                }
                self.list(&clause.body.list);
            }
            CompoundCommand::ArithmeticForClause(clause) => {
                self.arithmetic(clause.initializer.as_ref(), &clause.loc);
                self.arithmetic(clause.condition.as_ref(), &clause.loc);
                self.list(&clause.body.list);
                self.arithmetic(clause.updater.as_ref(), &clause.loc);
            }
            CompoundCommand::WhileClause(clause) | CompoundCommand::UntilClause(clause) => {
                self.list(&clause.0);
                self.list(&clause.1.list);
            }
            CompoundCommand::IfClause(clause) => self.if_clause(clause),
            CompoundCommand::CaseClause(clause) => {
                self.found.cases.push(clause);
                for list in clause.cases.iter().filter_map(|item| item.cmd.as_ref()) {
                    self.list(list);
                }
            }
            CompoundCommand::ExtendedTest(test) => self.found.tests.push(test),
            CompoundCommand::Arithmetic(command) => {
                self.arithmetic(Some(&command.expr), &command.loc);
            }
            CompoundCommand::Coprocess(_) => {}
        }
    }

    fn arithmetic(
        &mut self,
        expression: Option<&'program UnexpandedArithmeticExpr>,
        location: &'program SourceSpan,
    ) {
        let Some(expression) = expression else {
            return;
        };
        if self.current_scope_only {
            self.scope.push(ScopeItem::Arithmetic(expression, location));
        } else {
            self.found.arithmetic.push((expression, location));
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
