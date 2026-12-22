//! The walk of a program that keeps its subshells apart, so that the rule
//! for names that are not set can give each subshell its own sets.

use brush_parser::ast::{Command, CompoundList, Program};

use super::{Found, Walker};

/// A part of a program that runs in a subshell, so its assignments do not
/// reach the shell around it.
#[derive(Clone, Copy)]
pub enum Subshell<'program> {
    /// `( … )` or the list of a process substitution.
    List(&'program CompoundList),
    /// A command of a pipeline with two or more commands.
    Command(&'program Command),
}

/// Where the last command of a pipeline runs.
#[derive(Clone, Copy, Default, PartialEq, Eq)]
pub enum LastPipe {
    /// In a subshell, as bash runs it by default.
    #[default]
    Subshell,
    /// In the current shell, as bash runs it after `shopt -s lastpipe`.
    Shell,
}

/// Returns the parts of a program, as `walk` does, but without the
/// subshells, which go into `Found::subshells`.
pub fn walk_scoped(program: &Program, pipeline: LastPipe) -> Found<'_> {
    Walker::apart(pipeline).program(program).found
}

/// Returns the parts of a subshell, without the subshells in it.
pub fn walk_subshell<'program>(
    subshell: &Subshell<'program>,
    pipeline: LastPipe,
) -> Found<'program> {
    let mut walker = Walker::apart(pipeline);
    match subshell {
        Subshell::List(list) => walker.list(list),
        Subshell::Command(command) => walker.command(command),
    }
    walker.found
}
