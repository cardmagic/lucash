//! Effects: the command substitutions and the calls that an expression
//! runs.
//!
//! The evaluator is synchronous, and brush runs commands asynchronously.
//! So the evaluator asks its names for the value of each effect. Names that
//! cannot run effects give an error. A [`Recorder`] gives the value of each
//! effect that ran. At an effect that did not run yet, the evaluation stops
//! with a pending error. The runtime runs that effect, keeps its value, and
//! evaluates again from the start. Thus each effect runs once, in the order
//! of the evaluation.

use std::cell::Cell;

use crate::{
    evaluate::{EvaluationError, Names},
    value::Value,
};

/// A command substitution or a call in an expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Effect {
    /// `$(command)`: the command runs in a subshell.
    Command(String),
    /// `name(arguments)`: the function or the command runs in the current
    /// shell with the words of the arguments.
    Call {
        /// The name of the function or the command.
        name: String,
        /// The words of the arguments.
        words: Vec<String>,
    },
}

impl Effect {
    /// Returns the error for an effect where nothing can run it.
    pub fn cannot_run(&self) -> EvaluationError {
        EvaluationError::new(match self {
            Self::Command(command) => {
                format!("`$({command})` can run only in the value of a const or var")
            }
            Self::Call { name, .. } => {
                format!("a call of `{name}` can run only in the value of a const or var")
            }
        })
    }
}

/// Names that give the value of each effect that ran, in the order of the
/// evaluation.
pub struct Recorder<'outer> {
    values: &'outer [Value],
    next: Cell<usize>,
    outer: &'outer dyn Names,
}

impl<'outer> Recorder<'outer> {
    /// Gives the values of the effects that ran, in front of the outer
    /// names.
    pub const fn new(values: &'outer [Value], outer: &'outer dyn Names) -> Self {
        Self {
            values,
            next: Cell::new(0),
            outer,
        }
    }
}

impl Names for Recorder<'_> {
    fn value_of(&self, name: &str) -> Option<Value> {
        self.outer.value_of(name)
    }

    fn outcome(&self, effect: &Effect) -> Result<Value, EvaluationError> {
        let index = self.next.get();
        self.next.set(index.saturating_add(1));
        self.values
            .get(index)
            .cloned()
            .ok_or_else(|| EvaluationError::waiting_for(effect.clone()))
    }
}
