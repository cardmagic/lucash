//! Arrow functions in the arguments of a method: each parameter gets a
//! value in front of the names of the outer scope.

use lucash_syntax::expression::Expression;

use crate::{
    effects::Effect,
    evaluate::{EvaluationError, Names, evaluate},
    value::Value,
};

/// An arrow function that a method calls.
pub struct Arrow<'expression> {
    method: &'expression str,
    parameters: &'expression [String],
    body: &'expression Expression,
}

impl<'expression> Arrow<'expression> {
    /// Returns the arrow function of an argument. Another argument is an
    /// error that names the method.
    pub fn of(
        argument: &'expression Expression,
        method: &'expression str,
    ) -> Result<Self, EvaluationError> {
        let Expression::Arrow { parameters, body } = argument else {
            return Err(EvaluationError::new(format!(
                "`{method}` needs one arrow function"
            )));
        };
        Ok(Self {
            method,
            parameters,
            body,
        })
    }

    /// Calls the function. Each parameter gets the value at its position,
    /// so a function can leave out the last values. A function with more
    /// parameters than values is an error.
    pub fn call(&self, values: Vec<Value>, names: &dyn Names) -> Result<Value, EvaluationError> {
        if self.parameters.len() > values.len() {
            return Err(EvaluationError::new(format!(
                "the function of `{}` takes at most {} parameters, but it has {}",
                self.method,
                values.len(),
                self.parameters.len()
            )));
        }
        let scope = Scope {
            values: self
                .parameters
                .iter()
                .map(String::as_str)
                .zip(values)
                .collect(),
            outer: names,
        };
        evaluate(self.body, &scope)
    }

    /// Calls the function and returns its boolean. Another value is an
    /// error, because lucash does not change a value into a boolean.
    pub fn test(&self, values: Vec<Value>, names: &dyn Names) -> Result<bool, EvaluationError> {
        match self.call(values, names)? {
            Value::Boolean(flag) => Ok(flag),
            other @ (Value::Text(_)
            | Value::Number(_)
            | Value::Null
            | Value::Array(_)
            | Value::Record(_)) => Err(EvaluationError::new(format!(
                "the function of `{}` must give a boolean, but it gives {}",
                self.method,
                other.kind()
            ))),
        }
    }
}

/// Names bound to values, in front of the names of an outer scope.
struct Scope<'outer> {
    values: Vec<(&'outer str, Value)>,
    outer: &'outer dyn Names,
}

impl Names for Scope<'_> {
    fn value_of(&self, name: &str) -> Option<Value> {
        self.values
            .iter()
            .find(|(known, _value)| *known == name)
            .map_or_else(
                || self.outer.value_of(name),
                |(_name, value)| Some(value.clone()),
            )
    }

    fn outcome(&self, effect: &Effect) -> Result<Value, EvaluationError> {
        self.outer.outcome(effect)
    }
}
