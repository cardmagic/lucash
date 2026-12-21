//! The built-in methods of lucash values. The methods have the names and
//! the meaning of the TypeScript methods, but no method changes its value:
//! each gives a new value. The table of `lucash_syntax::members` decides
//! which methods a value has, so lsc and the runtime agree.

use lucash_syntax::{expression::Expression, members};

use crate::{
    array_methods,
    arrows::Arrow,
    evaluate::{EvaluationError, Names, evaluate},
    text_methods,
    value::Value,
};

/// Calls a method on a value.
pub fn call(
    receiver: Value,
    method: &str,
    arguments: &[Expression],
    names: &dyn Names,
) -> Result<Value, EvaluationError> {
    let call = MethodCall {
        method,
        arguments,
        names,
    };
    let Some(kind) = receiver.member_kind() else {
        return Err(EvaluationError::new(format!(
            "null has no method `{method}`: use `?.`"
        )));
    };
    if let Some(message) = members::method_error(kind, method) {
        return Err(EvaluationError::new(message));
    }
    match receiver {
        Value::Array(elements) => array_methods::call(elements, &call),
        Value::Text(text) => text_methods::string_call(&text, &call),
        Value::Record(entries) => text_methods::record_call(entries, &call),
        other @ (Value::Null | Value::Number(_) | Value::Boolean(_)) => {
            Err(call.unknown(other.kind()))
        }
    }
}

/// A call of a built-in method: its name, its arguments, and the names
/// that its arguments can use.
pub struct MethodCall<'call> {
    /// The name of the method.
    pub method: &'call str,
    /// The arguments, in source order.
    pub arguments: &'call [Expression],
    /// The names that the arguments can use.
    pub names: &'call dyn Names,
}

impl MethodCall<'_> {
    /// Returns the error for a method that a value of the kind does not
    /// have.
    pub fn unknown(&self, kind: &str) -> EvaluationError {
        EvaluationError::new(members::unknown_method(kind, self.method))
    }

    /// Returns the error for arguments that the method does not take.
    pub fn needs(&self, what: &str) -> EvaluationError {
        EvaluationError::new(format!("`{}` needs {what}", self.method))
    }

    /// Returns an error if the call has arguments.
    pub fn no_arguments(&self) -> Result<(), EvaluationError> {
        if self.arguments.is_empty() {
            return Ok(());
        }
        Err(EvaluationError::new(format!(
            "`{}` takes no arguments",
            self.method
        )))
    }

    /// Returns the value of each argument. More than `most` arguments is
    /// an error.
    pub fn values(&self, most: usize) -> Result<Vec<Value>, EvaluationError> {
        if self.arguments.len() > most {
            return Err(EvaluationError::new(format!(
                "`{}` takes at most {most} arguments, but it has {}",
                self.method,
                self.arguments.len()
            )));
        }
        self.arguments
            .iter()
            .map(|argument| evaluate(argument, self.names))
            .collect()
    }

    /// Returns the value of the only argument.
    pub fn value(&self) -> Result<Value, EvaluationError> {
        let [argument] = self.arguments else {
            return Err(self.needs("one argument"));
        };
        evaluate(argument, self.names)
    }

    /// Returns the text of the only argument, which must be a string.
    pub fn text(&self) -> Result<String, EvaluationError> {
        match self.value()? {
            Value::Text(text) => Ok(text),
            other @ (Value::Number(_)
            | Value::Boolean(_)
            | Value::Null
            | Value::Array(_)
            | Value::Record(_)) => {
                Err(self.needs(&format!("a string, but the argument is {}", other.kind())))
            }
        }
    }

    /// Returns the text of an optional argument, which must be a string.
    pub fn optional_text(&self) -> Result<Option<String>, EvaluationError> {
        if self.arguments.is_empty() {
            return Ok(None);
        }
        self.text().map(Some)
    }

    /// Returns the only argument, which must be an arrow function.
    pub fn arrow(&self) -> Result<Arrow<'_>, EvaluationError> {
        let [argument] = self.arguments else {
            return Err(self.needs("one arrow function"));
        };
        Arrow::of(argument, self.method)
    }
}
