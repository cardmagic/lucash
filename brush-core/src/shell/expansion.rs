//! Expansion support for shell instances.

use std::borrow::Cow;

use crate::{
    error, expansion, extensions,
    interp::ExecutionParameters,
    variables::{ArrayLiteral, ShellValueLiteral},
};

impl<SE: extensions::ShellExtensions> crate::Shell<SE> {
    /// Returns the current value of the IFS variable, or the default value if it is not set.
    pub fn ifs(&self) -> Cow<'_, str> {
        self.env_var("IFS")
            .filter(|var| var.value().is_set())
            .map_or_else(|| " \t\n".into(), |var| var.value().to_cow_str(self))
    }

    /// Returns the separator that joins the fields of `$*` and `${arr[*]}`: the first
    /// character of IFS, or nothing at all when IFS is empty (an unset IFS is a space).
    pub(crate) fn ifs_joiner(&self) -> String {
        self.ifs()
            .chars()
            .next()
            .map_or_else(String::new, String::from)
    }

    /// Applies basic shell expansion to the provided string.
    ///
    /// # Arguments
    ///
    /// * `s` - The string to expand.
    pub async fn basic_expand_string<S: AsRef<str>>(
        &mut self,
        params: &ExecutionParameters,
        s: S,
    ) -> Result<String, error::Error> {
        let result = expansion::basic_expand_word(self, params, s.as_ref()).await?;
        Ok(result)
    }

    /// Applies full shell expansion and field splitting to the provided string; returns
    /// a sequence of fields.
    ///
    /// # Arguments
    ///
    /// * `s` - The string to expand and split.
    pub async fn full_expand_and_split_string<S: AsRef<str>>(
        &mut self,
        params: &ExecutionParameters,
        s: S,
    ) -> Result<Vec<String>, error::Error> {
        let result = expansion::full_expand_and_split_word(self, params, s.as_ref()).await?;
        Ok(result)
    }

    /// Evaluates each value of a literal as arithmetic, for an assignment to a variable with
    /// the integer attribute. An empty value is 0.
    ///
    /// # Arguments
    ///
    /// * `literal` - The value whose text is evaluated.
    pub fn evaluate_integer_values(
        &mut self,
        literal: &mut ShellValueLiteral,
    ) -> Result<(), error::Error> {
        let values: Vec<&mut String> = match literal {
            ShellValueLiteral::Scalar(value) => vec![value],
            ShellValueLiteral::Array(literal) => {
                literal.0.iter_mut().map(|(_, value)| value).collect()
            }
        };
        for value in values {
            if value.trim().is_empty() {
                "0".clone_into(value);
                continue;
            }
            let expression = brush_parser::arithmetic::parse(value)?;
            *value = self.eval_arithmetic(&expression)?.to_string();
        }
        Ok(())
    }

    /// Evaluates each key of an array literal as arithmetic, in order, for an assignment to
    /// an indexed array.
    ///
    /// # Arguments
    ///
    /// * `params` - The execution parameters to use during evaluation.
    /// * `literal` - The array literal whose keys are evaluated.
    pub async fn evaluate_indexed_keys(
        &mut self,
        params: &ExecutionParameters,
        literal: &mut ArrayLiteral,
    ) -> Result<(), error::Error> {
        for key in literal.0.iter_mut().filter_map(|(key, _)| key.as_mut()) {
            *key = crate::arithmetic::expand_and_eval(self, params, key, false)
                .await?
                .to_string();
        }
        Ok(())
    }

    /// Parses text as the value of a compound assignment, such as `(a "b c" [k]=v)`, and
    /// expands its elements as a compound assignment does. Returns `None` if the text is
    /// not a well-formed compound value.
    ///
    /// # Arguments
    ///
    /// * `params` - The execution parameters to use during expansion.
    /// * `text` - The compound value, with its enclosing parentheses.
    pub async fn expand_compound_assignment_value(
        &mut self,
        params: &ExecutionParameters,
        text: &str,
    ) -> Result<Option<ArrayLiteral>, error::Error> {
        let options = self.parser_options();
        let Some(elements) = brush_parser::word::parse_compound_assignment_value(text, &options)
        else {
            return Ok(None);
        };
        let value = brush_parser::ast::AssignmentValue::Array(elements);
        let brush_parser::ast::AssignmentValue::Array(elements) =
            crate::interp::expand_assignment_value(self, params, &value).await?
        else {
            return Ok(None);
        };
        Ok(Some(ArrayLiteral::new(
            elements
                .into_iter()
                .map(|(key, value)| (key.map(|key| key.value), value.value))
                .collect(),
        )))
    }
}
