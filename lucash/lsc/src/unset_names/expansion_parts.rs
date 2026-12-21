//! The parts of a parameter expansion: its name, what it does with the
//! name, and the words and the arithmetic inside it.

use brush_parser::word::{Parameter, ParameterExpr};

/// What a parameter expansion does with its name.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Effect {
    /// It reads the value, such as `$name` or `${#name}`.
    Read,
    /// It sets the name, or it handles an unset name, such as
    /// `${name:=x}`, `${name:-x}`, or `${name:?x}`.
    Set,
}

/// The parts of a parameter expansion that the rule reads.
pub struct Parts<'expression> {
    /// The parameter that the expansion names.
    pub parameter: &'expression Parameter,
    /// `true` for an indirect expansion, such as `${!name}`.
    pub indirect: bool,
    /// What the expansion does with the name.
    pub effect: Effect,
    /// The words in the expansion, such as a default value or a pattern.
    pub words: Vec<&'expression str>,
    /// The arithmetic in the expansion: the offset and the length of a
    /// substring.
    pub arithmetic: Vec<&'expression str>,
}

impl<'expression> Parts<'expression> {
    /// Returns the parts of a direct expansion with no words inside.
    const fn new(parameter: &'expression Parameter, effect: Effect) -> Self {
        Self {
            parameter,
            indirect: false,
            effect,
            words: Vec::new(),
            arithmetic: Vec::new(),
        }
    }

    fn with_words(mut self, words: &[&'expression Option<String>]) -> Self {
        self.words = words.iter().filter_map(|word| word.as_deref()).collect();
        self
    }
}

/// Returns the name of a named parameter, and the text of its index.
pub const fn named(parameter: &Parameter) -> (Option<&str>, Option<&str>) {
    match parameter {
        Parameter::Named(name) | Parameter::NamedWithAllIndices { name, .. } => {
            (Some(name.as_str()), None)
        }
        Parameter::NamedWithIndex { name, index } => (Some(name.as_str()), Some(index.as_str())),
        Parameter::Positional(_) | Parameter::Special(_) => (None, None),
    }
}

/// Returns the parts of an expansion with a name. A list of names, such as
/// `${!prefix*}`, and a list of keys, `${!name[@]}`, give `None`.
pub fn parts(expression: &ParameterExpr) -> Option<Parts<'_>> {
    match expression {
        ParameterExpr::Parameter {
            parameter,
            indirect,
        }
        | ParameterExpr::ParameterLength {
            parameter,
            indirect,
        }
        | ParameterExpr::Transform {
            parameter,
            indirect,
            ..
        } => Some(Parts {
            indirect: *indirect,
            ..Parts::new(parameter, Effect::Read)
        }),
        ParameterExpr::UseDefaultValues { .. }
        | ParameterExpr::AssignDefaultValues { .. }
        | ParameterExpr::IndicateErrorIfNullOrUnset { .. }
        | ParameterExpr::UseAlternativeValue { .. } => handled_parts(expression),
        ParameterExpr::RemoveSmallestSuffixPattern { .. }
        | ParameterExpr::RemoveLargestSuffixPattern { .. }
        | ParameterExpr::RemoveSmallestPrefixPattern { .. }
        | ParameterExpr::RemoveLargestPrefixPattern { .. }
        | ParameterExpr::UppercaseFirstChar { .. }
        | ParameterExpr::UppercasePattern { .. }
        | ParameterExpr::LowercaseFirstChar { .. }
        | ParameterExpr::LowercasePattern { .. } => pattern_parts(expression),
        ParameterExpr::ReplaceSubstring { .. } | ParameterExpr::Substring { .. } => {
            changed_parts(expression)
        }
        ParameterExpr::VariableNames { .. } | ParameterExpr::MemberKeys { .. } => None,
    }
}

/// Returns the parts of an expansion that handles an unset name, such as
/// `${name:-x}`, or that sets it, such as `${name:=x}`.
fn handled_parts(expression: &ParameterExpr) -> Option<Parts<'_>> {
    let (ParameterExpr::UseDefaultValues {
        parameter,
        indirect,
        default_value: word,
        ..
    }
    | ParameterExpr::AssignDefaultValues {
        parameter,
        indirect,
        default_value: word,
        ..
    }
    | ParameterExpr::IndicateErrorIfNullOrUnset {
        parameter,
        indirect,
        error_message: word,
        ..
    }
    | ParameterExpr::UseAlternativeValue {
        parameter,
        indirect,
        alternative_value: word,
        ..
    }) = expression
    else {
        return None;
    };
    Some(
        Parts {
            indirect: *indirect,
            ..Parts::new(parameter, Effect::Set)
        }
        .with_words(&[word]),
    )
}

/// Returns the parts of an expansion that removes a pattern, such as
/// `${name%x}`, or that changes the case, such as `${name^^}`.
fn pattern_parts(expression: &ParameterExpr) -> Option<Parts<'_>> {
    let (ParameterExpr::RemoveSmallestSuffixPattern {
        parameter,
        indirect,
        pattern,
    }
    | ParameterExpr::RemoveLargestSuffixPattern {
        parameter,
        indirect,
        pattern,
    }
    | ParameterExpr::RemoveSmallestPrefixPattern {
        parameter,
        indirect,
        pattern,
    }
    | ParameterExpr::RemoveLargestPrefixPattern {
        parameter,
        indirect,
        pattern,
    }) = expression
    else {
        return case_parts(expression);
    };
    Some(
        Parts {
            indirect: *indirect,
            ..Parts::new(parameter, Effect::Read)
        }
        .with_words(&[pattern]),
    )
}

/// Returns the parts of an expansion that changes the case, such as
/// `${name^^}` or `${name,}`.
fn case_parts(expression: &ParameterExpr) -> Option<Parts<'_>> {
    let (ParameterExpr::UppercaseFirstChar {
        parameter,
        indirect,
        pattern,
    }
    | ParameterExpr::UppercasePattern {
        parameter,
        indirect,
        pattern,
    }
    | ParameterExpr::LowercaseFirstChar {
        parameter,
        indirect,
        pattern,
    }
    | ParameterExpr::LowercasePattern {
        parameter,
        indirect,
        pattern,
    }) = expression
    else {
        return None;
    };
    Some(
        Parts {
            indirect: *indirect,
            ..Parts::new(parameter, Effect::Read)
        }
        .with_words(&[pattern]),
    )
}

/// Returns the parts of a replacement, such as `${name/x/y}`, or of a
/// substring, such as `${name:1:2}`.
fn changed_parts(expression: &ParameterExpr) -> Option<Parts<'_>> {
    if let ParameterExpr::ReplaceSubstring {
        parameter,
        indirect,
        pattern,
        replacement,
        ..
    } = expression
    {
        let mut parts = Parts {
            indirect: *indirect,
            ..Parts::new(parameter, Effect::Read)
        };
        parts.words = std::iter::once(pattern.as_str())
            .chain(replacement.as_deref())
            .collect();
        return Some(parts);
    }
    let ParameterExpr::Substring {
        parameter,
        indirect,
        offset,
        length,
    } = expression
    else {
        return None;
    };
    let mut parts = Parts {
        indirect: *indirect,
        ..Parts::new(parameter, Effect::Read)
    };
    parts.arithmetic = std::iter::once(&offset.value)
        .chain(length.as_ref().map(|length| &length.value))
        .map(String::as_str)
        .collect();
    Some(parts)
}
