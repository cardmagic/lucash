//! The built-in members of lucash values.
//!
//! The table gives the methods of each kind of value, its properties, and
//! the error for a member that a value does not have. The runtime and lsc
//! read this one table, so lsc reports the same error before a run that
//! the runtime reports during the run.

/// The property of a string and of an array: the number of characters or
/// of elements.
pub const LENGTH: &str = "length";

const STRING_METHODS: [&str; 7] = [
    "startsWith",
    "endsWith",
    "includes",
    "split",
    "trim",
    "toUpperCase",
    "toLowerCase",
];

const ARRAY_METHODS: [&str; 11] = [
    "map", "filter", "reduce", "find", "some", "every", "includes", "join", "slice", "sort", "each",
];

const RECORD_METHODS: [&str; 3] = ["keys", "values", "entries"];

/// A kind of value that can have members. `null` has no members.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    /// Text.
    String,
    /// A number.
    Number,
    /// `true` or `false`.
    Boolean,
    /// An array.
    Array,
    /// A record. Its keys are its fields.
    Record,
}

impl Kind {
    /// Names a value of the kind, for error messages: `a string`.
    pub const fn noun(self) -> &'static str {
        match self {
            Self::String => "a string",
            Self::Number => "a number",
            Self::Boolean => "a boolean",
            Self::Array => "an array",
            Self::Record => "a record",
        }
    }

    /// Returns the built-in methods of a value of the kind.
    pub const fn methods(self) -> &'static [&'static str] {
        match self {
            Self::String => &STRING_METHODS,
            Self::Array => &ARRAY_METHODS,
            Self::Record => &RECORD_METHODS,
            Self::Number | Self::Boolean => &[],
        }
    }

    /// Returns `true` if a value of the kind has the built-in method.
    pub fn has_method(self, method: &str) -> bool {
        self.methods().contains(&method)
    }
}

/// Returns the error for a call of a method that a value of the kind does
/// not have, or `None` if the value has the method.
pub fn method_error(kind: Kind, method: &str) -> Option<String> {
    (!kind.has_method(method)).then(|| unknown_method(kind.noun(), method))
}

/// Returns the error for a read of a property that a value of the kind
/// does not have, or `None` if the value has it.
///
/// A string and an array have only `length`. A record gives no error: a
/// key that it does not have gives `null`.
pub fn property_error(kind: Kind, key: &str) -> Option<String> {
    let has_property = match kind {
        Kind::String | Kind::Array => key == LENGTH,
        Kind::Record => true,
        Kind::Number | Kind::Boolean => false,
    };
    (!has_property).then(|| unknown_property(kind.noun(), key))
}

/// Returns the error for a method that a value does not have. `noun` names
/// the value. A call of `length` gets a hint, because `length` is a
/// property.
pub fn unknown_method(noun: &str, method: &str) -> String {
    if method == LENGTH {
        return String::from("`length` is a property: use `.length` without parentheses");
    }
    format!("{noun} has no method `{method}`")
}

/// Returns the error for a property that a value does not have. `noun`
/// names the value.
pub fn unknown_property(noun: &str, key: &str) -> String {
    format!("{noun} has no property `{key}`")
}
