//! Lucash types on shell variables: each assignment to a variable with a
//! type tag goes through the value check that the `lucash` binary sets.

use std::sync::OnceLock;

use super::type_errors::type_error;
use crate::{
    error,
    variables::{ShellValue, ShellVariable},
};

/// Checks a new value against a type tag, and returns the error message.
pub type ValueCheck = fn(tag: &str, value: &ShellValue) -> Result<(), String>;

static VALUE_CHECK: OnceLock<ValueCheck> = OnceLock::new();

/// Sets the value check of this process. Returns `false` if one was set.
pub fn set_value_check(check: ValueCheck) -> bool {
    VALUE_CHECK.set(check).is_ok()
}

/// Checks a value against a type tag. A failed check is a fatal error.
pub fn check_value(tag: &str, value: &ShellValue) -> Result<(), error::Error> {
    let check = VALUE_CHECK.get().map_or(Ok(()), |check| check(tag, value));
    check.map_err(type_error)
}

/// Runs an update on a copy of a typed variable, and keeps the copy only if
/// its new value has the type.
pub(crate) fn checked_update(
    variable: &mut ShellVariable,
    update: impl FnOnce(&mut ShellVariable) -> Result<(), error::Error>,
) -> Result<(), error::Error> {
    let Some(tag) = variable.take_lucash_type() else {
        return update(variable);
    };
    let mut copy = variable.clone();
    let result = update(&mut copy).and_then(|()| check_value(&tag, copy.value()));
    if result.is_ok() {
        *variable = copy;
    }
    variable.set_lucash_type(Some(tag));
    result
}
