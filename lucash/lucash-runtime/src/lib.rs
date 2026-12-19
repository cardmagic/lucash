//! Builtins that run translated lucash code.

use std::collections::HashMap;

use brush_core::builtins::Registration;

mod check_argument;
mod declare;
mod evaluate;
mod methods;
mod shell_names;
mod type_check;
mod value;

#[cfg(test)]
mod method_tests;
#[cfg(test)]
mod tests;

/// Returns the builtins that translated lucash code calls.
pub fn builtins<SE: brush_core::ShellExtensions>() -> HashMap<String, Registration<SE>> {
    HashMap::from([
        (
            String::from("__lucash_check_argument"),
            Registration::of::<check_argument::CheckArgument>().hidden(),
        ),
        (
            String::from("__lucash_declare"),
            Registration::of::<declare::Declare>().hidden(),
        ),
    ])
}
