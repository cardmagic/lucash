//! Builtins that run translated lucash code.

use std::collections::HashMap;

use brush_core::builtins::Registration;

mod check_argument;
mod declare;
mod evaluate;
mod import;
mod import_plan;
mod methods;
mod modules;
mod operators;
mod shell_names;
mod type_check;
mod value;

#[cfg(test)]
mod import_tests;
#[cfg(test)]
mod method_tests;
#[cfg(test)]
mod module_tests;
#[cfg(test)]
mod operator_tests;
#[cfg(test)]
mod template_tests;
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
        (
            String::from("__lucash_export"),
            Registration::of::<import::Export>().hidden(),
        ),
        (
            String::from("__lucash_import"),
            Registration::of::<import::Import>().hidden(),
        ),
    ])
}
