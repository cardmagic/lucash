//! Builtins that run translated lucash code.

use std::collections::HashMap;

use brush_core::builtins::Registration;

mod capture;
mod check_argument;
mod contract;
mod conversion;
mod declare;
mod ensure;
mod evaluate;
mod import;
mod import_plan;
pub mod json;
mod methods;
mod mismatch;
mod modules;
mod operators;
mod packages;
mod place;
mod require;
mod shell_names;
mod substitutions;
mod type_alias;
mod type_check;
mod type_declaration;
pub mod typed_value;
pub mod value;

#[cfg(test)]
mod contract_tests;
#[cfg(test)]
mod conversion_tests;
#[cfg(test)]
mod import_tests;
#[cfg(test)]
mod json_tests;
#[cfg(test)]
mod method_tests;
#[cfg(test)]
mod module_tests;
#[cfg(test)]
mod operator_tests;
#[cfg(test)]
mod place_tests;
#[cfg(test)]
mod substitution_tests;
#[cfg(test)]
mod template_tests;
#[cfg(test)]
mod tests;
#[cfg(test)]
mod type_alias_tests;
#[cfg(test)]
mod typed_value_tests;

/// Returns the builtins that translated lucash code calls.
pub fn builtins<SE: brush_core::ShellExtensions>() -> HashMap<String, Registration<SE>> {
    HashMap::from([
        (
            String::from("__lucash_check_argument"),
            Registration::of::<check_argument::CheckArgument>().hidden(),
        ),
        (
            String::from("__lucash_require"),
            Registration::of::<require::Require>().hidden(),
        ),
        (
            String::from("__lucash_capture"),
            Registration::of::<capture::Capture>().hidden(),
        ),
        (
            String::from("__lucash_ensure"),
            Registration::of::<ensure::Ensure>().hidden(),
        ),
        (
            String::from("__lucash_type"),
            Registration::of::<type_declaration::TypeDeclaration>().hidden(),
        ),
        (
            String::from("__lucash_type_alias"),
            Registration::of::<type_alias::TypeAlias>().hidden(),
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
