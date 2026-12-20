//! Builtins that run translated lucash code.

use std::collections::HashMap;

use brush_core::builtins::Registration;

mod access;
mod array_methods;
mod array_order;
mod arrows;
pub mod boundary;
mod call_value;
mod calls;
mod capture;
mod check_argument;
mod contract;
mod declare;
mod effects;
mod ensure;
mod evaluate;
mod import;
mod import_plan;
mod inferred;
pub mod json;
mod methods;
mod modules;
mod operators;
mod packages;
mod place;
mod require;
mod shell_names;
mod shell_run;
pub mod tags;
mod template;
mod text_methods;
mod type_check;
mod type_declaration;
pub mod typed_value;
pub mod value;

#[cfg(test)]
mod access_tests;
#[cfg(test)]
mod array_method_tests;
#[cfg(test)]
mod call_tests;
#[cfg(test)]
mod contract_tests;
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
mod string_method_tests;
#[cfg(test)]
mod template_tests;
#[cfg(test)]
mod tests;
#[cfg(test)]
mod typed_value_tests;
#[cfg(test)]
mod value_tests;

/// Sets the process-wide brush hooks of the runtime: the check of each
/// assignment to a variable with a type tag, and the JSON text of
/// `${name@J}`.
pub fn set_hooks() {
    brush_core::set_value_check(tags::check);
    brush_core::set_json_text(boundary::json_text);
}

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
