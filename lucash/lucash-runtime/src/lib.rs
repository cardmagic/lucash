//! Builtins that run translated lucash code.

use std::collections::HashMap;

use brush_core::builtins::Registration;

mod capture;
mod check_argument;
mod condition;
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
mod needs;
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
mod condition_tests;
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
mod needs_tests;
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
    [
        (
            "__lucash_check_argument",
            hidden::<SE, check_argument::CheckArgument>(),
        ),
        ("__lucash_require", hidden::<SE, require::Require>()),
        ("__lucash_condition", hidden::<SE, condition::Condition>()),
        ("__lucash_capture", hidden::<SE, capture::Capture>()),
        ("__lucash_ensure", hidden::<SE, ensure::Ensure>()),
        (
            "__lucash_type",
            hidden::<SE, type_declaration::TypeDeclaration>(),
        ),
        ("__lucash_type_alias", hidden::<SE, type_alias::TypeAlias>()),
        ("__lucash_declare", hidden::<SE, declare::Declare>()),
        ("__lucash_export", hidden::<SE, import::Export>()),
        ("__lucash_import", hidden::<SE, import::Import>()),
        ("__lucash_needs", hidden::<SE, needs::Needs>()),
    ]
    .into_iter()
    .map(|(name, registration)| (String::from(name), registration))
    .collect()
}

/// Returns the registration of a builtin that the shell does not list.
const fn hidden<SE, B>() -> Registration<SE>
where
    SE: brush_core::ShellExtensions,
    B: brush_core::builtins::Builtin<SE>,
{
    Registration::of::<B>().hidden()
}
