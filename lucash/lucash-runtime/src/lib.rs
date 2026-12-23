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
mod condition;
mod contract;
mod conversion;
mod declare;
mod effects;
mod ensure;
mod evaluate;
mod file_commands;
mod file_operations;
mod function_lookup;
pub mod host_terminal;
mod import;
mod import_plan;
mod inferred;
pub mod json;
mod local;
mod methods;
mod mismatch;
mod modules;
mod needs;
mod operators;
mod packages;
pub mod packed_arena;
mod packed_command;
mod packed_term_command;
pub mod packed_terms;
mod place;
mod quiet_check;
mod require;
mod run_body;
mod shell_names;
mod shell_run;
mod signature_define;
mod signature_lookup;
pub mod tags;
mod template;
mod temporary_command;
mod text_methods;
mod time_commands;
mod type_alias;
mod type_check;
mod type_declaration;
pub mod typed_value;
pub mod value;
mod wasm_call;
mod wasm_extensions;

#[cfg(test)]
mod access_tests;
#[cfg(test)]
mod array_method_tests;
#[cfg(test)]
mod call_tests;
#[cfg(test)]
mod condition_tests;
#[cfg(test)]
mod contract_tests;
#[cfg(test)]
mod conversion_tests;
#[cfg(test)]
mod file_commands_tests;
#[cfg(test)]
mod file_operations_tests;
#[cfg(test)]
mod host_terminal_tests;
#[cfg(test)]
mod import_tests;
#[cfg(test)]
mod json_tests;
#[cfg(test)]
mod member_table_tests;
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
mod string_method_tests;
#[cfg(test)]
mod template_tests;
#[cfg(test)]
mod tests;
#[cfg(test)]
mod type_alias_tests;
#[cfg(test)]
mod typed_value_tests;
#[cfg(test)]
mod value_tests;
#[cfg(test)]
mod wasm_call_tests;

/// Sets the process-wide brush hooks of the runtime: the check of each
/// assignment to a variable with a type tag, and the JSON text of
/// `${name@J}`.
pub fn set_hooks() {
    brush_core::set_value_check(tags::check);
    brush_core::set_json_text(boundary::json_text);
    host_terminal::enable();
}

/// Returns the builtins that translated lucash code calls.
pub fn builtins<SE: brush_core::ShellExtensions>() -> HashMap<String, Registration<SE>> {
    [
        (
            "__lucash_check_argument",
            hidden::<SE, check_argument::CheckArgument>(),
        ),
        ("__lucash_require", hidden::<SE, require::Require>()),
        ("__lucash_condition", hidden::<SE, condition::Condition>()),
        ("__lucash_run_body", hidden::<SE, run_body::RunBody>()),
        ("__lucash_ensure", hidden::<SE, ensure::Ensure>()),
        (
            "__lucash_type",
            hidden::<SE, type_declaration::TypeDeclaration>(),
        ),
        ("__lucash_type_alias", hidden::<SE, type_alias::TypeAlias>()),
        ("__lucash_check", hidden::<SE, quiet_check::QuietCheck>()),
        (
            "__lucash_function",
            hidden::<SE, function_lookup::FunctionLookup>(),
        ),
        (
            "__lucash_signature",
            hidden::<SE, signature_lookup::SignatureLookup>(),
        ),
        (
            "__lucash_signature_define",
            hidden::<SE, signature_define::SignatureDefine>(),
        ),
        ("__lucash_declare", hidden::<SE, declare::Declare>()),
        ("__lucash_local", hidden::<SE, local::Local>()),
        ("__lucash_export", hidden::<SE, import::Export>()),
        ("__lucash_import", hidden::<SE, import::Import>()),
        ("__lucash_wasm_call", hidden::<SE, wasm_call::WasmCall>()),
        ("__lucash_needs", hidden::<SE, needs::Needs>()),
    ]
    .into_iter()
    .chain(platform_builtins())
    .chain(packed_builtins())
    .map(|(name, registration)| (String::from(name), registration))
    .collect()
}

/// Returns the builtins of the packed arenas, which the shell does not list.
fn packed_builtins<SE: brush_core::ShellExtensions>()
-> impl Iterator<Item = (&'static str, Registration<SE>)> {
    packed_command::builtins()
        .into_iter()
        .chain(packed_term_command::builtins())
        .map(|(name, registration)| (name, registration.hidden()))
}

/// Returns the builtins that stand in for programs on WASI, where no
/// program can start. Elsewhere it returns none.
fn platform_builtins<SE: brush_core::ShellExtensions>() -> Vec<(&'static str, Registration<SE>)> {
    if cfg!(target_os = "wasi") {
        return file_commands::builtins();
    }
    Vec::new()
}

/// Returns the registration of a builtin that the shell does not list.
const fn hidden<SE, B>() -> Registration<SE>
where
    SE: brush_core::ShellExtensions,
    B: brush_core::builtins::Builtin<SE>,
{
    Registration::of::<B>().hidden()
}
