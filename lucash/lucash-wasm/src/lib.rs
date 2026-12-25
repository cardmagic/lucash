//! A bounded, import-free interpreter for the exact signed i64 extension ABI.

use std::collections::BTreeMap;
use wasmi::{
    CompilationMode, Config, EnforcedLimits, Engine, ExternType, Instance, Linker, Module, Store,
    StoreLimits, StoreLimitsBuilder, Val, ValType,
};

#[cfg_attr(
    not(all(
        any(target_arch = "aarch64", target_arch = "x86_64"),
        target_pointer_width = "64",
        any(target_os = "linux", target_os = "macos", target_os = "windows")
    )),
    path = "program_unavailable.rs"
)]
pub mod program;
#[cfg(test)]
#[cfg(all(
    any(target_arch = "aarch64", target_arch = "x86_64"),
    target_pointer_width = "64",
    any(target_os = "linux", target_os = "macos", target_os = "windows")
))]
mod program_tests;
#[cfg(test)]
mod tests;

/// The greatest accepted binary module length, in bytes.
pub const MAX_MODULE_BYTES: usize = 1024 * 1024;
/// Maximum number of arguments to one declared extension function.
pub const MAX_PARAMETERS: usize = 16;
const FUEL: u64 = 1_000_000;
const MAX_MEMORY: usize = 4 * 1024 * 1024;
const MAX_TABLE_ELEMENTS: usize = 1024;
const MAX_RECURSION: usize = 64;
const MAX_STACK_BYTES: usize = 256 * 1024;

/// A compiled and validated extension; clones share the immutable code.
/// Each call has its own store, fuel budget, instance and mutable state.
#[derive(Debug, Clone)]
pub struct ValidatedModule {
    module: Module,
    declarations: BTreeMap<String, usize>,
}

impl ValidatedModule {
    /// Validates a binary module and all declared exports without executing guest functions.
    pub fn new(bytes: &[u8], declarations: &[(&str, usize)]) -> Result<Self, String> {
        if bytes.len() > MAX_MODULE_BYTES {
            return Err(String::from("Wasm module exceeds the 1 MiB limit"));
        }
        let module = Module::new(&engine(), bytes)
            .map_err(|error| format!("cannot validate Wasm module: {error}"))?;
        if module.imports().next().is_some() {
            return Err(String::from("Wasm modules must not import anything"));
        }
        let declarations = validate_exports(&module, declarations)?;
        let prepared = Self {
            module,
            declarations,
        };
        prepared.instantiate()?;
        Ok(prepared)
    }

    /// Calls a declared export using exact i64 arguments and result.
    pub fn call(&self, export: &str, args: &[i64]) -> Result<i64, String> {
        let arity = self
            .declarations
            .get(export)
            .ok_or_else(|| format!("undeclared Wasm export: {export}"))?;
        if *arity != args.len() {
            return Err(format!("Wasm export {export} requires {arity} arguments"));
        }
        let (mut store, instance) = self.instantiate()?;
        let func = instance
            .get_func(&store, export)
            .ok_or_else(|| format!("missing Wasm export: {export}"))?;
        let inputs = args.iter().copied().map(Val::I64).collect::<Vec<_>>();
        let mut outputs = [Val::I64(0)];
        func.call(&mut store, &inputs, &mut outputs)
            .map_err(|error| format!("Wasm execution failed: {error}"))?;
        outputs
            .first()
            .and_then(Val::i64)
            .ok_or_else(|| String::from("Wasm function returned a non-i64 result"))
    }

    fn instantiate(&self) -> Result<(Store<StoreLimits>, Instance), String> {
        let engine = self.module.engine();
        let limits = StoreLimitsBuilder::new()
            .memory_size(MAX_MEMORY)
            .table_elements(MAX_TABLE_ELEMENTS)
            .instances(1)
            .memories(1)
            .tables(1)
            .trap_on_grow_failure(true)
            .build();
        let mut store = Store::new(engine, limits);
        store.limiter(|data| data);
        store.set_fuel(FUEL).map_err(|error| error.to_string())?;
        let instance = Linker::new(engine)
            .instantiate_and_start(&mut store, &self.module)
            .map_err(|error| format!("cannot instantiate Wasm module: {error}"))?;
        Ok((store, instance))
    }
}

fn validate_exports(
    module: &Module,
    declarations: &[(&str, usize)],
) -> Result<BTreeMap<String, usize>, String> {
    if declarations.is_empty() {
        return Err(String::from("Wasm module has no declared functions"));
    }
    let mut validated = BTreeMap::new();
    for (name, arity) in declarations {
        let Some(ExternType::Func(signature)) = module.get_export(name) else {
            return Err(format!("missing Wasm function export: {name}"));
        };
        if *arity > MAX_PARAMETERS
            || signature.params().len() != *arity
            || signature.params().iter().any(|ty| *ty != ValType::I64)
            || signature.results() != [ValType::I64]
        {
            return Err(format!(
                "invalid Wasm signature for {name}: expected {arity} i64 parameters and one i64 result"
            ));
        }
        if validated.insert(String::from(*name), *arity).is_some() {
            return Err(format!("duplicate Wasm declaration: {name}"));
        }
    }
    for export in module.exports() {
        if matches!(export.ty(), ExternType::Func(_)) && !validated.contains_key(export.name()) {
            return Err(format!(
                "undeclared Wasm function export: {}",
                export.name()
            ));
        }
    }
    Ok(validated)
}

fn engine() -> Engine {
    let mut config = Config::default();
    config
        .consume_fuel(true)
        .compilation_mode(CompilationMode::Eager)
        .enforced_limits(EnforcedLimits::strict())
        .ignore_custom_sections(true)
        .allow_start_fn(false)
        .wasm_multi_memory(false)
        .wasm_tail_call(false)
        .wasm_custom_page_sizes(false)
        .set_max_recursion_depth(MAX_RECURSION)
        .set_max_stack_height(MAX_STACK_BYTES)
        .set_max_cached_stacks(0);
    Engine::new(&config)
}
