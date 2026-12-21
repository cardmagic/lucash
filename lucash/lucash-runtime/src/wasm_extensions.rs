//! Loads verified bytecode as module-scoped wrappers without sourcing package text.

use std::collections::HashMap;

use brush_core::{ExecutionContext, ExecutionResult, ShellExtensions, SourceInfo};
use lucash_syntax::wasm_declaration::{self, WasmFunction};
use lucash_wasm::ValidatedModule;

use crate::{
    modules::Modules,
    place::{Place, fail},
};

/// Compiled pure-compute modules. Shell clones share immutable code, not guest stores.
#[derive(Clone, Debug, Default)]
pub struct WasmModules(HashMap<String, ValidatedModule>);

impl WasmModules {
    /// Returns the verified module for its real file.
    pub fn get(&self, module: &str) -> Option<&ValidatedModule> {
        self.0.get(module)
    }
}

fn prepare(
    module_bytes: &[u8],
    declaration_bytes: &[u8],
) -> Result<(ValidatedModule, Vec<WasmFunction>), String> {
    let text = std::str::from_utf8(declaration_bytes).map_err(|error| error.to_string())?;
    let functions = wasm_declaration::parse(text)?;
    let exports: Vec<_> = functions
        .iter()
        .map(|function| (function.name.as_str(), function.parameters.len()))
        .collect();
    let compiled = ValidatedModule::new(module_bytes, &exports)?;
    Ok((compiled, functions))
}

fn wrapper(function: &WasmFunction) -> String {
    let mut fields = String::new();
    for name in &function.parameters {
        fields.push(' ');
        fields.push_str(name);
        fields.push_str(" number required ''");
    }
    format!(
        "__lucash_signature_define {name}{fields}\nfunction {name} {{\n  __lucash_wasm_call {name} \"$@\"\n}}\n",
        name = function.name
    )
}

/// Loads the complete extension before any call can bind an exported name.
pub async fn load<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    module: &str,
    module_bytes: &[u8],
    declaration_bytes: &[u8],
) -> Result<ExecutionResult, brush_core::Error> {
    if context
        .shell
        .builtin_state::<WasmModules>()
        .is_some_and(|modules| modules.get(module).is_some())
    {
        return Ok(ExecutionResult::success());
    }
    let place = Place {
        file: module,
        line: "1",
    };
    let (compiled, functions) = match prepare(module_bytes, declaration_bytes) {
        Ok(prepared) => prepared,
        Err(message) => return fail(context, &place, &message),
    };
    let result = source_wrappers(context, module, &functions).await?;
    if result.is_success() {
        let exports = context.state_mut::<Modules>();
        for function in functions {
            exports.export(module, function.name);
        }
        context
            .state_mut::<WasmModules>()
            .0
            .insert(module.to_owned(), compiled);
    }
    Ok(result)
}

async fn source_wrappers<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    module: &str,
    functions: &[WasmFunction],
) -> Result<ExecutionResult, brush_core::Error> {
    let place = Place {
        file: module,
        line: "1",
    };
    let source = functions.iter().map(wrapper).collect::<String>();
    let program = match context.shell.parse_string(source) {
        Ok(program) => program,
        Err(error) => {
            return fail(
                context,
                &place,
                &format!("cannot create Wasm wrappers: {error}"),
            );
        }
    };
    context.state_mut::<Modules>().add_module(module);
    context
        .shell
        .source_program(
            &program,
            &SourceInfo::from(module),
            std::iter::empty::<String>(),
            &context.params,
        )
        .await
}
