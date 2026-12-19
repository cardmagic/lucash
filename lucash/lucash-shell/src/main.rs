//! Entry point for the `lucash` shell, and for its `lv` and `lvx` names.

use std::{path::PathBuf, process::ExitCode};

use lucash_lv::cli::{Context, Dispatch, dispatch};

mod flags;
mod gate;
mod gate_cache;

#[cfg(test)]
mod gate_cache_tests;

fn main() -> ExitCode {
    let arguments: Vec<String> = std::env::args().collect();
    let directory = std::env::current_dir().unwrap_or_default();
    let executable = std::env::current_exe()
        .and_then(std::fs::canonicalize)
        .unwrap_or_else(|_error| PathBuf::from("lucash"));
    let variable = |name: &str| std::env::var(name).ok();
    let context = Context {
        directory: &directory,
        executable: &executable,
        variable: &variable,
    };
    let dispatched = dispatch(
        &arguments,
        &context,
        &mut std::io::stdout(),
        &mut std::io::stderr(),
    );
    match dispatched {
        Dispatch::Shell(words) => {
            flags::set_arguments(words);
            run_shell();
            ExitCode::SUCCESS
        }
        Dispatch::Exit(status) => ExitCode::from(status),
    }
}

/// Runs the shell. The brush entry point exits the process itself.
fn run_shell() {
    brush_core::set_source_transform(gate::transform);
    brush_core::set_product_name("lucash");
    brush_shell::lucash::set_product_version(
        env!("CARGO_PKG_VERSION"),
        env!("CARGO_PKG_REPOSITORY"),
    );
    brush_shell::lucash::set_argument_filter(flags::filter);
    brush_shell::lucash::enable();
    brush_shell::entry::run();
}
