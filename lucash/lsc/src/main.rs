//! The `lsc` command: checks the types of lucash scripts.

use std::process::ExitCode;

fn main() -> ExitCode {
    let arguments: Vec<String> = std::env::args().skip(1).collect();
    let environment_level = std::env::var("LUCASH_LEVEL").ok();
    let status = lsc::run(
        &arguments,
        environment_level.as_deref(),
        &mut std::io::stdout().lock(),
        &mut std::io::stderr().lock(),
    );
    ExitCode::from(status)
}
