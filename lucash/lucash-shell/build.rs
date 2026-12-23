//! Gives the main thread of the `lucash` binary on Windows the 8 MiB stack that Linux and
//! macOS give it. The shell polls a chain of async frames as deep as the nesting of the
//! script, and the 1 MiB default of Windows overflows at a few levels of nested blocks.

use std::io::Write as _;

const STACK_BYTES: u32 = 8 * 1024 * 1024;

fn main() -> std::io::Result<()> {
    let target = std::env::var("TARGET").unwrap_or_default();
    let argument = if target.ends_with("-windows-msvc") {
        format!("/STACK:{STACK_BYTES}")
    } else if target.contains("-windows-gnu") {
        format!("-Wl,--stack,{STACK_BYTES}")
    } else {
        return Ok(());
    };
    writeln!(std::io::stdout(), "cargo::rustc-link-arg-bins={argument}")
}
