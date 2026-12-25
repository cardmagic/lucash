//! The program host of a build for a platform where Wasmtime cannot make machine code.

use std::{io::Write, path::PathBuf};

/// What a caller gives to a program.
pub struct Program {
    /// The files that the program can read, in the order of their numbers.
    pub files: Vec<PathBuf>,
    /// The whole numbers that the program can read.
    pub parameters: Vec<i64>,
    /// Stream 1 of the program.
    pub output: Box<dyn Write + Send>,
    /// Stream 2 of the program, which also gets the reason of a trap.
    pub errors: Box<dyn Write + Send>,
}

/// Always fails, because this platform has no host for machine code.
pub fn run(_bytes: &[u8], _program: Program) -> Result<i32, String> {
    Err(String::from(
        "this build of lucash cannot run a Wasm program",
    ))
}
