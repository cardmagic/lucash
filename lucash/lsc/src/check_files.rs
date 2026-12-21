use crate::{Mode, Script, check_with_solver, options, verify_solver};
use std::{io::Write, path::Path};

/// Checks each file of the options. Returns the exit status: 0 without
/// errors, 1 when a file has type errors or cannot be read.
pub fn check_files(
    options: &options::Options,
    output: &mut dyn Write,
    errors: &mut dyn Write,
) -> u8 {
    let mut status = 0;
    let mut solver = options.verify.then(verify_solver::Solver::default);
    for path in &options.paths {
        match std::fs::read_to_string(path) {
            Ok(source) => {
                let script = Script {
                    name: path,
                    path: Path::new(path),
                    source: &source,
                    floor: options.floor,
                    packages: Mode::ReadOnly,
                };
                for diagnostic in check_with_solver(&script, solver.as_mut()) {
                    let _ = writeln!(output, "{diagnostic}");
                    status |= u8::from(diagnostic.is_error());
                }
            }
            Err(error) => {
                let _ = writeln!(errors, "lsc: cannot read {path}: {error}");
                status = 1;
            }
        }
    }
    status
}
