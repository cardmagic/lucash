use crate::{
    Diagnostic, Mode, Script, audit, check_with_solver,
    options::{self, Check},
    verify_solver,
};
use std::{io::Write, path::Path};

/// Checks each file of the options. Returns the exit status: 0 without
/// errors, 1 when a file has errors or cannot be read.
pub fn check_files(
    options: &options::Options,
    output: &mut dyn Write,
    errors: &mut dyn Write,
) -> u8 {
    let mut status = 0;
    let mut solver = verify_solver::Solver::default();
    for path in &options.paths {
        match std::fs::read_to_string(path) {
            Ok(source) => {
                for diagnostic in check_file(&options.check, path, &source, &mut solver) {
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

fn check_file(
    check: &Check,
    path: &str,
    source: &str,
    solver: &mut verify_solver::Solver,
) -> Vec<Diagnostic> {
    let (floor, solver) = match check {
        Check::Audit => return audit::check(path, source),
        Check::Types(level) => (*level, None),
        Check::Verify(level) => (*level, Some(solver)),
    };
    check_with_solver(
        &Script {
            name: path,
            path: Path::new(path),
            source,
            floor,
            packages: Mode::ReadOnly,
        },
        solver,
    )
}
