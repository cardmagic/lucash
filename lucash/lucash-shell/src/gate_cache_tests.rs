use std::{
    fs,
    path::{Path, PathBuf},
};

use lsc::{Diagnostic, Level, Mode, Script};

use crate::gate_cache::{GateCache, checked};

const MAIN: &str = "# typed: strict\nimport { check } from \"./hosts.lsh\"\ncheck web1\n";

struct Project {
    directory: tempfile::TempDir,
    cache: GateCache,
    checks: usize,
}

impl Project {
    fn new() -> Self {
        let directory = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("hosts.lsh"), "# typed: strict\n").unwrap();
        let cache = GateCache::in_folder(&directory.path().join("cache"));
        Self {
            directory,
            cache,
            checks: 0,
        }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.directory.path().join(name)
    }

    fn run(&mut self, source: &str, level: Level) -> Vec<Diagnostic> {
        self.run_with(source, level, Vec::new)
    }

    fn run_with(
        &mut self,
        source: &str,
        level: Level,
        errors: fn() -> Vec<Diagnostic>,
    ) -> Vec<Diagnostic> {
        let path = self.path("main.lsh");
        let checks = &mut self.checks;
        let mut check = |_script: &Script<'_>| {
            *checks += 1;
            errors()
        };
        checked(&script(&path, source), level, Some(&self.cache), &mut check)
    }
}

fn script<'script>(path: &'script Path, source: &'script str) -> Script<'script> {
    Script {
        name: "main.lsh",
        path,
        source,
        floor: Level::Off,
        packages: Mode::ReadOnly,
    }
}

fn type_error() -> Vec<Diagnostic> {
    vec![Diagnostic::in_file("main.lsh", String::from("bad"))]
}

#[test]
fn a_second_run_of_the_same_files_does_not_check_them_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    project.run(MAIN, Level::Strict);

    assert_eq!(project.checks, 1);
}

#[test]
fn a_change_to_the_file_checks_it_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    project.run(&format!("{MAIN}check web2\n"), Level::Strict);

    assert_eq!(project.checks, 2);
}

#[test]
fn a_change_to_an_imported_module_checks_the_file_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    fs::write(project.path("hosts.lsh"), "# typed: strong\n").unwrap();
    project.run(MAIN, Level::Strict);
    project.run(MAIN, Level::Strict);

    assert_eq!(project.checks, 2);
}

#[test]
fn a_new_declaration_file_of_a_module_checks_the_file_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    fs::write(project.path("hosts.d.lsh"), "export const port: number\n").unwrap();
    project.run(MAIN, Level::Strict);

    assert_eq!(project.checks, 2);
}

#[test]
fn another_level_checks_the_file_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    project.run(MAIN, Level::Strong);

    assert_eq!(project.checks, 2);
}

#[test]
fn a_check_with_errors_is_not_kept() {
    let mut project = Project::new();

    let first = project.run_with(MAIN, Level::Strict, type_error);
    let second = project.run_with(MAIN, Level::Strict, type_error);

    assert_eq!((first.len(), second.len(), project.checks), (1, 1, 2));
}

#[test]
fn without_a_cache_each_run_checks_the_file() {
    let directory = tempfile::tempdir().unwrap();
    let path = directory.path().join("main.lsh");
    let mut checks = 0;
    let mut check = |_script: &Script<'_>| {
        checks += 1;
        Vec::new()
    };

    checked(&script(&path, MAIN), Level::Strict, None, &mut check);
    checked(&script(&path, MAIN), Level::Strict, None, &mut check);

    assert_eq!(checks, 2);
}

#[test]
fn a_cache_folder_that_cannot_be_written_checks_each_run() {
    let mut project = Project::new();
    fs::write(project.path("cache"), "a file, not a folder").unwrap();

    project.run(MAIN, Level::Strict);
    project.run(MAIN, Level::Strict);

    assert_eq!(project.checks, 2);
}
