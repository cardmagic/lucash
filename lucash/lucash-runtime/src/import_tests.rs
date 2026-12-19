use std::path::PathBuf;

use crate::import_plan::{Binding, Bindings, resolve};

#[test]
fn a_dot_slash_path_resolves_from_the_directory_of_the_importing_file() {
    assert_eq!(
        resolve("scripts/main.lsh", "./lib/greet.lsh"),
        Ok(PathBuf::from("scripts/./lib/greet.lsh"))
    );
}

#[test]
fn a_dot_dot_path_resolves_from_the_directory_of_the_importing_file() {
    assert_eq!(
        resolve("scripts/main.lsh", "../shared/log.lsh"),
        Ok(PathBuf::from("scripts/../shared/log.lsh"))
    );
}

#[test]
fn a_path_resolves_from_the_current_directory_without_an_importing_file() {
    assert_eq!(resolve("", "./greet.lsh"), Ok(PathBuf::from("./greet.lsh")));
    assert_eq!(
        resolve("main.lsh", "./greet.lsh"),
        Ok(PathBuf::from("./greet.lsh"))
    );
}

#[test]
fn a_specifier_that_is_not_relative_is_an_error_for_now() {
    assert_eq!(
        resolve("main.lsh", "gh:acme/retry@^1"),
        Err(String::from(
            "cannot import \"gh:acme/retry@^1\": only ./ and ../ paths are supported yet"
        ))
    );
}

#[test]
fn named_bindings_keep_the_name_or_take_the_alias() {
    let words = ["greet", "check:check_host"].map(String::from);

    assert_eq!(
        Bindings::parse("named", &words),
        Ok(Bindings::Named(vec![
            Binding::new("greet", "greet"),
            Binding::new("check", "check_host"),
        ]))
    );
}

#[test]
fn a_namespace_binding_prefixes_each_export_with_the_namespace() {
    let words = [String::from("hosts")];
    let bindings = Bindings::parse("namespace", &words).unwrap();

    assert_eq!(
        bindings.for_exports(&[String::from("greet"), String::from("check")]),
        vec![
            Binding::new("greet", "hosts.greet"),
            Binding::new("check", "hosts.check"),
        ]
    );
}

#[test]
fn an_unknown_binding_kind_is_an_error() {
    assert!(Bindings::parse("default", &[String::from("greet")]).is_err());
}
