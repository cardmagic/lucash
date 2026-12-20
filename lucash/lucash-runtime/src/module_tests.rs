use crate::modules::Modules;

#[test]
fn a_file_becomes_a_module_once() {
    let mut modules = Modules::default();

    assert!(modules.add_module("/lib/greet.lsh"));
    assert!(!modules.add_module("/lib/greet.lsh"));
}

#[test]
fn a_module_without_export_lines_exports_the_functions_that_it_defines() {
    let mut modules = Modules::default();
    modules.add_module("/legacy.sh");
    modules.bind("/legacy.sh", "log", "__lucash_module_1::log");
    modules.bind("/legacy.sh", "greet", "__lucash_module_2::greet");

    assert_eq!(modules.exports("/legacy.sh"), vec![String::from("log")]);
}

#[test]
fn a_module_with_export_lines_exports_only_those_names() {
    let mut modules = Modules::default();
    modules.add_module("/lib/greet.lsh");
    modules.bind("/lib/greet.lsh", "helper", "__lucash_module_1::helper");
    modules.export("/lib/greet.lsh", String::from("greet"));

    assert_eq!(
        modules.exports("/lib/greet.lsh"),
        vec![String::from("greet")]
    );
}

#[test]
fn a_file_that_is_not_a_module_exports_nothing() {
    assert_eq!(
        Modules::default().exports("/main.lsh"),
        Vec::<String>::new()
    );
}

#[test]
fn a_name_resolves_only_in_the_file_that_has_the_binding() {
    let mut modules = Modules::default();
    modules.bind("/main.lsh", "greet", "__lucash_module_1::greet");

    assert_eq!(
        modules.resolve("/main.lsh", "greet"),
        Some("__lucash_module_1::greet")
    );
    assert_eq!(modules.resolve("/other.lsh", "greet"), None);
}

#[test]
fn an_exported_value_reads_in_each_scope_that_an_import_binds() {
    use crate::{modules::Scope, value::Value};
    let mut modules = Modules::default();
    modules.add_module("/lib/hosts.lsh");
    modules.export_value("/lib/hosts.lsh", "port", Value::Number(String::from("80")));
    let port = modules.exported_value("/lib/hosts.lsh", "port").unwrap();
    modules.bind_value(
        &[Scope::File(String::from("/main.lsh")), Scope::Global],
        "hosts.port",
        &port,
    );

    assert_eq!(modules.value("/main.lsh", "hosts.port"), Some(port.clone()));
    assert_eq!(modules.value("main", "hosts.port"), Some(port));
    assert_eq!(modules.value("/main.lsh", "hosts.name"), None);
    assert_eq!(modules.exported_value("/lib/hosts.lsh", "name"), None);
}
