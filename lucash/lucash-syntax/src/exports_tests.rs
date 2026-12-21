use crate::{
    TypedFunction,
    contract::ClauseKind,
    exports::{
        CommandDeclaration, Export, commands, declaration_contracts, declarations, exports,
        missing_export,
    },
};

fn function(name: &str, parameter_types: &[&str]) -> Export {
    Export {
        name: name.to_owned(),
        function: Some(TypedFunction {
            name: name.to_owned(),
            parameter_types: parameter_types
                .iter()
                .map(|&text| text.to_owned())
                .collect(),
            takes_empty: vec![false; parameter_types.len()],
        }),
        alias: None,
    }
}

fn value(name: &str) -> Export {
    Export {
        name: name.to_owned(),
        function: None,
        alias: None,
    }
}

fn alias(name: &str, type_text: &str) -> Export {
    Export {
        name: name.to_owned(),
        function: None,
        alias: Some(type_text.to_owned()),
    }
}

#[test]
fn exports_lists_an_exported_type_alias_with_its_type() {
    let source = "type Secret = string
export type Port = number
";

    assert_eq!(exports(source), [alias("Port", "number")]);
}

#[test]
fn a_declaration_file_can_declare_aliases_and_use_them_in_types() {
    let source = "export type Port = number
export function open(port: Port, target: { host: string }): boolean
export const ports: Port[]
";

    assert_eq!(
        declarations(source),
        Ok(vec![
            (1, alias("Port", "number")),
            (2, function("open", &["Port", "{ host: string }"])),
            (3, value("ports"))
        ])
    );
}

#[test]
fn a_declaration_file_cannot_use_an_alias_that_it_does_not_declare() {
    let source = "export const port: Port
export type Hosts = Host[]
";

    assert_eq!(declarations(source), Err(vec![1, 2]));
}

#[test]
fn exports_lists_each_exported_function_and_value_in_order() {
    let source = "function helper {\n}\nexport function check(host: string, port: number = 80): boolean {\n}\nexport const port: number = 80\nexport var count = 0\nexport PATH=/bin\n";

    assert_eq!(
        exports(source),
        [
            with_default_last(function("check", &["string", "number"])),
            value("port"),
            value("count")
        ]
    );
}

fn with_default_last(mut export: Export) -> Export {
    if let Some(function) = export.function.as_mut()
        && let Some(last) = function.takes_empty.last_mut()
    {
        *last = true;
    }
    export
}

#[test]
fn declarations_lists_each_declared_function_and_value() {
    let source = "# hosts.lsh\n\nexport function check(host: string, port: number): boolean\nexport const port: number\nexport var names: string[]\n";

    assert_eq!(
        declarations(source),
        Ok(vec![
            (3, function("check", &["string", "number"])),
            (4, value("port")),
            (5, value("names"))
        ])
    );
}

#[test]
fn declarations_returns_each_line_that_is_not_a_declaration() {
    let source = "export function check(host: string) {\n}\nexport const port: number = 80\nexport const count\nexport const size: huge\necho hello\nexport function wait(seconds: number)\n";

    assert_eq!(declarations(source), Err(vec![1, 2, 3, 4, 5, 6]));
}

#[test]
fn exports_lists_an_exported_function_with_a_contract() {
    let source = "export function deploy(host: string): boolean\n  requires host != \"\"\n{\n}\nexport const limit = 20\n";

    assert_eq!(
        exports(source),
        vec![function("deploy", &["string"]), value("limit")]
    );
}

#[test]
fn commands_lists_each_declared_command_with_its_return_type() {
    let source = "# tools\ncommand nproc(): number\n\ncommand sleep(seconds: number): boolean\ncommand jq(...arguments: string[])\nexport const port: number\n";

    assert_eq!(
        commands(source),
        [
            (
                2,
                CommandDeclaration {
                    function: TypedFunction {
                        name: String::from("nproc"),
                        parameter_types: Vec::new(),
                        takes_empty: Vec::new(),
                    },
                    return_type: String::from("number"),
                }
            ),
            (
                4,
                CommandDeclaration {
                    function: TypedFunction {
                        name: String::from("sleep"),
                        parameter_types: vec![String::from("number")],
                        takes_empty: vec![false],
                    },
                    return_type: String::from("boolean"),
                }
            ),
            (
                5,
                CommandDeclaration {
                    function: TypedFunction {
                        name: String::from("jq"),
                        parameter_types: vec![String::from("...string[]")],
                        takes_empty: vec![false],
                    },
                    return_type: String::new(),
                }
            ),
        ]
    );
}

#[test]
fn a_command_declaration_is_a_valid_line_of_a_declaration_file() {
    let source = "command nproc(): number\nexport const port: number\n";

    assert_eq!(declarations(source), Ok(vec![(2, value("port"))]));
}

#[test]
fn a_command_line_with_a_body_or_without_types_is_not_a_declaration() {
    let source =
        "command nproc(): number {\ncommand nproc\ncommand nproc()\ncommand nproc(): huge\n";

    assert_eq!(declarations(source), Err(vec![1, 2, 3, 4]));
    assert_eq!(commands(source), []);
}

#[test]
fn a_command_with_an_alias_that_the_file_does_not_declare_is_not_a_declaration() {
    let source = "export type Count = number\ncommand nproc(): Count\ncommand uptime(): huge\n";

    assert_eq!(
        commands(source)
            .iter()
            .map(|(line, command)| (*line, command.function.name.as_str()))
            .collect::<Vec<_>>(),
        [(2, "nproc")]
    );
    assert_eq!(declarations(source), Err(vec![3]));
}

#[test]
fn a_declaration_file_keeps_the_clauses_of_a_function_declaration() {
    let source = "export function deploy(host: string, replicas: number): boolean\n  requires replicas >= 1\n  ensures status == 0\nexport const port: number\n";

    let declared = declaration_contracts(source).unwrap();

    assert_eq!(
        declarations(source),
        Ok(vec![
            (1, function("deploy", &["string", "number"])),
            (4, value("port"))
        ])
    );
    assert_eq!(declared.len(), 2);
    assert_eq!(
        declared
            .iter()
            .map(|(line, export, clauses)| (*line, export.name.as_str(), clauses.len()))
            .collect::<Vec<_>>(),
        [(1, "deploy", 2), (4, "port", 0)]
    );
    let clauses = &declared[0].2;
    assert_eq!(
        clauses
            .iter()
            .map(|clause| (clause.kind, clause.line, clause.expression.as_str()))
            .collect::<Vec<_>>(),
        [
            (ClauseKind::Requires, 2, "replicas >= 1"),
            (ClauseKind::Ensures, 3, "status == 0"),
        ]
    );
}

#[test]
fn a_clause_that_does_not_follow_a_function_declaration_is_not_a_declaration() {
    let source = "export const port: number\n  requires port > 0\n";

    assert_eq!(declarations(source), Err(vec![2]));
}

#[test]
fn a_clause_after_a_function_declaration_with_a_missing_alias_is_not_a_declaration() {
    let source = "export function deploy(host: string, replicas: Missing): boolean\n  requires replicas >= 1\n";

    assert_eq!(declaration_contracts(source), Err(vec![1]));
}

#[test]
fn the_error_of_a_missing_export_names_the_module_and_the_name() {
    assert_eq!(
        missing_export("./lib.lsh", "farewell"),
        "\"./lib.lsh\" does not export `farewell`"
    );
}
