use std::fs;

use crate::wasm_imports::validated_functions;

/// Core numeric WebAssembly add; hand-authored binary without imports or start.
const ADD: &[u8] = &[
    0, 97, 115, 109, 1, 0, 0, 0, 1, 7, 1, 96, 2, 126, 126, 1, 126, 3, 2, 1, 0, 7, 7, 1, 3, 97, 100,
    100, 0, 0, 10, 9, 1, 7, 0, 32, 0, 32, 1, 124, 11,
];

#[test]
fn checked_wasm_exports_agree_with_the_binary() {
    let directory = tempfile::tempdir().unwrap();
    let module = directory.path().join("mod.wasm");
    let declaration = directory.path().join("mod.d.lsh");
    fs::write(&module, ADD).unwrap();
    fs::write(
        &declaration,
        "export function add(a: number, b: number): number\n",
    )
    .unwrap();
    let signatures = validated_functions(&module, &declaration).unwrap();
    assert_eq!(signatures[0].name, "add");
    assert_eq!(signatures[0].parameters.len(), 2);
    for false_signature in [
        "export function add(a: number): number",
        "export function missing(a: number, b: number): number",
        "export function add(a: string, b: number): number",
        "export function add(a: number, b: number): number\necho insecure",
    ] {
        fs::write(&declaration, false_signature).unwrap();
        assert!(validated_functions(&module, &declaration).is_err());
    }
    fs::write(&module, b"not wasm").unwrap();
    fs::write(
        &declaration,
        "export function add(a: number, b: number): number",
    )
    .unwrap();
    assert!(validated_functions(&module, &declaration).is_err());
}

#[test]
fn raw_wasm_import_rejected() {
    let directory = tempfile::tempdir().unwrap();
    let script_path = directory.path().join("main.lsh");
    fs::write(directory.path().join("mod.wasm"), ADD).unwrap();
    let diagnostics = crate::check_script(&crate::Script {
        name: "main.lsh",
        path: &script_path,
        source: "import { add } from \"./mod.wasm\"\nadd 1 2\n",
        floor: crate::Level::Basic,
        packages: crate::Mode::ReadOnly,
    });
    assert!(
        diagnostics
            .iter()
            .any(|diagnostic| diagnostic.to_string().contains("package"))
    );
}
