use super::wasm_declaration::parse;

#[test]
fn wasm_declarations_use_the_existing_numeric_signatures() {
    let functions = parse("# typed: strong\n\nexport function add(a: number, b: number): number\nexport function zero(): number\n").unwrap();
    assert_eq!(functions.len(), 2);
    assert_eq!(functions[0].name, "add");
    assert_eq!(functions[0].parameters, ["a", "b"]);
    assert_eq!(functions[1].parameters, Vec::<String>::new());
}

#[test]
fn wasm_declarations_reject_executable_or_unsupported_forms() {
    for text in [
        "",
        "# comment",
        "echo hello",
        "export function f(x: number): number { echo 1; }",
        "export function f(x: number): number; echo hello",
        "export function f(x?: number): number",
        "export function f(x: number = 1): number",
        "export function f(...x: string[]): number",
        "export function f(x: block): number",
        "export function f(x: string): number",
        "export function f(x: number): string",
        "export function f(x: number)",
        "export function f(x: Unknown): number",
        "export function f(x: number): Unknown",
        "export function f<T>(x: T): number",
        "export function f(x: number): number\nrequires x > 0",
        "export function f(x: number): number\nensures result > 0",
        "export const x: number",
        "command f(x: number): number",
        "export function __lucash_unsafe(): number",
        "export function f(x: number, x: number): number",
        "export function odd-name(): number",
        "export function f(): number\nexport function f(x: number): number",
    ] {
        assert!(parse(text).is_err(), "accepted {text:?}");
    }
}

#[test]
fn wasm_declarations_are_bounded() {
    assert!(parse(&"#".repeat(65537)).is_err());
    let parameters = (0..17)
        .map(|n| format!("parameter{n}: number"))
        .collect::<Vec<_>>()
        .join(", ");
    assert!(parse(&format!("export function f({parameters}): number")).is_err());
}

#[test]
fn oversized_or_deeply_nested_signatures_never_reach_the_general_parser() {
    let deep = format!(
        "export function f(x: {}number{}): number",
        "(".repeat(1000),
        ")".repeat(1000)
    );
    assert!(parse(&deep).is_err());
    let huge = format!("export function {}(): number", "a".repeat(4097));
    assert!(parse(&huge).is_err());
}

#[test]
fn a_declaration_file_cannot_exceed_the_export_limit() {
    let functions = (0..128)
        .map(|index| format!("export function f{index}(): number\n"))
        .collect::<Vec<_>>()
        .concat();
    assert_eq!(parse(&functions).unwrap().len(), 128);
    assert!(parse(&format!("{functions}export function next(): number\n")).is_err());
}

#[test]
fn integer_abi_only_normalizes_trailing_carriage_returns() {
    use super::wasm_declaration::integer_argument;
    for (input, expected) in [
        ("0", 0),
        ("2\r", 2),
        ("-2\r\r", -2),
        ("-9223372036854775808", i64::MIN),
        ("9223372036854775807\r", i64::MAX),
    ] {
        assert_eq!(integer_argument(input), Ok(expected));
    }
    for input in [
        "",
        "\r",
        " 3",
        "3 ",
        "3\n",
        "3.0",
        "3e0",
        "9223372036854775808",
        "1\r2",
    ] {
        assert!(integer_argument(input).is_err(), "accepted {input:?}");
    }
}
