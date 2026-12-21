use super::tests::{HEAD, messages, with_head};

#[test]
fn a_value_of_an_unknown_type_gives_no_error() {
    let lines = "function lookup(name: string): string {
  echo \"$name\"
}
const value = lookup(\"web\")
const n = value.hostname
";

    assert_eq!(with_head(lines), Vec::<String>::new());
}

#[test]
fn outside_data_with_an_open_type_gives_no_error() {
    let lines = "const settings: Record<string, string> = \"$(cat settings.json)\"
const raw: any = \"$(cat settings.json)\"
const data: unknown = \"$(cat settings.json)\"
const a = settings.anything
const b = raw.host.port
const c = raw.first()
";

    assert_eq!(with_head(lines), Vec::<String>::new());
    assert_eq!(
        with_head("const d: unknown = \"x\"\nif (d.host == \"a\") { echo a }\n"),
        Vec::<String>::new()
    );
}

#[test]
fn an_optional_field_of_the_type_gives_no_error() {
    let lines = "type Server = { host: string; port?: number }
const web: Server = { host: \"a\" }
const p = web.port
";

    assert_eq!(with_head(lines), Vec::<String>::new());
}

#[test]
fn a_var_without_a_type_gives_no_error() {
    let lines = "var spot = { name: \"web\" }
spot=other
const n = spot.hostname
";

    assert_eq!(
        messages(&format!("{}{lines}", HEAD.replace("# typed: strong\n", ""))),
        Vec::<String>::new()
    );
}

#[test]
fn a_name_with_more_than_one_declaration_gives_no_error() {
    let lines = "type Other = { other: number }
function show(config: Other) {
  const p = config.other
}
";

    assert_eq!(with_head(lines), Vec::<String>::new());
}

#[test]
fn an_arrow_parameter_hides_a_name_of_the_same_name() {
    assert_eq!(
        with_head("const labels = ports.map(host => host.size)\n"),
        Vec::<String>::new()
    );
}

#[test]
fn a_union_of_kinds_gives_no_error() {
    assert_eq!(
        with_head("var v: string | string[] = \"a\"\nconst u = v.toUpperCas()\n"),
        Vec::<String>::new()
    );
}

#[test]
fn a_const_in_a_function_body_is_not_seen_outside_the_function() {
    let lines = "function show() {
  const port: number = 80
  echo \"$port\"
}
show
port=\"8080\"
const n = port.length
function other() {
  if (port.length > 2) { echo long }
}
";

    assert_eq!(
        messages(&format!("{}{lines}", HEAD.replace("# typed: strong\n", ""))),
        Vec::<String>::new()
    );
}

#[test]
fn a_const_in_a_block_on_a_call_is_not_seen_after_the_block() {
    let lines = "function twice(body: block) {
  \"$body\"
  \"$body\"
}
twice do
  const port: number = 80
  echo \"$port\"
done
port=\"8080\"
const n = port.length
";

    assert_eq!(
        messages(&format!("{}{lines}", HEAD.replace("# typed: strong\n", ""))),
        Vec::<String>::new()
    );
}
