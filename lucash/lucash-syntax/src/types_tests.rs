use crate::types::{Field, Literal, Type, parse, parse_prefix};

fn boxed(inner: Type) -> Box<Type> {
    Box::new(inner)
}

fn text(value: &str) -> Type {
    Type::Literal(Literal::Text(value.to_owned()))
}

fn field(name: &str, value: Type) -> Field {
    Field {
        name: name.to_owned(),
        value,
        optional: false,
    }
}

#[test]
fn a_primitive_type_name_parses_to_that_type() {
    assert_eq!(parse("string"), Ok(Type::String));
    assert_eq!(parse("number"), Ok(Type::Number));
    assert_eq!(parse("integer"), Ok(Type::Integer));
    assert_eq!(parse("boolean"), Ok(Type::Boolean));
    assert_eq!(parse("null"), Ok(Type::Null));
    assert_eq!(parse("any"), Ok(Type::Any));
    assert_eq!(parse("unknown"), Ok(Type::Unknown));
}

#[test]
fn brackets_after_a_type_make_an_array_type() {
    assert_eq!(parse("string[]"), Ok(Type::Array(boxed(Type::String))));
    assert_eq!(
        parse("number[][]"),
        Ok(Type::Array(boxed(Type::Array(boxed(Type::Number)))))
    );
}

#[test]
fn record_with_two_type_arguments_makes_a_record_type() {
    assert_eq!(
        parse("Record<string, number>"),
        Ok(Type::Record(boxed(Type::String), boxed(Type::Number)))
    );
}

#[test]
fn a_record_type_can_hold_a_record_type() {
    assert_eq!(
        parse("Record<string, Record<string, number>>"),
        Ok(Type::Record(
            boxed(Type::String),
            boxed(Type::Record(boxed(Type::String), boxed(Type::Number)))
        ))
    );
}

#[test]
fn a_string_a_number_or_a_boolean_in_type_position_is_a_literal_type() {
    assert_eq!(parse("\"web1\""), Ok(text("web1")));
    assert_eq!(parse("'web1'"), Ok(text("web1")));
    assert_eq!(
        parse("8080"),
        Ok(Type::Literal(Literal::Number(String::from("8080"))))
    );
    assert_eq!(
        parse("-1.5"),
        Ok(Type::Literal(Literal::Number(String::from("-1.5"))))
    );
    assert_eq!(parse("true"), Ok(Type::Literal(Literal::Boolean(true))));
    assert_eq!(parse("false"), Ok(Type::Literal(Literal::Boolean(false))));
}

#[test]
fn a_bar_makes_a_union_of_its_members() {
    assert_eq!(
        parse("string | number"),
        Ok(Type::Union(vec![Type::String, Type::Number]))
    );
    assert_eq!(
        parse("| \"web1\" | \"db1\""),
        Ok(Type::Union(vec![text("web1"), text("db1")]))
    );
}

#[test]
fn brackets_bind_closer_than_a_bar_and_parentheses_group() {
    assert_eq!(
        parse("string | number[]"),
        Ok(Type::Union(vec![
            Type::String,
            Type::Array(boxed(Type::Number))
        ]))
    );
    assert_eq!(
        parse("(string | number)[]"),
        Ok(Type::Array(boxed(Type::Union(vec![
            Type::String,
            Type::Number
        ]))))
    );
}

#[test]
fn braces_make_an_object_type_with_semicolons_or_commas_between_fields() {
    let expected = Type::Object(vec![
        field("host", Type::String),
        Field {
            optional: true,
            ..field("port", Type::Number)
        },
    ]);

    assert_eq!(
        parse("{ host: string; port?: number }"),
        Ok(expected.clone())
    );
    assert_eq!(parse("{ host: string, port?: number, }"), Ok(expected));
    assert_eq!(parse("{}"), Ok(Type::Object(Vec::new())));
}

#[test]
fn a_quoted_field_name_can_hold_any_text() {
    assert_eq!(
        parse("{ \"content-type\": string }"),
        Ok(Type::Object(vec![field("content-type", Type::String)]))
    );
}

#[test]
fn another_name_is_the_name_of_an_alias() {
    assert_eq!(parse("Port"), Ok(Type::Alias(String::from("Port"))));
    assert_eq!(
        parse("hosts.Port"),
        Ok(Type::Alias(String::from("hosts.Port")))
    );
}

#[test]
fn text_that_is_not_a_type_is_an_error() {
    for text in [
        "",
        "string |",
        "Record<string>",
        "Map<string, number>",
        "{ host }",
        "{ host: }",
        "(string",
        "string number",
        "\"web1",
    ] {
        assert!(parse(text).is_err(), "{text}");
    }
}

#[test]
fn a_type_at_the_start_of_text_gives_its_length() {
    assert_eq!(
        parse_prefix("{ ok: boolean } {"),
        Ok((
            Type::Object(vec![field("ok", Type::Boolean)]),
            "{ ok: boolean }".len()
        ))
    );
    assert_eq!(parse_prefix("number = 80"), Ok((Type::Number, 6)));
    assert_eq!(
        parse_prefix("\"a, b\" | number, next"),
        Ok((
            Type::Union(vec![text("a, b"), Type::Number]),
            "\"a, b\" | number".len()
        ))
    );
}

#[test]
fn a_type_prints_as_its_canonical_text() {
    for (source, printed) in [
        ("string", "string"),
        ("'web1' |   \"db1\"", "\"web1\" | \"db1\""),
        ("(string | number)[]", "(string | number)[]"),
        ("Record<string,number[]>", "Record<string, number[]>"),
        ("{host:string,port?:8080}", "{ host: string; port?: 8080 }"),
        ("{ \"a b\": true }", "{ \"a b\": true }"),
        ("{}", "{}"),
        ("Port | null", "Port | null"),
        ("\"say \\\"hi\\\"\"", "\"say \\\"hi\\\"\""),
    ] {
        assert_eq!(parse(source).unwrap().to_string(), printed, "{source}");
    }
}

#[test]
fn numeric_type_nouns_have_the_right_article() {
    for (kind, noun) in [
        ("integer", "an integer"),
        ("integer[]", "an integer[]"),
        ("integer[][]", "an integer[][]"),
        ("Error[]", "an Error[]"),
        ("Error", "an Error"),
        ("number[]", "a number[]"),
        ("(integer | string)[]", "a (integer | string)[]"),
        ("Record<string, integer>", "a Record<string, integer>"),
    ] {
        assert_eq!(parse(kind).unwrap().noun(), noun);
    }
}
