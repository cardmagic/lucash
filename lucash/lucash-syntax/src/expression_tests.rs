use crate::expression::{Expression, member_offsets, name_offsets, parse};

#[test]
fn an_array_of_strings_parses_to_an_array_of_text() {
    assert_eq!(
        parse("[\"web1\", \"web2\", \"db1\"]"),
        Ok(Expression::Array(vec![
            Expression::Text(String::from("web1")),
            Expression::Text(String::from("web2")),
            Expression::Text(String::from("db1")),
        ]))
    );
}

#[test]
fn an_unclosed_array_is_an_error() {
    assert!(parse("[\"web1\"").is_err());
}

#[test]
fn a_record_with_bare_keys_and_numbers_parses_to_a_record() {
    assert_eq!(
        parse("{ web1: 8080, db1: 5432 }"),
        Ok(Expression::Record(vec![
            (
                String::from("web1"),
                Expression::Number(String::from("8080"))
            ),
            (
                String::from("db1"),
                Expression::Number(String::from("5432"))
            ),
        ]))
    );
}

#[test]
fn a_record_without_a_colon_after_a_key_is_an_error() {
    assert!(parse("{ web1 8080 }").is_err());
}

#[test]
fn a_method_call_with_an_arrow_function_parses_to_a_call_tree() {
    let starts_with_web = Expression::Call {
        receiver: Box::new(Expression::Name(String::from("h"))),
        method: String::from("startsWith"),
        arguments: vec![Expression::Text(String::from("web"))],
    };

    assert_eq!(
        parse("hosts.filter(h => h.startsWith(\"web\"))"),
        Ok(Expression::Call {
            receiver: Box::new(Expression::Name(String::from("hosts"))),
            method: String::from("filter"),
            arguments: vec![Expression::Arrow {
                parameters: vec![String::from("h")],
                body: Box::new(starts_with_web),
            }],
        })
    );
}

#[test]
fn null_parses_to_the_null_literal() {
    assert_eq!(parse("null"), Ok(Expression::Null));
}

#[test]
fn children_gives_the_direct_parts_of_an_expression_in_source_order() {
    let parsed = parse("a ? [b, -c] : { k: !d } ?? e.m(f, x => g)").unwrap();
    let expected = ["a", "[b, -c]", "{ k: !d } ?? e.m(f, x => g)"].map(|text| parse(text).unwrap());

    assert_eq!(parsed.children(), expected.iter().collect::<Vec<_>>());
    let parts = ["b", "-c"].map(|text| parse(text).unwrap());
    assert_eq!(
        parse("[b, -c]").unwrap().children(),
        parts.iter().collect::<Vec<_>>()
    );
    assert_eq!(parse("{ k: !d }").unwrap().children().len(), 1);
    assert_eq!(parse("e.m(f, x => g)").unwrap().children().len(), 3);
    assert_eq!(
        parse("\"$x\"").unwrap().children(),
        Vec::<&Expression>::new()
    );
}

#[test]
fn a_standalone_bare_command_substitution_uses_the_existing_template_effect() {
    assert_eq!(parse("$(add 2 3)"), parse("\"$(add 2 3)\""));
    assert_eq!(parse("$(echo 'a)')"), parse("\"$(echo 'a)')\""));
    assert!(parse("$(add 2 3) + 1").is_err());
    assert!(parse("$(add 2 3").is_err());
    assert!(parse("$((1 + 2))").is_err());
}

#[test]
fn a_parenthesis_inside_parameter_expansion_does_not_close_a_command() {
    for command in [
        "printf %s ${value:-)}",
        "printf %s ${value:-${other:-)}}",
        "printf %s ${value:-$(echo ')')}",
    ] {
        assert_eq!(
            parse(&format!("$({command})")),
            Ok(Expression::Template(vec![
                crate::expression::TemplatePart::Command(command.to_owned())
            ]))
        );
    }
}

#[test]
fn backquoted_commands_inside_parameter_expansions_keep_their_delimiters() {
    for command in [
        "printf %s ${value:-`printf '%s' '} )'`}",
        r"printf %s ${value:-`printf %s \`printf '%s' '} )'\``}",
        r"printf %s ${value:-`printf '%s' '\`} )'`}",
    ] {
        assert_eq!(
            parse(&format!("$({command})")),
            Ok(Expression::Template(vec![
                crate::expression::TemplatePart::Command(command.to_owned())
            ]))
        );
    }
    assert!(parse("$(printf %s ${value:-`printf '} )'})").is_err());
}

#[test]
fn member_offsets_gives_the_place_of_each_member_name_in_source_order() {
    assert_eq!(member_offsets("a.b.c(d.e)"), Ok(vec![2, 4, 8]));
    assert_eq!(member_offsets("a?.b ?? c?.[0]"), Ok(vec![3]));
    assert_eq!(member_offsets("1.5 + x.y"), Ok(vec![8]));
    assert_eq!(member_offsets("$(cat x.json)"), Ok(Vec::new()));
}

#[test]
fn member_offsets_reads_quotes_and_commands_as_the_parser_does() {
    assert_eq!(
        member_offsets("'a.b' + \"c.d ${ {k: a.b}.k } $(echo ${v%)} ${v%.z} `echo )`)\" + e.f"),
        Ok(vec![22, 25, 66])
    );
}

#[test]
fn name_offsets_gives_the_place_of_each_name_that_the_expression_reads() {
    assert_eq!(name_offsets("hots + hots"), Ok(vec![0, 7]));
    assert_eq!(name_offsets("\"hots: \" + hots"), Ok(vec![11]));
    assert_eq!(name_offsets("\"x$tag${other}y\""), Ok(vec![3, 8]));
    assert_eq!(name_offsets("\"${1} $2\""), Ok(vec![3, 7]));
    assert_eq!(name_offsets("ping(host)"), Ok(vec![5]));
    assert_eq!(name_offsets("xs.map(x => x + limit)"), Ok(vec![0, 12, 16]));
    assert_eq!(name_offsets("true || null"), Ok(vec![]));
}
