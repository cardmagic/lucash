use crate::expression::{Expression, parse};

fn name(text: &str) -> Expression {
    Expression::Name(String::from(text))
}

fn member(object: Expression, key: &str) -> Expression {
    Expression::Member {
        object: Box::new(object),
        key: String::from(key),
    }
}

fn index(object: Expression, at: Expression) -> Expression {
    Expression::Index {
        object: Box::new(object),
        index: Box::new(at),
    }
}

fn optional(inner: Expression) -> Expression {
    Expression::Optional(Box::new(inner))
}

#[test]
fn a_dot_and_a_name_read_a_member() {
    assert_eq!(
        parse("server.host.length"),
        Ok(member(member(name("server"), "host"), "length"))
    );
}

#[test]
fn brackets_read_an_element_with_any_expression() {
    assert_eq!(
        parse("hosts[i + 1][\"name\"]"),
        Ok(index(
            index(name("hosts"), parse("i + 1").unwrap()),
            Expression::Text(String::from("name"))
        ))
    );
}

#[test]
fn a_question_dot_marks_the_value_before_it_as_optional() {
    assert_eq!(
        parse("server?.host"),
        Ok(member(optional(name("server")), "host"))
    );
    assert_eq!(
        parse("hosts?.[0]"),
        Ok(index(
            optional(name("hosts")),
            Expression::Number(String::from("0"))
        ))
    );
    assert_eq!(
        parse("text?.trim()"),
        Ok(Expression::Call {
            receiver: Box::new(optional(name("text"))),
            method: String::from("trim"),
            arguments: vec![],
        })
    );
}

#[test]
fn access_binds_before_not_and_minus() {
    assert_eq!(
        parse("-hosts.length"),
        Ok(Expression::Negate(Box::new(member(
            name("hosts"),
            "length"
        ))))
    );
}

#[test]
fn a_member_needs_a_name_and_an_index_needs_its_bracket() {
    assert!(parse("hosts.").is_err());
    assert!(parse("hosts.1").is_err());
    assert!(parse("hosts?.").is_err());
    assert!(parse("hosts[0").is_err());
}

#[test]
fn children_of_an_access_are_its_object_and_its_index() {
    let parsed = parse("hosts?.[i]").unwrap();

    assert_eq!(
        parsed.children(),
        vec![&optional(name("hosts")), &name("i")]
    );
    assert_eq!(parse("a.b").unwrap().children(), vec![&name("a")]);
}
