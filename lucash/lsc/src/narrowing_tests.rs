use lucash_syntax::types::{Type, parse};

use crate::{
    expression_types::Names,
    narrowing::{Guard, narrow, narrowed_names, regions},
};

fn names(entries: &[(&str, &str)]) -> Names {
    entries
        .iter()
        .map(|(name, text)| ((*name).to_owned(), parse(text).unwrap()))
        .collect()
}

fn narrowed(type_text: &str, guard: &Guard) -> String {
    narrow(&parse(type_text).unwrap(), guard).to_string()
}

#[test]
fn typeof_keeps_the_members_of_its_kind() {
    let number = Guard::TypeOf(String::from("number"));

    assert_eq!(narrowed("string | number | null", &number), "number");
    assert_eq!(narrowed("8080 | \"auto\"", &number), "8080");
    assert_eq!(narrowed("unknown", &number), "number");
    assert_eq!(narrowed("string | number", &Guard::not(&number)), "string");
    assert_eq!(
        narrowed("unknown", &Guard::TypeOf(String::from("object"))),
        "any[] | Record<string, any>"
    );
}

#[test]
fn a_null_check_removes_or_keeps_null() {
    assert_eq!(narrowed("string | null", &Guard::NotNull), "string");
    assert_eq!(
        narrowed("string | null", &Guard::not(&Guard::NotNull)),
        "null"
    );
    assert_eq!(narrowed("string[] | null", &Guard::NotNull), "string[]");
}

#[test]
fn regions_finds_the_branches_of_an_if_with_a_condition_that_narrows() {
    let source = "var port: number | null = null\nif (port != null) {\n  const p: number = port\n} else {\n  echo none\n}\nif (typeof port == \"number\") {\n  echo \"$port\"\n}\n";

    let found = regions(source);

    assert_eq!(found.len(), 3);
    assert_eq!((found[0].first_line, found[0].last_line), (3, 3));
    assert_eq!(found[0].guards, [(String::from("port"), Guard::NotNull)]);
    assert_eq!((found[1].first_line, found[1].last_line), (5, 5));
    assert_eq!(
        found[1].guards,
        [(String::from("port"), Guard::not(&Guard::NotNull))]
    );
    assert_eq!((found[2].first_line, found[2].last_line), (8, 8));
    assert_eq!(
        found[2].guards,
        [(String::from("port"), Guard::TypeOf(String::from("number")))]
    );
}

#[test]
fn a_block_inside_a_branch_does_not_end_the_branch() {
    let source = "if (null != host) {\n  for (const h of hosts) {\n    echo \"$h\"\n  }\n  const name: string = host\n}\n";

    let found = regions(source);

    assert_eq!(found.len(), 1);
    assert_eq!((found[0].first_line, found[0].last_line), (2, 5));
}

#[test]
fn each_part_of_an_and_narrows_the_true_branch() {
    let source = "if (a != null && typeof b == \"string\") {\n  echo hi\n} else {\n  echo no\n}\n";

    let found = regions(source);

    assert_eq!(
        found[0].guards,
        [
            (String::from("a"), Guard::NotNull),
            (String::from("b"), Guard::TypeOf(String::from("string")))
        ]
    );
    assert_eq!(found.len(), 1);
}

#[test]
fn a_condition_that_does_not_narrow_gives_no_region() {
    assert_eq!(regions("if (count > 2) {\n  echo hi\n}\n"), Vec::new());
    assert_eq!(
        regions("if [ -n \"$x\" ]; then\n  echo hi\nfi\n"),
        Vec::new()
    );
}

#[test]
fn narrowed_names_apply_each_region_that_holds_the_line() {
    let source = "if (port != null) {\n  if (typeof port == \"number\") {\n    echo hi\n  }\n}\n";
    let declared = names(&[("port", "string | number | null"), ("host", "string")]);

    let inner = narrowed_names(&declared, &regions(source), 3);
    let outer = narrowed_names(&declared, &regions(source), 4);
    let after = narrowed_names(&declared, &regions(source), 5);

    assert_eq!(inner.get("port"), Some(&Type::Number));
    assert_eq!(
        outer.get("port").map(ToString::to_string),
        Some(String::from("string | number"))
    );
    assert_eq!(after.get("port"), declared.get("port"));
    assert_eq!(inner.get("host"), Some(&Type::String));
}

#[test]
fn a_region_narrows_the_names_of_a_const_value_on_its_lines() {
    let source = "var port: number | null = null\nconst p: number = port\n";
    let program = crate::parse(&lucash_syntax::translate(source)).unwrap();
    let found = crate::calls::walk(&program);
    let aliases = crate::aliases::Aliases::default();
    let region = crate::narrowing::Region {
        first_line: 2,
        last_line: 2,
        guards: vec![(String::from("port"), Guard::NotNull)],
    };

    let narrowed = crate::expression_types::errors("deploy.lsh", &found, &aliases, &[region]);
    let plain = crate::expression_types::errors("deploy.lsh", &found, &aliases, &[]);

    assert_eq!(narrowed, Vec::new());
    assert_eq!(
        plain.iter().map(ToString::to_string).collect::<Vec<_>>(),
        ["deploy.lsh:2:1: error: `p` must be a number, but the value is number | null"]
    );
}

#[test]
fn an_else_if_branch_has_its_own_guard() {
    let source = "if (typeof value == \"number\") {\n  echo number\n} else if (typeof value != \"string\") {\n  echo other\n}\n";

    let found = regions(source);

    assert_eq!(
        found[1].guards,
        [(
            String::from("value"),
            Guard::NotTypeOf(String::from("string"))
        )]
    );
    assert_eq!(
        narrowed("string | boolean | null", &found[1].guards[0].1),
        "boolean | null"
    );
}
