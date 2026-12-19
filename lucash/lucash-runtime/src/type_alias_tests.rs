use brush_core::builtins::{Invocation, ParseArgs};
use lucash_syntax::types::parse;

use crate::{
    modules::Scope,
    type_alias::{TypeAlias, TypeAliases},
};

#[test]
fn an_alias_of_the_file_comes_before_a_global_alias() {
    let mut aliases = TypeAliases::default();
    aliases.bind(&[Scope::Global], "Port", &parse("string").unwrap());
    aliases.bind(
        &[Scope::File(String::from("deploy.lsh"))],
        "Port",
        &parse("number").unwrap(),
    );

    assert_eq!(
        aliases.lookup("deploy.lsh", "Port"),
        Some(&parse("number").unwrap())
    );
    assert_eq!(
        aliases.lookup("other.lsh", "Port"),
        Some(&parse("string").unwrap())
    );
    assert_eq!(aliases.lookup("other.lsh", "Host"), None);
}

#[test]
fn an_alias_binds_in_each_scope_of_its_file() {
    let mut aliases = TypeAliases::default();
    let scopes = [
        Scope::File(String::from("types.lsh")),
        Scope::File(String::from("main.lsh")),
    ];
    aliases.bind(&scopes, "Port", &parse("number").unwrap());

    assert!(aliases.lookup("types.lsh", "Port").is_some());
    assert!(aliases.lookup("main.lsh", "Port").is_some());
}

#[test]
fn the_alias_builtin_needs_four_words() {
    let invocation = Invocation::new("__lucash_type_alias", ["Port", "number"]);

    assert!(TypeAlias::parse(invocation).is_err());
}
