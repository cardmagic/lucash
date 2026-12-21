use crate::{
    TypedFunction, translate, typed_functions,
    types::{BUILT_IN_NAMES, Type, assignable, parse},
};

const CALLER: &str = "\"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\"";

#[test]
fn the_block_type_name_parses_to_the_block_type() {
    assert_eq!(parse("block"), Ok(Type::Block));
    assert_eq!(
        parse("block | null"),
        Ok(Type::Union(vec![Type::Block, Type::Null]))
    );
}

#[test]
fn the_block_type_has_its_canonical_text_and_its_noun() {
    let block = parse("block").unwrap();

    assert_eq!(block.to_string(), "block");
    assert_eq!(block.noun(), "a block");
}

#[test]
fn a_block_type_does_not_take_all_text_and_is_not_json() {
    let block = parse("block").unwrap();

    assert!(!block.accepts_all_text());
    assert!(!block.is_structured());
}

#[test]
fn an_alias_cannot_take_the_name_block() {
    assert!(BUILT_IN_NAMES.contains(&"block"));
}

#[test]
fn a_block_is_text_so_it_goes_to_a_string_and_a_text_literal_goes_to_it() {
    let block = parse("block").unwrap();

    assert!(assignable(&block, &block));
    assert!(assignable(&block, &Type::String));
    assert!(assignable(&parse("\"greet\"").unwrap(), &block));
    assert!(!assignable(&Type::Number, &block));
    assert!(!assignable(&block, &Type::Number));
}

#[test]
fn a_block_parameter_gets_a_check_with_its_type() {
    let source = "function twice(body: block): boolean {\n";

    assert_eq!(
        translate(source),
        format!(
            "__lucash_signature_define twice body 'block' block ''; function twice {{ __lucash_local body=\"$1\"; __lucash_check_argument twice 1 body 'block' {CALLER} || return 2;\n"
        )
    );
}

#[test]
fn a_block_parameter_after_a_rest_parameter_gets_the_last_argument() {
    let source =
        "function with-options(label: string, ...options: string[], body: block): boolean {\n";

    assert_eq!(
        translate(source),
        format!(
            "__lucash_signature_define with-options label 'string' required '' options 'string[]' rest '' body 'block' block ''; function with-options {{ __lucash_local label=\"$1\" options=(\"${{@:2:$(( $# > 2 ? $# - 2 : 0 ))}}\") body=\"${{@: -1}}\"; __lucash_check_argument with-options 3 body 'block' {CALLER} || return 2;\n"
        )
    );
}

#[test]
fn typed_functions_lists_a_rest_parameter_before_a_block_with_its_dots() {
    let source = "function it(name: string, ...options: string[], body: block): boolean {\n}\n";

    assert_eq!(
        typed_functions(source),
        vec![TypedFunction {
            name: String::from("it"),
            parameter_types: vec![
                String::from("string"),
                String::from("...string[]"),
                String::from("block"),
            ],
            takes_empty: vec![false, false, false],
        }]
    );
}

#[test]
fn a_rest_parameter_before_a_parameter_that_is_not_a_block_stays_bash() {
    let source = "function run(...others: string[], body: string) {\n";

    assert_eq!(translate(source), source);
}
