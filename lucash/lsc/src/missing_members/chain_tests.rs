use super::tests::{error, with_head};

#[test]
fn the_type_of_a_required_object_field_is_known() {
    assert_eq!(
        with_head("const a = config.host.toUpperCas()\n"),
        [error(7, 23, "a string has no method `toUpperCas`")]
    );
    assert_eq!(
        with_head("const a = config.host.toUpperCase()\n"),
        Vec::<String>::new()
    );
}

#[test]
fn array_map_and_each_results_still_have_array_members() {
    assert_eq!(
        with_head("const a = ports.map(p => p).size\nconst b = ports.each(p => p).size\n"),
        [
            error(7, 29, "an array has no property `size`"),
            error(8, 30, "an array has no property `size`"),
        ]
    );
    assert_eq!(
        with_head("const a = ports.map(p => p).length\nconst b = ports.each(p => p).length\n"),
        Vec::<String>::new()
    );
}
