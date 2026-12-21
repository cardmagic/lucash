use super::columns::member_offsets;

#[test]
fn each_name_after_a_dot_is_a_member_in_source_order() {
    assert_eq!(member_offsets("a.b.c(d.e)"), [2, 4, 8]);
    assert_eq!(member_offsets("a?.b ?? c?.[0]"), [3]);
}

#[test]
fn a_number_with_a_fraction_has_no_member() {
    assert_eq!(member_offsets("1.5 + x.y"), [8]);
}

#[test]
fn text_in_quotes_has_no_member_except_in_code() {
    assert_eq!(member_offsets("'a.b' + \"c.d\" + e.f"), [18]);
    assert_eq!(member_offsets("\"\\\".x ${ {k: a.b}.k }.y\""), [15, 18]);
}

#[test]
fn a_command_has_no_member() {
    assert_eq!(
        member_offsets("\"$(printf '%s' \"a.b\" $(echo c.d))\" + e.f"),
        [39]
    );
    assert_eq!(member_offsets("$(cat x.json)"), Vec::<usize>::new());
}
