use super::Word;
use crate::unset_names::name_uses::Form;

fn chars(text: &str) -> Vec<char> {
    text.chars().collect()
}

fn expansion(name: &str) -> Word {
    Word {
        name: chars(name),
        form: Form::Expansion,
    }
}

#[test]
fn a_place_with_no_match_in_the_source_gives_no_column() {
    assert_eq!(
        expansion("x").in_source(&chars("echo \"$x $x\""), &chars("echo \"$x\""), 10),
        None
    );
}

#[test]
fn a_place_in_a_changed_line_takes_the_column_of_the_same_place_in_the_source() {
    let translated = chars("f \"$x\" \"$x\"");
    let source = chars("long_name \"$x\" \"$x\"");

    assert_eq!(expansion("x").in_source(&translated, &source, 5), Some(13));
    assert_eq!(expansion("x").in_source(&translated, &source, 10), Some(18));
}
