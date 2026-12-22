use super::Word;
use crate::unset_names::name_uses::Form;

fn chars(text: &str) -> Vec<char> {
    text.chars().collect()
}

#[test]
fn a_place_with_no_match_in_the_source_gives_no_column() {
    let word = Word {
        name: chars("x"),
        form: Form::Expansion,
    };

    assert_eq!(
        word.in_source(&chars("echo \"$x $x\""), &chars("echo \"$x\""), 10),
        None
    );
    assert_eq!(
        word.in_source(&chars("f \"$x\" \"$x\""), &chars("g \"$x\" \"$x\""), 10),
        Some(10)
    );
}
