use super::tests::{error, with_head};

fn size_error(column: usize) -> Vec<String> {
    vec![error(7, column, "an array has no property `size`")]
}

#[test]
fn a_parenthesis_in_a_parameter_expansion_does_not_end_a_command() {
    assert_eq!(
        with_head("const pair = [\"$(echo ${HOME%)} ${HOME%.size})\", ports.size]\n"),
        size_error(56)
    );
    assert_eq!(
        with_head("const pair = [\"$(echo ${HOME:-)} ${HOME%.size})\", ports.size]\n"),
        size_error(57)
    );
}

#[test]
fn a_parenthesis_in_backquotes_does_not_end_a_command() {
    assert_eq!(
        with_head("const pair = [\"$(echo `echo )` ${HOME%.size})\", ports.size]\n"),
        size_error(55)
    );
}

#[test]
fn a_parenthesis_in_quotes_does_not_end_a_command() {
    assert_eq!(
        with_head("const pair = [\"$(echo \")\" ')' ${HOME%.size})\", ports.size]\n"),
        size_error(54)
    );
}
