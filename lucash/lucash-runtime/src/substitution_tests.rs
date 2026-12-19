use crate::{
    evaluate::{Names, evaluate},
    substitutions::{CommandNames, commands},
    value::Value,
};

struct NoNames;

impl Names for NoNames {
    fn value_of(&self, _name: &str) -> Option<Value> {
        None
    }
}

fn parsed(text: &str) -> lucash_syntax::expression::Expression {
    lucash_syntax::expression::parse(text).unwrap()
}

#[test]
fn commands_finds_each_substitution_in_each_kind_of_expression() {
    let expression = parsed(
        "[\"$(a)\", { k: \"$(b)\" }, \"$(c)\".startsWith(\"$(d)\"), !(\"$(e)\" == \"$(f)\"), x => \"$(g)\"]",
    );

    assert_eq!(commands(&expression), ["a", "b", "c", "d", "e", "f", "g"]);
    assert_eq!(commands(&parsed("1 < 2 && true")), Vec::<&str>::new());
}

#[test]
fn a_substitution_gives_the_output_of_its_command() {
    let names = CommandNames::new(
        vec![(String::from("date"), String::from("Monday"))],
        &NoNames,
    );

    assert_eq!(
        evaluate(&parsed("\"day: $(date)\""), &names),
        Ok(Value::Text(String::from("day: Monday")))
    );
    assert_eq!(names.value_of("day"), None);
}

#[test]
fn a_substitution_without_an_output_is_an_error() {
    assert_eq!(
        evaluate(&parsed("\"$(date)\""), &NoNames)
            .unwrap_err()
            .to_string(),
        "`$(date)` can run only in the value of a const or var"
    );
}
