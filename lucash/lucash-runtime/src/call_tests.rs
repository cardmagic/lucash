use std::cell::RefCell;

use crate::{
    effects::{Effect, Recorder},
    evaluate::{EvaluationError, Names, evaluate},
    value::Value,
};

/// Names that answer each effect with its text and keep each effect in
/// order.
#[derive(Default)]
struct Runner {
    effects: RefCell<Vec<Effect>>,
}

impl Names for Runner {
    fn value_of(&self, _name: &str) -> Option<Value> {
        None
    }

    fn outcome(&self, effect: &Effect) -> Result<Value, EvaluationError> {
        self.effects.borrow_mut().push(effect.clone());
        Ok(Value::Text(match effect {
            Effect::Command(command) => command.clone(),
            Effect::Call { name, words } => format!("{name}:{}", words.join("|")),
        }))
    }
}

fn effects_of(expression: &str) -> (Result<Value, EvaluationError>, Vec<Effect>) {
    let runner = Runner::default();
    let parsed = lucash_syntax::expression::parse(expression).unwrap();
    let value = evaluate(&parsed, &runner);
    (value, runner.effects.into_inner())
}

fn call(name: &str, words: &[&str]) -> Effect {
    Effect::Call {
        name: String::from(name),
        words: words.iter().map(|word| String::from(*word)).collect(),
    }
}

#[test]
fn a_call_gives_each_argument_its_words_as_bash_does_for_an_array() {
    let (value, effects) = effects_of("deploy(\"a b\", 2, true, [3, [4]], { k: \"v\" }, null)");

    assert_eq!(
        effects,
        [call("deploy", &["a b", "2", "true", "3", "[4]", "v"])]
    );
    assert_eq!(
        value,
        Ok(Value::Text(String::from("deploy:a b|2|true|3|[4]|v")))
    );
}

#[test]
fn calls_and_commands_run_from_left_to_right_and_only_where_the_evaluation_reaches() {
    let (_value, effects) = effects_of(
        "[f(1), \"$(date)\", false && g(), true ? h() : k(), null?.m(z()), [5, 6].map(n => f(n))]",
    );

    assert_eq!(
        effects,
        [
            call("f", &["1"]),
            Effect::Command(String::from("date")),
            call("h", &[]),
            call("f", &["5"]),
            call("f", &["6"]),
        ]
    );
}

#[test]
fn a_method_call_on_a_name_that_is_not_declared_calls_the_function_of_a_namespace() {
    let (_value, effects) = effects_of("hosts.check(\"web1\")");

    assert_eq!(effects, [call("hosts.check", &["web1"])]);
}

struct NoNames;

impl Names for NoNames {
    fn value_of(&self, _name: &str) -> Option<Value> {
        None
    }
}

#[test]
fn a_call_outside_a_const_or_var_is_an_error() {
    let parsed = lucash_syntax::expression::parse("valid(1)").unwrap();

    assert_eq!(
        evaluate(&parsed, &NoNames).unwrap_err().to_string(),
        "a call of `valid` can run only in the value of a const or var"
    );
}

#[test]
fn a_recorder_asks_for_each_effect_once_and_then_gives_the_value() {
    let parsed = lucash_syntax::expression::parse("[f(1), f(2)].join(\"+\")").unwrap();
    let mut outcomes = Vec::new();
    let mut asked = Vec::new();
    let value = loop {
        let recorder = Recorder::new(&outcomes, &NoNames);
        match evaluate(&parsed, &recorder) {
            Ok(value) => break value,
            Err(error) => {
                let effect = error.pending().cloned().unwrap();
                asked.push(effect);
                outcomes.push(Value::Text(format!("v{}", outcomes.len() + 1)));
            }
        }
    };

    assert_eq!(asked, [call("f", &["1"]), call("f", &["2"])]);
    assert_eq!(value, Value::Text(String::from("v1+v2")));
}
