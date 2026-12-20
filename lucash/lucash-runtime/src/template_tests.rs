use crate::{
    evaluate::{Names, evaluate},
    value::Value,
};

struct Shell;

impl Names for Shell {
    fn value_of(&self, name: &str) -> Option<Value> {
        let text = |value: &str| Value::Text(String::from(value));
        match name {
            "HOME" => Some(text("/home/user")),
            "hosts" => Some(Value::Array(vec![text("web1"), text("web2")])),
            "enabled" => Some(Value::Boolean(true)),
            "ports" => Some(Value::Record(vec![(String::from("web1"), text("80"))])),
            _ => None,
        }
    }
}

fn value_of(expression: &str) -> Value {
    let expression = lucash_syntax::expression::parse(expression).unwrap();
    evaluate(&expression, &Shell).unwrap()
}

fn text(value: &str) -> Value {
    Value::Text(String::from(value))
}

#[test]
fn a_template_puts_the_text_of_a_variable_in_place_of_its_name() {
    assert_eq!(value_of("\"$HOME/projects\""), text("/home/user/projects"));
}

#[test]
fn a_template_puts_the_first_element_of_an_array_in_place_of_its_name() {
    assert_eq!(value_of("\"first: $hosts\""), text("first: web1"));
}

#[test]
fn a_template_puts_empty_text_in_place_of_a_record() {
    assert_eq!(value_of("\"[$ports]\""), text("[]"));
}

#[test]
fn a_template_puts_empty_text_in_place_of_a_name_that_is_not_set() {
    assert_eq!(value_of("\"[$MISSING]\""), text("[]"));
}

#[test]
fn a_template_puts_the_text_of_a_boolean_in_place_of_its_name() {
    assert_eq!(value_of("\"enabled=$enabled\""), text("enabled=true"));
}

#[test]
fn a_template_in_an_arrow_function_puts_the_text_of_a_number() {
    assert_eq!(
        value_of("[10, 20].filter(x => \"<$x>\".startsWith(\"<1\"))"),
        Value::Array(vec![Value::Number(String::from("10"))])
    );
}

#[test]
fn an_expression_in_braces_puts_the_text_of_its_value_in_the_string() {
    assert_eq!(
        value_of("\"n=${1 + 2} ${1 < 2} [${null}] ${\"x\" + \"y\"}\""),
        text("n=3 true [] xy")
    );
}

#[test]
fn an_array_or_a_record_in_braces_gives_its_json_text() {
    assert_eq!(
        value_of("\"${[1, \"a\"]} ${{ k: true }}\""),
        text("[1,\"a\"] {\"k\":true}")
    );
}

#[test]
fn a_lone_name_in_braces_keeps_the_rules_of_a_bash_name() {
    assert_eq!(value_of("\"${hosts} [${ports}]\""), text("web1 []"));
}

#[test]
fn single_quotes_give_raw_text() {
    assert_eq!(value_of("'$HOME'"), text("$HOME"));
}
