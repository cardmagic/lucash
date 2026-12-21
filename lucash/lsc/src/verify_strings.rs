//! SMT string operations and the unique decomposition into whitespace and trimmed text.

use crate::verify_encode::{Checked, Sort, Term, string};
use std::fmt::Write as _;

pub fn length(receiver: Term, key: &str) -> Checked<Term> {
    if key != "length" {
        return Err("unsupported property");
    }
    let text = receiver.require(Sort::Text)?;
    Ok(Term::new(Sort::Real, format!("(to_real (str.len {text}))")))
}

pub fn method(
    receiver: Term,
    method: &str,
    arguments: &[Term],
    assertions: &mut String,
) -> Checked<Term> {
    if method == "trim" && arguments.is_empty() {
        if let Some(literal) = &receiver.literal {
            return string(literal.trim());
        }
        return trim(&receiver.require(Sort::Text)?, assertions);
    }
    let text = receiver.require(Sort::Text)?;
    let [value] = arguments else {
        return Err("unsupported string arguments");
    };
    if value.sort != Sort::Text {
        return Err("non-string argument");
    }
    let argument = &value.text;
    let predicate = match method {
        "startsWith" => format!("(str.prefixof {argument} {text})"),
        "endsWith" => format!("(str.suffixof {argument} {text})"),
        "includes" => format!("(str.contains {text} {argument})"),
        _ => return Err("unsupported string method"),
    };
    Ok(Term::new(Sort::Bool, predicate))
}

fn trim(text: &str, assertions: &mut String) -> Checked<Term> {
    let index = assertions.len();
    let middle = format!("trim{index}");
    let whitespace = "\t\n\u{b}\u{c}\r \u{85}\u{a0}\u{1680}\u{2000}\u{2001}\u{2002}\u{2003}\u{2004}\u{2005}\u{2006}\u{2007}\u{2008}\u{2009}\u{200a}\u{2028}\u{2029}\u{202f}\u{205f}\u{3000}";
    let characters = whitespace
        .chars()
        .filter(|character| !matches!(character, '\t'..='\r' | '\u{2000}'..='\u{200a}'))
        .map(|character| format!("(str.to.re \"\\u{{{:x}}}\")", u32::from(character)))
        .chain([
            r#"(re.range "\u{9}" "\u{d}")"#.to_owned(),
            r#"(re.range "\u{2000}" "\u{200a}")"#.to_owned(),
        ])
        .collect::<Vec<_>>()
        .join(" ");
    let set = string(whitespace)?.text;
    let _ = writeln!(assertions, "(declare-const {middle} String)");
    for side in ["left", "right"] {
        let _ = writeln!(assertions, "(declare-const {side}{index} String)");
        let _ = writeln!(
            assertions,
            "(assert (str.in.re {side}{index} (re.* (re.union {characters}))))"
        );
    }
    let _ = writeln!(
        assertions,
        "(assert (= {text} (str.++ left{index} {middle} right{index})))"
    );
    let _ = writeln!(
        assertions,
        "(assert (or (= {middle} \"\") (and
        (not (str.contains {set} (str.at {middle} 0)))
        (not (str.contains {set} (str.at {middle} (- (str.len {middle}) 1)))))))"
    );
    Ok(Term::new(Sort::Text, middle))
}
