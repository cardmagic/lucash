//! Translates lucash syntax into bash that the brush engine runs.
//!
//! Each output line comes from the input line with the same number, so line
//! numbers in errors stay correct.

pub mod expression;
pub mod types;

mod declaration;
mod signature;

#[cfg(test)]
mod expression_tests;
#[cfg(test)]
mod tests;
#[cfg(test)]
mod types_tests;

/// Returns the bash text for a lucash program.
pub fn translate(source: &str) -> String {
    source.split_inclusive('\n').map(translate_line).collect()
}

fn translate_line(line: &str) -> String {
    let (text, newline) = line
        .strip_suffix('\n')
        .map_or((line, ""), |text| (text, "\n"));
    translate_text(text).map_or_else(|| line.to_owned(), |bash| format!("{bash}{newline}"))
}

fn translate_text(text: &str) -> Option<String> {
    signature::parse(text)
        .map(|signature| signature.to_bash())
        .or_else(|| declaration::parse(text).map(|declaration| declaration.to_bash()))
}
