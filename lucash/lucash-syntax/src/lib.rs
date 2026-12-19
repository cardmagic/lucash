//! Translates lucash syntax into bash that the brush engine runs.
//!
//! Each output line comes from the input line with the same number, so line
//! numbers in errors stay correct.

mod signature;

#[cfg(test)]
mod tests;

/// Returns the bash text for a lucash program.
pub fn translate(source: &str) -> String {
    source.split_inclusive('\n').map(translate_line).collect()
}

fn translate_line(line: &str) -> String {
    let (text, newline) = line
        .strip_suffix('\n')
        .map_or((line, ""), |text| (text, "\n"));
    signature::parse(text).map_or_else(
        || line.to_owned(),
        |signature| format!("{}{newline}", signature.to_bash()),
    )
}
