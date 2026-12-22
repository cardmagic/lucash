//! The names that `read`, `mapfile`, `readarray`, and `printf -v` set. The
//! value of an option, such as the prompt in `read -p 'host: ' value`, is
//! not a name.

use brush_parser::ast::SimpleCommand;

/// The options of `read` that take a value. `-a` takes the name of an
/// array, which `read` sets. With `-a`, `read` sets no other name, and
/// only the last `-a` counts.
const READ_VALUES: [char; 8] = ['a', 'd', 'i', 'n', 'N', 'p', 't', 'u'];

/// The options of `mapfile` and `readarray` that take a value.
const MAPFILE_VALUES: [char; 7] = ['d', 'n', 'O', 's', 'u', 'C', 'c'];

/// The array that `mapfile` and `readarray` set when no name follows.
const MAPFILE: &str = "MAPFILE";

/// Returns the names that a command of input sets, or `None` for another
/// command. `words` are the arguments without their quotes.
pub fn input_names(command: &str, words: &[String]) -> Option<Vec<String>> {
    let names = match command {
        "read" => {
            let parsed = options(words, &READ_VALUES);
            match parsed.last_value_of('a') {
                Some(array) => vec![array],
                None => parsed
                    .operands
                    .iter()
                    .map(|operand| (*operand).to_owned())
                    .collect(),
            }
        }
        "mapfile" | "readarray" => {
            let parsed = options(words, &MAPFILE_VALUES);
            let array = parsed.operands.into_iter().next();
            vec![array.unwrap_or(MAPFILE).to_owned()]
        }
        "printf" => options(words, &['v'])
            .last_value_of('v')
            .into_iter()
            .collect(),
        _ => return None,
    };
    Some(names)
}

/// Returns `true` for `mapfile` or `readarray` with no array name, which
/// sets `MAPFILE`. The words are the same as for the rule for names that
/// are not set, also a `name=value` word such as the delimiter `x=y`.
pub fn sets_mapfile(command: &SimpleCommand) -> bool {
    let Some(name) = command
        .word_or_name
        .as_ref()
        .map(|word| brush_parser::unquote_str(&word.value))
        .filter(|name| matches!(name.as_str(), "mapfile" | "readarray"))
    else {
        return false;
    };
    let words: Vec<String> = crate::words::call_arguments(command)
        .flatten()
        .map(|word| brush_parser::unquote_str(&word.value))
        .collect();
    input_names(&name, &words).is_some_and(|names| names == [MAPFILE])
}

/// The options and the operands of a command.
#[derive(Default)]
struct Options<'word> {
    /// Each option that takes a value, with its value.
    values: Vec<(char, &'word str)>,
    /// The words after the options.
    operands: Vec<&'word str>,
}

impl<'word> Options<'word> {
    /// Returns the value of the last use of an option. Bash keeps only the
    /// last one, so `read -a first -a second` sets only `second`.
    fn last_value_of(&self, option: char) -> Option<String> {
        self.values
            .iter()
            .rfind(|(name, _value)| *name == option)
            .map(|(_name, value)| (*value).to_owned())
    }

    /// Reads a group of flags, such as `-rp`. The first flag in `valued`
    /// takes the rest of the group as its value, or else the next word.
    fn flags(
        &mut self,
        flags: &'word str,
        valued: &[char],
        rest: &mut impl Iterator<Item = &'word str>,
    ) {
        let Some((index, option)) = flags
            .char_indices()
            .find(|(_index, flag)| valued.contains(flag))
        else {
            return;
        };
        let attached = flags.get(index + option.len_utf8()..).unwrap_or_default();
        let value = if attached.is_empty() {
            rest.next()
        } else {
            Some(attached)
        };
        if let Some(value) = value {
            self.values.push((option, value));
        }
    }
}

/// Reads the options of a command, as the builtins do: the options end at
/// `--` or at the first word that does not start with `-`.
fn options<'word>(words: &'word [String], valued: &[char]) -> Options<'word> {
    let mut parsed = Options::default();
    let mut rest = words.iter().map(String::as_str);
    while let Some(word) = rest.next() {
        if word == "--" {
            parsed.operands.extend(rest);
            break;
        }
        let Some(flags) = word.strip_prefix('-').filter(|flags| !flags.is_empty()) else {
            parsed.operands.push(word);
            parsed.operands.extend(rest);
            break;
        };
        parsed.flags(flags, valued, &mut rest);
    }
    parsed
}
