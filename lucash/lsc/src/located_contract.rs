//! A contract and the file of the function that it describes, so that an
//! error on an imported clause shows where the clause is.

use lucash_syntax::contract::{Clause, Contract};

/// A contract and the file that defines its function, when that file is not
/// the file of the call.
pub struct LocatedContract {
    /// The contract of the function.
    pub contract: Contract,
    /// The file of an imported function, or `None` in the same file.
    pub file: Option<String>,
}

impl LocatedContract {
    /// Returns the place of a clause, with its file when the function is
    /// imported.
    pub fn location(&self, clause: &Clause) -> String {
        self.file.as_ref().map_or_else(
            || format!("line {}", clause.line),
            |file| format!("{file}:{}", clause.line),
        )
    }
}
