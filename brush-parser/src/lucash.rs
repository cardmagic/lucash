//! Process-wide switches for the lucash shell. The `lucash` binary turns
//! them on before it parses a program. The `brush` binary turns on none of
//! them, so it stays pure bash.

use std::sync::atomic::{AtomicBool, Ordering};

static JSON_TRANSFORM: AtomicBool = AtomicBool::new(false);

/// Turns on the `J` transform, `${name@J}`, in this process. It gives the
/// JSON text of a variable. The word parser keeps the result of each parse,
/// so call this before the first parse.
pub fn enable_json_transform() {
    JSON_TRANSFORM.store(true, Ordering::Relaxed);
}

/// Returns `true` if [`enable_json_transform`] ran in this process.
pub(crate) fn json_transform_enabled() -> bool {
    JSON_TRANSFORM.load(Ordering::Relaxed)
}

#[cfg(test)]
mod tests {
    use crate::{
        ParserOptions,
        word::{ParameterExpr, ParameterTransformOp, WordPiece, parse},
    };

    fn is_json_transform(text: &str) -> bool {
        parse(text, &ParserOptions::default()).is_ok_and(|pieces| {
            pieces.iter().any(|piece| {
                matches!(
                    &piece.piece,
                    WordPiece::ParameterExpansion(ParameterExpr::Transform {
                        op: ParameterTransformOp::ToJson,
                        ..
                    })
                )
            })
        })
    }

    #[test]
    fn the_json_transform_parses_only_after_lucash_turns_it_on() {
        assert!(parse("${before@J}", &ParserOptions::default()).is_err());
        assert!(!is_json_transform("${before@J}"));
        super::enable_json_transform();
        assert!(is_json_transform("${after@J}"));
    }
}
