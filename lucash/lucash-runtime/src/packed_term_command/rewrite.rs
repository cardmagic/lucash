//! Arguments and depth ceilings of the ordinary and explicit deep rewrites.

use crate::{
    packed_command::{number, variable},
    packed_terms::{MAX_DEEP_DEPTH, MAX_DEPTH, PackedTerms},
};

/// Gets the depth limit. Without one, a command uses the ceiling of its own
/// traversal. The arena clamps a larger limit to that ceiling.
fn depth_limit(op: u8, words: &[String]) -> Result<u32, String> {
    match (op, words) {
        (15 | 16, []) => Ok(MAX_DEEP_DEPTH),
        (_, []) => Ok(MAX_DEPTH),
        (_, [limit]) => number(limit),
        _ => Err(String::from("invalid packed recursion ceiling")),
    }
}

/// Runs one lift or substitution and gives its result ID and unused fuel.
pub(super) fn run<'a>(
    arena: &mut PackedTerms,
    words: &'a [String],
    op: u8,
) -> Result<Vec<(&'a str, u64)>, String> {
    let [output, balance, id, cutoff, value, fuel, depth @ ..] = words else {
        return Err(String::from("invalid packed term rewrite arguments"));
    };
    let output = variable(output)?;
    let balance = variable(balance)?;
    if output == balance {
        return Err(String::from("packed rewrite output names must differ"));
    }
    let mut remaining = u64::from(number(fuel)?);
    let limit = depth_limit(op, depth)?;
    let [id, cutoff, value] = [number(id)?, number(cutoff)?, number(value)?];
    let result = match op {
        2 => arena.lift_bounded(id, [cutoff, value, limit], &mut remaining)?,
        3 if cutoff == 0 => arena.substitute_bounded(id, [value, limit], &mut remaining)?,
        15 => arena.lift_deep_bounded(id, [cutoff, value, limit], &mut remaining)?,
        16 if cutoff == 0 => arena.substitute_deep_bounded(id, [value, limit], &mut remaining)?,
        _ => return Err(String::from("invalid packed term rewrite mode")),
    };
    Ok(vec![(output, u64::from(result)), (balance, remaining)])
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::packed_terms::{Shape, TermKey};

    const LIFTS: [u8; 2] = [2, 15];
    const SUBSTITUTIONS: [u8; 2] = [3, 16];

    /// A chain of nested applications that needs exactly `depth` levels.
    fn chain(depth: u32) -> (PackedTerms, u32) {
        let mut arena = PackedTerms::new(2000).unwrap();
        let leaf = TermKey {
            tag: 0,
            fields: [0, 0, 0],
            shape: Shape::Variable,
        };
        let mut root = arena.append(leaf, 0).unwrap();
        for _ in 1..depth {
            let node = TermKey {
                tag: 5,
                fields: [root, 0, 0],
                shape: Shape::Composite {
                    edges: 3,
                    binders: 0,
                },
            };
            root = arena.append(node, 0).unwrap();
        }
        (arena, root)
    }

    fn succeeds(op: u8, depth: u32, limit: Option<u32>) -> bool {
        let (mut arena, root) = chain(depth);
        let value = u32::from(LIFTS.contains(&op));
        let mut words: Vec<String> = ["row", "fuel"].map(String::from).to_vec();
        words.extend([root, 0, value, 10_000].map(|word| word.to_string()));
        words.extend(limit.map(|word| word.to_string()));
        let outcome = run(&mut arena, &words, op);
        if let Err(message) = &outcome {
            assert_eq!(message, "structural recursion limit exceeded");
        }
        outcome.is_ok()
    }

    #[test]
    fn each_traversal_defaults_and_clamps_to_its_own_ceiling() {
        for [ordinary, deep] in [LIFTS, SUBSTITUTIONS] {
            for limit in [None, Some(999), Some(u32::MAX)] {
                assert!(succeeds(ordinary, MAX_DEPTH, limit));
                assert!(!succeeds(ordinary, MAX_DEPTH + 1, limit));
                assert!(succeeds(deep, MAX_DEEP_DEPTH, limit));
                assert!(!succeeds(deep, MAX_DEEP_DEPTH + 1, limit));
            }
        }
    }

    #[test]
    fn an_explicit_smaller_limit_is_kept() {
        for op in [LIFTS, SUBSTITUTIONS].concat() {
            assert!(succeeds(op, 20, Some(20)));
            assert!(!succeeds(op, 20, Some(19)));
            assert!(!succeeds(op, 20, Some(0)));
        }
    }

    #[test]
    fn rejects_extra_limits_and_a_nonzero_substitution_cutoff() {
        let extra = ["1", "2"].map(String::from);
        assert!(depth_limit(15, &extra).is_err());
        assert!(depth_limit(2, &extra).is_err());
        for op in SUBSTITUTIONS {
            let (mut arena, _) = chain(1);
            let words = ["row", "fuel", "0", "1", "0", "10"].map(String::from);
            assert!(run(&mut arena, &words, op).is_err());
        }
    }
}
