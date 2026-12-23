//! Typed output extraction for native structural rows and memo epochs.

use crate::{
    packed_command::{number, variable},
    packed_terms::PackedTerms,
};

/// Gets exact counts and epochs into distinct named outputs.
pub fn counts<'a>(arena: &PackedTerms, words: &'a [String]) -> Result<Vec<(&'a str, u64)>, String> {
    let [nodes, rewrites, node_epoch, rewrite_epoch] = words else {
        return Err(String::from("invalid packed term count arguments"));
    };
    let (node_count, rewrite_count, node_generation, rewrite_generation) = arena.counts();
    let values = [
        u64::try_from(node_count).map_err(|_| "node cache count overflow")?,
        u64::try_from(rewrite_count).map_err(|_| "rewrite cache count overflow")?,
        u64::from(node_generation),
        u64::from(rewrite_generation),
    ];
    let mut result = Vec::new();
    for (name, value) in [nodes, rewrites, node_epoch, rewrite_epoch]
        .into_iter()
        .zip(values)
    {
        let name = variable(name)?;
        if result.iter().any(|(prior, _)| *prior == name) {
            return Err(String::from("packed count output names must differ"));
        }
        result.push((name, value));
    }
    Ok(result)
}

/// Gets a validated immutable row into distinct named outputs.
pub fn row<'a>(arena: &PackedTerms, words: &'a [String]) -> Result<Vec<(&'a str, u64)>, String> {
    let [id, tag, first, second, third, depth, flags] = words else {
        return Err(String::from("invalid packed term row arguments"));
    };
    let record = arena.row(number(id)?)?;
    let [left, middle, right] = record.key.fields;
    let names = [tag, first, second, third, depth, flags];
    let vals = [
        record.key.tag,
        left,
        middle,
        right,
        record.free_depth,
        record.flags,
    ];
    let mut result = Vec::new();
    for (name, value) in names.into_iter().zip(vals) {
        let name = variable(name)?;
        if result.iter().any(|(prior, _)| *prior == name) {
            return Err(String::from("packed row output names must differ"));
        }
        result.push((name, u64::from(value)));
    }
    Ok(result)
}
