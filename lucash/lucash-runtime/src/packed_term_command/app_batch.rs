//! Bounded canonical JSON application batches. This is a structural row decoder,
//! not a proof evaluator. Only exact canonical app records are accepted here.
use super::{Terms, opened};
use crate::{
    packed_command::{number, store_outputs, variable},
    packed_terms::{PackedTerms, Shape, TermKey},
};
use brush_core::{
    ExecutionContext, ShellExtensions,
    variables::{ShellValue, ShellVariable, ShellVariableUpdateTransform},
};
use std::ops::Range;

const MAX_BATCH: usize = 256;
const MAX_BYTES: usize = 32_768;
/// Position of the only text column. The other columns and the counter hold numbers.
const KIND: usize = 0;
/// Position of the scalar counter, after the array columns.
const COUNTER: usize = 5;

fn decimal(digits: &str) -> Result<u32, String> {
    if digits.is_empty()
        || digits.len() > 8
        || !digits.bytes().all(|byte| byte.is_ascii_digit())
        || (digits.len() > 1 && digits.starts_with('0'))
    {
        return Err("expected a bounded natural number".into());
    }
    number(digits)
}

fn parse_line(line: &str, expected: u32) -> Result<[u32; 3], String> {
    let body = line
        .strip_prefix("{\"app\":{\"arg\":")
        .ok_or("noncanonical application record")?;
    let (arg, body) = body
        .split_once(",\"fn\":")
        .ok_or("noncanonical application record")?;
    let (fun, id) = body
        .split_once("},\"ie\":")
        .ok_or("noncanonical application record")?;
    let id = decimal(
        id.strip_suffix('}')
            .ok_or("noncanonical application record")?,
    )?;
    let [left, right] = [decimal(fun)?, decimal(arg)?];
    if id != expected {
        return Err("nonsequential expression index".into());
    }
    if left >= id || right >= id {
        return Err("application child must precede expression index".into());
    }
    Ok([id, left, right])
}

fn parse_batch(raw: &str, start: u32) -> Result<Vec<[u32; 3]>, String> {
    if raw.is_empty() || raw.len() > MAX_BYTES || !raw.ends_with('\n') {
        return Err("invalid packed application batch size".into());
    }
    let mut rows = Vec::new();
    for line in raw.split_terminator('\n') {
        if rows.len() >= MAX_BATCH {
            return Err("packed application batch row limit".into());
        }
        let expected = start
            .checked_add(u32::try_from(rows.len()).map_err(|_| "batch ID overflow")?)
            .ok_or("batch ID overflow")?;
        rows.push(parse_line(line, expected)?);
    }
    Ok(rows)
}

fn append(
    arena: &mut PackedTerms,
    tag: u32,
    start: u32,
    rows: &[[u32; 3]],
) -> Result<Vec<[u32; 5]>, String> {
    if arena.len() != usize::try_from(start).map_err(|_| "batch ID overflow")? {
        return Err("native source expression ID mismatch".into());
    }
    let mut out = Vec::with_capacity(rows.len());
    for &[id, left, right] in rows {
        let key = TermKey {
            tag,
            fields: [left, right, 0],
            shape: Shape::Composite {
                edges: 3,
                binders: 0,
            },
        };
        if arena.append(key, 0)? != id {
            return Err("native source expression ID mismatch".into());
        }
        let term = arena.row(id)?;
        out.push([id, left, right, term.free_depth, term.flags]);
    }
    Ok(out)
}

/// Whether the attributes of a target store each value of its column unchanged.
/// Numbers survive the integer and case attributes. The kind `app` survives only
/// the lowercase attribute.
const fn keeps_values(column: usize, var: &ShellVariable) -> bool {
    let changes_kind = var.is_treated_as_integer()
        || matches!(
            var.get_update_transform(),
            ShellVariableUpdateTransform::Uppercase | ShellVariableUpdateTransform::Capitalize
        );
    column != KIND || !changes_kind
}

fn check_attributes(column: usize, var: &ShellVariable) -> Result<(), String> {
    if var.is_readonly() || var.lucash_type().is_some() {
        return Err("batch outputs require untyped writable variables".into());
    }
    if var.is_treated_as_nameref() {
        return Err("batch outputs cannot be name references".into());
    }
    if !keeps_values(column, var) {
        return Err("batch kind output has an incompatible attribute".into());
    }
    Ok(())
}

/// Accepts a declared but unassigned indexed array as an empty one.
fn check_rows(value: &ShellValue, ids: Range<u64>) -> Result<(), String> {
    if !value.is_indexed_array() {
        return Err("batch output must be an indexed array".into());
    }
    if let ShellValue::IndexedArray(values) = value
        && values.range(ids).next().is_some()
    {
        return Err("batch output row already exists".into());
    }
    Ok(())
}

fn check_counter(value: &ShellValue, start: u32) -> Result<(), String> {
    let ShellValue::String(value) = value else {
        return Err("batch counter needs scalar".into());
    };
    if number(value)? != start {
        return Err("batch counter mismatch".into());
    }
    Ok(())
}

/// Checks each target before the arena or a shell variable changes.
fn validate_targets<SE: ShellExtensions>(
    context: &ExecutionContext<'_, SE>,
    names: [&str; 6],
    start: u32,
    len: usize,
) -> Result<(), String> {
    let end = u64::from(start) + u64::try_from(len).map_err(|_| "batch length overflow")?;
    for (index, name) in names.iter().enumerate() {
        variable(name)?;
        if names.iter().take(index).any(|prior| prior == name) {
            return Err("packed batch output names must differ".into());
        }
        let (_, var) = context
            .shell
            .env()
            .get(name)
            .ok_or("batch output not declared")?;
        check_attributes(index, var)?;
        if index < COUNTER {
            check_rows(var.value(), u64::from(start)..end)?;
        } else {
            check_counter(var.value(), start)?;
        }
    }
    Ok(())
}

fn publish<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    names: [&str; 6],
    rows: &[[u32; 5]],
    next: u32,
) -> Result<(), String> {
    let env = context.shell.env_mut();
    for &[id, left, right, depth, flags] in rows {
        let index = id.to_string();
        for (name, value) in names.iter().take(COUNTER).zip([
            "app".to_owned(),
            left.to_string(),
            right.to_string(),
            depth.to_string(),
            flags.to_string(),
        ]) {
            let (_, target) = env.get_mut(name).ok_or("batch output missing")?;
            target
                .assign_at_index(index.clone(), value, false)
                .map_err(|error| error.to_string())?;
        }
    }
    let counter = names.last().ok_or("batch counter missing")?;
    store_outputs(context, &[(*counter, next)]).map_err(|error| error.to_string())
}

pub(super) fn run<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    words: &[String],
) -> Result<(), String> {
    let [
        kind,
        left,
        right,
        depth,
        flags,
        counter_name,
        tag,
        start,
        raw,
    ] = words
    else {
        return Err("invalid packed application batch arguments".into());
    };
    let start = number(start)?;
    let names = [
        kind.as_str(),
        left.as_str(),
        right.as_str(),
        depth.as_str(),
        flags.as_str(),
        counter_name.as_str(),
    ];
    let rows = parse_batch(raw, start)?;
    validate_targets(context, names, start, rows.len())?;
    let next = start
        .checked_add(u32::try_from(rows.len()).map_err(|_| "batch length overflow")?)
        .ok_or("batch ID overflow")?;
    let rows = append(
        opened(context.state_mut::<Terms>())?,
        number(tag)?,
        start,
        &rows,
    )?;
    publish(context, names, &rows, next)
}

#[cfg(test)]
mod tests;
