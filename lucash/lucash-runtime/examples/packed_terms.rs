//! Local differential on a prepacked set of structural operations, not proof checking.
use lucash_runtime::packed_terms::{PackedTerms, Shape, TermKey};
use std::{fs, io::Write as _, path::Path, time::Instant};

fn words(hex: &str) -> Result<Vec<u32>, String> {
    if !hex.len().is_multiple_of(8) || hex.len() > 524_288 {
        return Err(String::from("invalid bounded packed data"));
    }
    hex.as_bytes()
        .as_chunks::<8>()
        .0
        .iter()
        .map(|chunk| {
            let text = std::str::from_utf8(chunk).map_err(|error| error.to_string())?;
            u32::from_str_radix(text, 16).map_err(|error| error.to_string())
        })
        .collect()
}

fn shape(tag: u32) -> Result<Shape, String> {
    let shape = match tag {
        0 => Shape::Variable,
        1..=4 => Shape::Opaque,
        5 => Shape::Composite {
            edges: 3,
            binders: 0,
        },
        6 | 7 => Shape::Composite {
            edges: 3,
            binders: 2,
        },
        8 => Shape::Composite {
            edges: 7,
            binders: 2,
        },
        9 => Shape::Composite {
            edges: 1,
            binders: 0,
        },
        _ => return Err(String::from("unknown benchmark schema tag")),
    };
    Ok(shape)
}

fn append(arena: &mut PackedTerms, data: &[u32]) -> Result<Vec<u32>, String> {
    let mut output = vec![];
    if !data.len().is_multiple_of(5) {
        return Err(String::from("invalid input row size"));
    }
    for &[tag, first, second, third, flags] in data.as_chunks::<5>().0 {
        let id = arena.append(
            TermKey {
                tag,
                fields: [first, second, third],
                shape: shape(tag)?,
            },
            flags,
        )?;
        let term = arena.row(id)?;
        output.extend([term.free_depth, term.flags]);
    }
    Ok(output)
}

fn rewrite(arena: &mut PackedTerms, data: &[u32], fuel: &mut u64) -> Result<Vec<u32>, String> {
    if !data.len().is_multiple_of(4) {
        return Err(String::from("invalid query row size"));
    }
    data.as_chunks::<4>()
        .0
        .iter()
        .map(|&[mode, index, cutoff, amount]| match mode {
            1 => arena.lift(index, [cutoff, amount], fuel),
            2 if cutoff == 0 => arena.substitute(index, amount, fuel),
            _ => Err(String::from("invalid query mode")),
        })
        .collect()
}

fn dump(arena: &PackedTerms, data: &[u32]) -> Result<Vec<u32>, String> {
    let [start, count] = data else {
        return Err(String::from("invalid dump request"));
    };
    let end = start.checked_add(*count).ok_or("dump range overflow")?;
    let mut output = vec![];
    for id in *start..end {
        let row = arena.row(id)?;
        output.push(row.key.tag);
        output.extend(row.key.fields);
        output.extend([row.free_depth, row.flags]);
    }
    Ok(output)
}

fn bounded_text(path: &Path) -> Result<String, String> {
    if fs::metadata(path).map_err(|error| error.to_string())?.len() > 8 * 1024 * 1024 {
        return Err(String::from("differential input exceeds size limit"));
    }
    fs::read_to_string(path).map_err(|error| error.to_string())
}

fn compare_batch(
    arena: &mut PackedTerms,
    fuel: &mut u64,
    line: &str,
    want: &str,
) -> Result<(), String> {
    let mut fields = line.split_whitespace();
    let (Some(op), Some(capacity), Some(hex), None) =
        (fields.next(), fields.next(), fields.next(), fields.next())
    else {
        return Err(String::from("invalid batch line"));
    };
    let data = words(hex)?;
    let result = match op {
        "1" => append(arena, &data)?,
        "2" => rewrite(arena, &data, fuel)?,
        "3" => dump(arena, &data)?,
        _ => return Err(String::from("invalid batch operation")),
    };
    if result != words(want)?
        || result.len() * 4
            != capacity
                .parse::<usize>()
                .map_err(|error| error.to_string())?
    {
        return Err(String::from(
            "native output differs from independent reference",
        ));
    }
    Ok(())
}

fn run(folder: &Path) -> Result<(), String> {
    let input = bounded_text(&folder.join("batches.txt"))?;
    let expected = bounded_text(&folder.join("expected.txt"))?;
    if input.lines().count() != expected.lines().count() {
        return Err(String::from("invalid bounded differential workload"));
    }
    let mut arena = PackedTerms::new(131_072)?;
    let mut fuel = 10_000_000;
    let started = Instant::now();
    for (line, want) in input.lines().zip(expected.lines()) {
        compare_batch(&mut arena, &mut fuel, line, want)?;
    }
    writeln!(
        std::io::stdout().lock(),
        "nodes={} fuel-used={} elapsed={:.6}s",
        arena.len(),
        10_000_000 - fuel,
        started.elapsed().as_secs_f64()
    )
    .map_err(|error| error.to_string())?;
    Ok(())
}

fn main() -> Result<(), String> {
    let argument = std::env::args_os()
        .nth(1)
        .ok_or("expected differential workload folder")?;
    run(Path::new(&argument))
}

#[cfg(test)]
mod tests {
    use super::run;
    use std::path::Path;

    #[test]
    fn checked_in_reference_workload_matches() {
        let folder = Path::new(env!("CARGO_MANIFEST_DIR")).join("benchmarks/packed-host/sample");
        run(&folder).unwrap();
    }
}
