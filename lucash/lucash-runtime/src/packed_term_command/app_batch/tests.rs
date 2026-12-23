use super::*;
use brush_core::variables::ShellValueUnsetType;

#[test]
fn rejects_noncanonical_wrong_id_and_forward_child() {
    let valid = "{\"app\":{\"arg\":0,\"fn\":1},\"ie\":2}";
    assert_eq!(parse_line(valid, 2).unwrap(), [2, 1, 0]);
    assert!(parse_line(valid, 3).is_err());
    for invalid in [
        "{\"app\":{\"arg\":2,\"fn\":1},\"ie\":2}",
        "{\"app\":{\"arg\":00,\"fn\":1},\"ie\":2}",
        "{\"app\":{\"arg\":-1,\"fn\":1},\"ie\":2}",
        "{\"ie\":2,\"app\":{\"arg\":0,\"fn\":1}}",
        "{\"app\":{\"arg\":0,\"fn\":1,\"other\":4},\"ie\":2}",
    ] {
        assert!(parse_line(invalid, 2).is_err());
    }
}

#[test]
fn batch_rows_are_sequential_and_bounded() {
    let first = "{\"app\":{\"arg\":0,\"fn\":1},\"ie\":2}\n";
    let second = "{\"app\":{\"arg\":2,\"fn\":1},\"ie\":3}\n";
    assert_eq!(
        parse_batch(&format!("{first}{second}"), 2).unwrap(),
        vec![[2, 1, 0], [3, 1, 2]]
    );
    assert!(parse_batch(&format!("{first}{first}"), 2).is_err());
    assert!(parse_batch(first.trim_end(), 2).is_err());
}

fn record(id: u32) -> String {
    format!("{{\"app\":{{\"arg\":0,\"fn\":1}},\"ie\":{id}}}\n")
}

fn error(raw: &str, start: u32) -> String {
    parse_batch(raw, start).unwrap_err()
}

#[test]
fn row_count_stops_at_exactly_256() {
    let full: String = (2..258).map(record).collect();
    assert_eq!(parse_batch(&full, 2).unwrap().len(), MAX_BATCH);
    let excess: String = (2..259).map(record).collect();
    assert_eq!(error(&excess, 2), "packed application batch row limit");
}

#[test]
fn byte_count_stops_at_exactly_32768() {
    let full = format!("{}\n", "0".repeat(MAX_BYTES - 1));
    assert_eq!(full.len(), MAX_BYTES);
    assert_eq!(error(&full, 2), "noncanonical application record");
    let excess = format!("0{full}");
    assert_eq!(error(&excess, 2), "invalid packed application batch size");
    assert_eq!(error("", 2), "invalid packed application batch size");
    assert_eq!(error("\n", 2), "noncanonical application record");
}

#[test]
fn expression_ids_stop_at_eight_digits() {
    let last = 99_999_999;
    assert_eq!(parse_batch(&record(last), last).unwrap(), [[last, 1, 0]]);
    let excess = last + 1;
    assert_eq!(
        error(&record(excess), excess),
        "expected a bounded natural number"
    );
}

fn unassigned() -> ShellVariable {
    ShellVariable::new(ShellValue::Unset(ShellValueUnsetType::IndexedArray))
}

#[test]
fn only_the_kind_column_rejects_value_changing_attributes() {
    for (transform, compatible) in [
        (ShellVariableUpdateTransform::None, true),
        (ShellVariableUpdateTransform::Lowercase, true),
        (ShellVariableUpdateTransform::Uppercase, false),
        (ShellVariableUpdateTransform::Capitalize, false),
    ] {
        let mut var = unassigned();
        var.set_update_transform(transform);
        assert_eq!(check_attributes(KIND, &var).is_ok(), compatible);
        for column in KIND + 1..=COUNTER {
            assert!(check_attributes(column, &var).is_ok());
        }
    }
    let mut integer = unassigned();
    integer.treat_as_integer();
    assert!(check_attributes(KIND, &integer).is_err());
    for column in KIND + 1..=COUNTER {
        assert!(check_attributes(column, &integer).is_ok());
    }
}

/// Compares what a shell assignment stores with what validation promises.
#[test]
fn accepted_attributes_store_the_exact_kind() {
    for transform in [
        ShellVariableUpdateTransform::None,
        ShellVariableUpdateTransform::Lowercase,
        ShellVariableUpdateTransform::Uppercase,
        ShellVariableUpdateTransform::Capitalize,
    ] {
        let mut var = unassigned();
        var.set_update_transform(transform);
        let accepted = check_attributes(KIND, &var).is_ok();
        var.assign_at_index("7".into(), "app".into(), false)
            .unwrap();
        let ShellValue::IndexedArray(values) = var.value() else {
            unreachable!("an unassigned indexed array becomes an indexed array");
        };
        assert_eq!(values.get(&7).map(String::as_str) == Some("app"), accepted);
    }
}

#[test]
fn every_column_rejects_readonly_typed_and_reference_targets() {
    let mut readonly = unassigned();
    readonly.set_readonly();
    let mut typed = unassigned();
    typed.set_lucash_type(Some("kind=string[]".into()));
    let mut reference = unassigned();
    reference.treat_as_nameref();
    for column in KIND..=COUNTER {
        for var in [&readonly, &typed, &reference] {
            assert!(check_attributes(column, var).is_err());
        }
    }
}

#[test]
fn unassigned_arrays_are_empty_and_batch_rows_must_be_free() {
    assert!(check_rows(unassigned().value(), 0..4).is_ok());
    for unset in [
        ShellValueUnsetType::Untyped,
        ShellValueUnsetType::AssociativeArray,
    ] {
        assert!(check_rows(&ShellValue::Unset(unset), 0..4).is_err());
    }
    assert!(check_rows(&ShellValue::from("text"), 0..4).is_err());
    let occupied = ShellValue::indexed_array_from_strs(&["zero", "one"]);
    assert!(check_rows(&occupied, 2..4).is_ok());
    assert!(check_rows(&occupied, 1..4).is_err());
}

#[test]
fn counter_must_be_an_assigned_scalar_with_the_start_id() {
    assert!(check_counter(&ShellValue::from("3"), 3).is_ok());
    assert!(check_counter(&ShellValue::from("4"), 3).is_err());
    assert!(check_counter(&ShellValue::from(""), 3).is_err());
    let unset = ShellValue::Unset(ShellValueUnsetType::Untyped);
    assert!(check_counter(&unset, 3).is_err());
}
