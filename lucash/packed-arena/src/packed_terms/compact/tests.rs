use super::*;
fn test_row(i: u32) -> Row {
    match i % 5 {
        0 => [255, i, u32::MAX, 0, 127, 65_535, u32::MAX],
        1 => [256, i, 0, 0, 3, 0, 1],
        2 => [1, 2, 3, 4, 5, 6, 7],
        3 => [3, 0, 0, 0, 1, 65_536, 1],
        _ => [7, i, 0, 0, 1, 0, 0],
    }
}

#[test]
fn complete_generic_rows_and_segment_boundary_round_trip() {
    let mut rows = CompactRows::new(CHUNK_ROWS + 5).unwrap();
    for i in 0..u32::try_from(CHUNK_ROWS + 5).unwrap() {
        assert_eq!(rows.append(test_row(i)).unwrap(), i);
    }
    for i in 0..u32::try_from(CHUNK_ROWS + 5).unwrap() {
        assert_eq!(rows.row(i).unwrap(), test_row(i));
    }
    let bytes = rows.row_capacity_bytes();
    assert!(rows.append([0; 7]).is_err());
    assert_eq!(rows.row_capacity_bytes(), bytes);
    assert!(rows.row(u32::try_from(CHUNK_ROWS + 5).unwrap()).is_err());
}

fn populate(arena: &mut crate::packed_terms::PackedTerms) -> (u32, u32) {
    use crate::packed_terms::{Shape, TermKey};
    let variable = arena
        .append(
            TermKey {
                tag: 0,
                fields: [0, 0, 0],
                shape: Shape::Variable,
            },
            0,
        )
        .unwrap();
    let opaque = arena
        .append(
            TermKey {
                tag: u32::MAX,
                fields: [999, 888, 777],
                shape: Shape::Opaque,
            },
            u32::MAX,
        )
        .unwrap();
    let call = arena
        .append(
            TermKey {
                tag: 5,
                fields: [variable, opaque, 0],
                shape: Shape::Composite {
                    edges: 3,
                    binders: 0,
                },
            },
            0,
        )
        .unwrap();
    (call, opaque)
}

#[test]
fn layout_preserves_typed_arena_metadata_and_rewrites() {
    use crate::packed_terms::PackedTerms;
    let mut fixed = PackedTerms::new(100).unwrap();
    let mut compact = PackedTerms::new_compact(100).unwrap();
    for arena in [&mut fixed, &mut compact] {
        let (call, opaque) = populate(arena);
        let mut remaining = 100;
        let lifted = arena
            .lift_bounded(call, [0, 2, 100], &mut remaining)
            .unwrap();
        assert_eq!(arena.row(lifted).unwrap().free_depth, 3);
        assert!(remaining < 100);
        arena
            .substitute_bounded(call, [opaque, 100], &mut remaining)
            .unwrap();
    }
    assert_eq!(fixed.len(), compact.len());
    for i in 0..u32::try_from(fixed.len()).unwrap() {
        assert_eq!(fixed.row(i).unwrap(), compact.row(i).unwrap());
    }
    assert_eq!(fixed.counts(), compact.counts());
}

#[test]
fn compact_memory_cap_rejects_growth_without_adding_rows() {
    let mut rows = CompactRows::new(2).unwrap();
    let original = test_row(0);
    rows.append(original).unwrap();
    // Simulate accounting at the ceiling without allocating the full storage cap.
    rows.bytes = MAX_BYTES;
    assert_eq!(
        rows.append([256, 0, 0, 0, 1, 0, 0]).unwrap_err(),
        "compact memory limit exceeded"
    );
    assert_eq!(rows.len(), 1);
    assert_eq!(rows.row(0).unwrap(), original);
    assert_eq!(rows.row_capacity_bytes(), MAX_BYTES);
}
