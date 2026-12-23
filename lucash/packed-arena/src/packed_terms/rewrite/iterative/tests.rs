use super::*;
fn populate(arena: &mut PackedTerms, depth: u32) -> (u32, u32) {
    let leaf = arena
        .append(
            TermKey {
                tag: 1,
                fields: [0, 0, 0],
                shape: Shape::Variable,
            },
            0,
        )
        .unwrap();
    let mut root = leaf;
    for _ in 1..depth {
        root = arena
            .append(
                TermKey {
                    tag: 2,
                    fields: [root, leaf, 0],
                    shape: Shape::Composite {
                        edges: 3,
                        binders: 0,
                    },
                },
                0,
            )
            .unwrap();
    }
    (root, leaf)
}
#[test]
fn shallow_exact_rows_fuel_cache_and_ids() {
    for depth in 1..=24 {
        let mut reference = PackedTerms::new(1000).unwrap();
        let mut iterative = PackedTerms::new(1000).unwrap();
        let (root, leaf) = populate(&mut reference, depth);
        assert_eq!((root, leaf), populate(&mut iterative, depth));
        let mut old = 10000;
        let mut new = old;
        assert_eq!(
            reference.lift_bounded(root, [0, 2, depth], &mut old),
            iterative.lift_deep_bounded(root, [0, 2, depth], &mut new)
        );
        assert_eq!(old, new);
        assert_eq!(
            reference.substitute_bounded(root, [leaf, depth], &mut old),
            iterative.substitute_deep_bounded(root, [leaf, depth], &mut new)
        );
        assert_eq!(old, new);
        assert_same_rows(&reference, &iterative);
    }
}
fn assert_same_rows(reference: &PackedTerms, iterative: &PackedTerms) {
    assert_eq!(reference.counts(), iterative.counts());
    assert_eq!(reference.len(), iterative.len());
    for id in 0..u32::try_from(reference.len()).unwrap() {
        assert_eq!(reference.row(id).unwrap(), iterative.row(id).unwrap());
    }
}

#[test]
fn deep_work_has_explicit_limits_even_when_cached() {
    let mut arena = PackedTerms::new(1000).unwrap();
    let (root, _) = populate(&mut arena, 150);
    let mut fuel = 10000;
    assert!(arena.lift_bounded(root, [0, 1, 150], &mut fuel).is_err());
    let shifted = arena
        .lift_deep_bounded(root, [0, 1, 150], &mut fuel)
        .unwrap();
    assert_eq!(
        arena.lift_deep_bounded(root, [0, 1, 150], &mut fuel),
        Ok(shifted)
    );
    assert!(
        arena
            .lift_deep_bounded(root, [0, 1, 149], &mut fuel)
            .is_err()
    );
    assert!(arena.lift_deep_bounded(root, [0, 1, 150], &mut 0).is_err());
}

fn test_variable(arena: &mut PackedTerms, index: u32) -> u32 {
    arena
        .append(
            TermKey {
                tag: 1,
                fields: [index, 0, 0],
                shape: Shape::Variable,
            },
            0,
        )
        .unwrap()
}
fn test_pair(arena: &mut PackedTerms, child: u32, binders: u8) -> u32 {
    arena
        .append(
            TermKey {
                tag: 2,
                fields: [child, child, 0],
                shape: Shape::Composite { edges: 3, binders },
            },
            0,
        )
        .unwrap()
}
fn populate_binder(arena: &mut PackedTerms) -> (u32, u32) {
    let bound = test_variable(arena, 1);
    let free = test_variable(arena, 3);
    let replacement = test_pair(arena, free, 0);
    let parent = test_pair(arena, bound, 2);
    (parent, replacement)
}
#[test]
fn replacement_lift_mixed_binder_matches_reference() {
    let mut reference = PackedTerms::new_compact(100).unwrap();
    let mut iterative = PackedTerms::new_compact(100).unwrap();
    let (parent, replacement) = populate_binder(&mut reference);
    assert_eq!((parent, replacement), populate_binder(&mut iterative));
    let mut old = 200;
    let mut new = old;
    assert_eq!(
        reference.substitute_bounded(parent, [replacement, 4], &mut old),
        iterative.substitute_deep_bounded(parent, [replacement, 4], &mut new)
    );
    assert_eq!(old, new);
    assert_same_rows(&reference, &iterative);
    assert!(
        iterative
            .substitute_deep_bounded(parent, [replacement, 3], &mut new)
            .is_err()
    );
}
#[test]
fn absolute_cap_survives_larger_requested_limit() {
    for limit in [MAX_DEEP_DEPTH, 999, u32::MAX] {
        let mut arena = PackedTerms::new(2000).unwrap();
        let (root, _) = populate(&mut arena, MAX_DEEP_DEPTH);
        assert!(
            arena
                .lift_deep_bounded(root, [0, 1, limit], &mut 10_000)
                .is_ok()
        );
        let mut deeper = PackedTerms::new(2000).unwrap();
        let (excess, leaf) = populate(&mut deeper, MAX_DEEP_DEPTH + 1);
        let expected = Err(String::from("structural recursion limit exceeded"));
        assert_eq!(
            deeper.lift_deep_bounded(excess, [0, 1, limit], &mut 10_000),
            expected
        );
        assert_eq!(
            deeper.substitute_deep_bounded(excess, [leaf, limit], &mut 10_000),
            expected
        );
    }
}

#[test]
fn widest_rows_reach_the_ceiling_in_each_child_position() {
    let layouts: [fn(u32, u32) -> [u32; 3]; 3] = [
        |deep, leaf| [deep, leaf, leaf],
        |deep, leaf| [leaf, deep, leaf],
        |deep, leaf| [leaf, leaf, deep],
    ];
    for fields in layouts {
        let mut arena = PackedTerms::new(2000).unwrap();
        let leaf = test_variable(&mut arena, 0);
        let mut root = leaf;
        for _ in 1..MAX_DEEP_DEPTH {
            root = test_composite(&mut arena, fields(root, leaf), [7, 0]);
        }
        assert!(
            arena
                .lift_deep_bounded(root, [0, 1, MAX_DEEP_DEPTH], &mut 10_000)
                .is_ok()
        );
    }
}

fn test_composite(arena: &mut PackedTerms, fields: [u32; 3], masks: [u8; 2]) -> u32 {
    let [edges, binders] = masks;
    let shape = Shape::Composite { edges, binders };
    let key = TermKey {
        tag: 3,
        fields,
        shape,
    };
    arena.append(key, 0).unwrap()
}

/// Rows that `populate_masked` appends before any rewrite.
const SOURCE_ROWS: usize = 6;

/// A root whose fields are a variable, a pair under a binder, and a pair that
/// needs a lifted replacement when its own field crosses a binder.
fn populate_masked(arena: &mut PackedTerms, masks: [u8; 2]) -> (u32, u32) {
    let near = test_variable(arena, 1);
    let far = test_variable(arena, 3);
    let replacement = test_pair(arena, far, 0);
    let nested = test_pair(arena, far, 2);
    let open = test_pair(arena, near, 0);
    let root = test_composite(arena, [near, nested, open], masks);
    (root, replacement)
}

fn valid_masks() -> Vec<[u8; 2]> {
    let masks: Vec<_> = (1..=7_u8)
        .flat_map(|edges| (0..=7_u8).map(move |binders| [edges, binders]))
        .filter(|&[edges, binders]| binders & !edges == 0)
        .collect();
    assert_eq!(masks.len(), 26);
    masks
}

#[derive(Clone, Copy)]
struct Budget {
    rows: usize,
    limit: u32,
    fuel: u64,
}

const AMPLE: Budget = Budget {
    rows: 100,
    limit: 8,
    fuel: 1000,
};

/// Requires the same results, errors, fuel, rows and cache counts from both
/// traversals. Returns whether the lift and the substitution succeeded.
fn assert_parity(masks: [u8; 2], budget: Budget) -> [bool; 2] {
    let Budget { rows, limit, fuel } = budget;
    let mut reference = PackedTerms::new(rows).unwrap();
    let mut iterative = PackedTerms::new(rows).unwrap();
    let (root, replacement) = populate_masked(&mut reference, masks);
    assert_eq!((root, replacement), populate_masked(&mut iterative, masks));
    let mut old = fuel;
    let mut new = fuel;
    let lifted = reference.lift_bounded(root, [0, 2, limit], &mut old);
    assert_eq!(
        lifted,
        iterative.lift_deep_bounded(root, [0, 2, limit], &mut new)
    );
    assert_eq!(old, new);
    let replaced = reference.substitute_bounded(root, [replacement, limit], &mut old);
    assert_eq!(
        replaced,
        iterative.substitute_deep_bounded(root, [replacement, limit], &mut new)
    );
    assert_eq!(old, new);
    assert_same_rows(&reference, &iterative);
    [lifted.is_ok(), replaced.is_ok()]
}

#[test]
fn every_edge_and_binder_mask_matches_reference() {
    for masks in valid_masks() {
        assert_eq!(assert_parity(masks, AMPLE), [true, true]);
    }
}

#[test]
fn every_exhausted_budget_matches_reference() {
    for masks in valid_masks() {
        for limit in 0..AMPLE.limit {
            let done = assert_parity(masks, Budget { limit, ..AMPLE });
            assert!(limit > 1 || done == [false, false]);
        }
        for fuel in 0..48 {
            let done = assert_parity(masks, Budget { fuel, ..AMPLE });
            assert!(fuel > 1 || done == [false, false]);
        }
        for rows in SOURCE_ROWS..SOURCE_ROWS + 20 {
            let done = assert_parity(masks, Budget { rows, ..AMPLE });
            assert!(rows > SOURCE_ROWS || done == [false, false]);
        }
    }
}
