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
    let mut arena = PackedTerms::new(2000).unwrap();
    let (root, _) = populate(&mut arena, 513);
    assert!(
        arena
            .lift_deep_bounded(root, [0, 1, 999], &mut 10000)
            .is_err()
    );
}
