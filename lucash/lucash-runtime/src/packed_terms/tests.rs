use super::{PackedTerms, Shape, TermKey};

fn variable(index: u32) -> TermKey {
    TermKey {
        tag: 0,
        fields: [index, 0, 0],
        shape: Shape::Variable,
    }
}

fn compound(first: u32, second: u32, binders: u8) -> TermKey {
    TermKey {
        tag: 3,
        fields: [first, second, 0],
        shape: Shape::Composite { edges: 3, binders },
    }
}

#[test]
fn lifts_under_binder_and_charges_memo_hits() {
    let mut arena = PackedTerms::new(30).unwrap();
    let free = arena.append(variable(1), 0).unwrap();
    let bound = arena.append(variable(0), 0).unwrap();
    let compound_id = arena.append(compound(free, bound, 2), 0).unwrap();
    let mut fuel = 100;
    let shifted = arena.lift(compound_id, [0, 2], &mut fuel).unwrap();
    let row = arena.row(shifted).unwrap();
    let [left, right, _] = row.key.fields;
    assert_eq!(arena.row(left).unwrap().key, variable(3));
    assert_eq!(right, bound);
    assert_eq!(fuel, 97);
    assert_eq!(arena.lift(compound_id, [0, 2], &mut fuel), Ok(shifted));
    assert_eq!(fuel, 96);
}

#[test]
fn substitution_protects_binder_and_cannot_shift_through_bad_row() {
    let mut arena = PackedTerms::new(40).unwrap();
    let variable_id = arena.append(variable(1), 0).unwrap();
    let replacement = arena.append(variable(2), 0).unwrap();
    let body = arena
        .append(compound(variable_id, variable_id, 2), 0)
        .unwrap();
    let mut fuel = 100;
    let substituted = arena.substitute(body, replacement, &mut fuel).unwrap();
    let [left, right, _] = arena.row(substituted).unwrap().key.fields;
    assert_eq!(arena.row(left).unwrap().key, variable(0));
    assert_eq!(arena.row(right).unwrap().key, variable(3));
    assert!(arena.substitute(body, 99, &mut fuel).is_err());
}

#[test]
fn rejects_invalid_schema_and_bounded_fuel() {
    let mut arena = PackedTerms::new(3).unwrap();
    assert!(arena.append(compound(0, 0, 0), 0).is_err());
    assert!(arena.append(compound(0, 0, 8), 0).is_err());
    let id = arena.append(variable(0), 0).unwrap();
    let mut fuel = 0;
    assert!(arena.lift(id, [0, 1], &mut fuel).is_err());
    assert_eq!(arena.len(), 1);
}

#[test]
fn exact_cache_eviction_admits_new_nodes_and_keeps_old_ids() {
    let mut arena = PackedTerms::new(70_000).unwrap();
    for index in 0..65_536 {
        arena.intern(variable(index)).unwrap();
    }
    let next = arena.intern(variable(65_536)).unwrap();
    assert_eq!(arena.generated.len(), 1);
    assert_eq!(arena.intern(variable(65_536)), Ok(next));
    assert_eq!(arena.row(1).unwrap().key, variable(1));
    assert_eq!(arena.len(), 65_537);
}

#[test]
fn external_generated_keys_and_epochs_stay_synchronized() {
    use super::CacheAdmission;
    let mut arena = PackedTerms::new(10).unwrap();
    assert_eq!(
        arena.generated_row(variable(0), 0, CacheAdmission::Cache),
        Ok(0)
    );
    assert!(
        arena
            .generated_row(variable(0), 0, CacheAdmission::Cache)
            .is_err()
    );
    assert_eq!(arena.len(), 1);
    let opaque = TermKey {
        tag: 2,
        fields: [20, 0, 0],
        shape: Shape::Opaque,
    };
    assert_eq!(arena.generated_row(opaque, 1, CacheAdmission::Cache), Ok(1));
    assert_eq!(arena.counts(), (2, 0, 0, 0));
}

#[test]
fn external_rewrites_share_bounded_epoch_with_native_entries() {
    use super::ExternalKey;
    let mut arena = PackedTerms::new(30).unwrap();
    let free = arena.append(variable(0), 0).unwrap();
    let replacement = arena.append(variable(2), 0).unwrap();
    let body = arena.append(compound(free, free, 0), 0).unwrap();
    let mut fuel = 100;
    let lifted = arena.lift(body, [0, 1], &mut fuel).unwrap();
    arena.substitute(body, replacement, &mut fuel).unwrap();
    assert_eq!(arena.rewrites.len(), 2);
    let nodes = arena.generated_count();
    refresh_at_combined_threshold(&mut arena, nodes);
    let before = fuel;
    assert_eq!(arena.lift(body, [0, 1], &mut fuel), Ok(lifted));
    assert_eq!(before - fuel, 3);
    assert_eq!(arena.rewrites.len(), 1);
    arena.external_rewrite(ExternalKey::New);
    assert_eq!(arena.counts(), (nodes, 2, 0, 1));
}

fn refresh_at_combined_threshold(arena: &mut PackedTerms, nodes: usize) {
    use super::{ExternalKey, REWRITE_CACHE};
    let half = REWRITE_CACHE / 2;
    for _ in 0..half - 3 {
        arena.external_rewrite(ExternalKey::New);
    }
    arena.external_rewrite(ExternalKey::Existing);
    assert_eq!(arena.counts(), (nodes, half - 1, 0, 0));
    arena.refresh();
    assert_eq!(arena.counts(), (nodes, half - 1, 0, 0));
    arena.external_rewrite(ExternalKey::New);
    assert_eq!(arena.counts(), (nodes, half, 0, 0));
    arena.refresh();
    assert_eq!(arena.counts(), (nodes, 0, 0, 1));
    assert!(arena.rewrites.is_empty());
}

#[test]
fn cached_rewrites_never_bypass_a_tighter_recursion_limit() {
    let mut arena = PackedTerms::new(100).unwrap();
    let free = arena.append(variable(3), 0).unwrap();
    let child = arena.append(compound(free, free, 0), 0).unwrap();
    let parent = arena.append(compound(child, child, 0), 0).unwrap();
    let mut fuel = 200;
    let shifted = arena.lift_bounded(parent, [0, 1, 3], &mut fuel).unwrap();
    assert_eq!(
        arena.lift_bounded(parent, [0, 1, 3], &mut fuel),
        Ok(shifted)
    );
    assert!(arena.lift_bounded(parent, [0, 1, 2], &mut fuel).is_err());
    let replacement = arena.append(variable(0), 0).unwrap();
    let substituted = arena
        .substitute_bounded(parent, [replacement, 3], &mut fuel)
        .unwrap();
    assert_eq!(
        arena.substitute_bounded(parent, [replacement, 3], &mut fuel),
        Ok(substituted)
    );
    assert!(
        arena
            .substitute_bounded(parent, [replacement, 2], &mut fuel)
            .is_err()
    );
}

#[test]
fn saturated_external_cache_does_not_register_a_phantom_key() {
    use super::ExternalKey;
    let mut arena = PackedTerms::new(10).unwrap();
    for _ in 0..32_768 {
        arena.external_rewrite(ExternalKey::New);
    }
    arena.external_rewrite(ExternalKey::Existing);
    assert_eq!(arena.counts(), (0, 0, 0, 1));
    arena.external_rewrite(ExternalKey::New);
    assert_eq!(arena.counts(), (0, 1, 0, 1));
}

#[test]
fn nested_substitution_accounts_for_replacement_lift_depth() {
    let mut arena = PackedTerms::new(100).unwrap();
    let bound = arena.append(variable(1), 0).unwrap();
    let free = arena.append(variable(3), 0).unwrap();
    let replacement = arena.append(compound(free, free, 0), 0).unwrap();
    let parent = arena.append(compound(bound, bound, 2), 0).unwrap();
    let mut fuel = 200;
    let result = arena
        .substitute_bounded(parent, [replacement, 4], &mut fuel)
        .unwrap();
    assert_eq!(
        arena.substitute_bounded(parent, [replacement, 4], &mut fuel),
        Ok(result)
    );
    assert!(
        arena
            .substitute_bounded(parent, [replacement, 3], &mut fuel)
            .is_err()
    );
}

#[test]
fn warmed_dag_never_weakens_depth_limits() {
    for depth in 1..=12 {
        let mut arena = PackedTerms::new(1000).unwrap();
        let mut id = arena.append(variable(20), 0).unwrap();
        for _ in 1..depth {
            id = arena.append(compound(id, id, 2), 0).unwrap();
        }
        let mut fuel = 100_000;
        let shifted = arena.lift_bounded(id, [0, 1, depth], &mut fuel).unwrap();
        for limit in 0..depth {
            assert!(arena.lift_bounded(id, [0, 1, limit], &mut fuel).is_err());
        }
        assert_eq!(
            arena.lift_bounded(id, [0, 1, depth], &mut fuel),
            Ok(shifted)
        );
    }
}
