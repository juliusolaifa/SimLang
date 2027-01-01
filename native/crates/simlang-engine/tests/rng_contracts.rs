use simlang_engine::rng::{self, Address, Config, Registry, Request, State};

fn address(replicate: u32) -> Address {
    Address::new("demo", "scenario", replicate, "data", "X", vec![]).unwrap()
}

fn request(replicate: u32, budget: u32) -> Request {
    Request::new(address(replicate), "normal-cosine-r1", budget).unwrap()
}

fn registry(capacity: u32) -> Registry {
    Registry::new(Config::new("demo", 2026, capacity).unwrap()).unwrap()
}

#[test]
fn repeated_requests_are_idempotent_in_first_occurrence_order() {
    let empty = registry(4);
    let first = empty
        .register(&[request(3, 8), request(1, 8), request(3, 8)])
        .unwrap();
    assert_eq!(first.slots, [0, 1, 0]);
    assert_eq!(first.added, 2);
    assert_eq!(empty.records.len(), 0);
    let again = first
        .registry
        .register(&[request(1, 8), request(3, 8)])
        .unwrap();
    assert_eq!(again.slots, [1, 0]);
    assert_eq!(again.added, 0);
    assert_eq!(again.registry, first.registry);
}

#[test]
fn appended_registration_preserves_existing_assignment_and_cursor() {
    let first = registry(3).register(&[request(1, 8)]).unwrap().registry;
    let cursor = rng::open(&first, &address(1), "normal-cosine-r1").unwrap();
    let next = first.register(&[request(2, 8), request(1, 8)]).unwrap();
    assert_eq!(next.slots, [1, 0]);
    assert!(first.preserves_prefix_of(&next.registry).unwrap());
    assert_eq!(
        rng::open(&next.registry, &address(1), "normal-cosine-r1").unwrap(),
        cursor
    );
    assert!(!next.registry.preserves_prefix_of(&first).unwrap());
}

#[test]
fn conflicting_batch_does_not_publish_earlier_new_requests() {
    let original = registry(4).register(&[request(1, 8)]).unwrap().registry;
    let snapshot = original.clone();
    let failed = original
        .register(&[request(2, 8), request(1, 9)])
        .unwrap_err();
    assert_eq!(failed.code, "ADDRESS_CONFLICT");
    assert_eq!(original, snapshot);
    assert_eq!(
        original.lookup(&address(2)).unwrap_err().code,
        "UNREGISTERED"
    );
    let mut changed_contract = request(1, 8);
    changed_contract.contract = "changed-r2".into();
    assert_eq!(
        original.register(&[changed_contract]).unwrap_err().code,
        "ADDRESS_CONFLICT"
    );
}

#[test]
fn conflicting_duplicate_in_new_batch_is_atomic() {
    let original = registry(4);
    let error = original
        .register(&[request(1, 8), request(1, 9)])
        .unwrap_err();
    assert_eq!(error.code, "ADDRESS_CONFLICT");
    assert!(original.records.is_empty());
}

#[test]
fn reference_capacity_and_validation_precedence_is_preserved() {
    let original = registry(1).register(&[request(1, 8)]).unwrap().registry;
    // The reference preflights the whole new capacity before conflict checks.
    let failed = original
        .register(&[request(1, 9), request(2, 8)])
        .unwrap_err();
    assert_eq!(failed.code, "CAPACITY");
    let mut invalid = request(3, 8);
    invalid.budget = 0;
    let failed = original.register(&[request(2, 8), invalid]).unwrap_err();
    assert_eq!(failed.code, "INTEGER");
    assert_eq!(original.records.len(), 1);
}

#[test]
fn lookup_is_read_only_and_foreign_namespaces_refuse() {
    let original = registry(2).register(&[request(1, 8)]).unwrap().registry;
    let snapshot = original.clone();
    assert_eq!(
        original.lookup(&address(2)).unwrap_err().code,
        "UNREGISTERED"
    );
    let mut foreign = address(1);
    foreign.namespace = "different".into();
    assert_eq!(original.lookup(&foreign).unwrap_err().code, "NAMESPACE");
    assert_eq!(original, snapshot);
}

#[test]
fn byte_prefix_tokens_preserve_unicode_and_delimiter_boundaries() {
    let unicode =
        Address::new("demo", "µ", 1, "data", "X", vec!["α".into(), "beta".into()]).unwrap();
    assert_eq!(
        unicode.token().unwrap(),
        "24:SimLang-I5A-address-v0.14:demo2:µ1:14:data1:X1:22:α4:beta"
    );
    let one = Address::new("a:b", "c", 1, "data", "X", vec![]).unwrap();
    let two = Address::new("a", "b:c", 1, "data", "X", vec![]).unwrap();
    assert_ne!(one.token().unwrap(), two.token().unwrap());
    let composed = Address::new("é", "s", 1, "data", "X", vec![]).unwrap();
    let decomposed = Address::new("e\u{301}", "s", 1, "data", "X", vec![]).unwrap();
    assert_ne!(composed.token().unwrap(), decomposed.token().unwrap());
}

#[test]
fn address_domain_and_byte_resource_checks_are_explicit() {
    assert_eq!(
        Address::new("", "s", 1, "data", "X", vec![])
            .unwrap_err()
            .code,
        "IDENTITY"
    );
    assert_eq!(
        Address::new("d", "s", 0, "data", "X", vec![])
            .unwrap_err()
            .code,
        "INTEGER"
    );
    assert_eq!(
        Address::new("d", "s", 1, "worker", "X", vec![])
            .unwrap_err()
            .code,
        "ROLE"
    );
    assert_eq!(
        Address::new("d", "s", 1, "data", "X", vec!["p".into(); 33])
            .unwrap_err()
            .code,
        "PATH_BUDGET"
    );
    assert_eq!(
        Address::new("µ".repeat(2049), "s", 1, "data", "X", vec![])
            .unwrap_err()
            .code,
        "IDENTITY_BUDGET"
    );
    assert!(Address::new("µ".repeat(2048), "s", 1, "data", "X", vec![]).is_ok());
    assert_eq!(
        Address::new("nul\0value", "s", 1, "data", "X", vec![])
            .unwrap_err()
            .code,
        "TEXT"
    );
}

#[test]
fn mutated_registry_positions_bounds_and_duplicates_refuse() {
    let original = registry(3)
        .register(&[request(1, 8), request(2, 8)])
        .unwrap()
        .registry;
    let mut wrong_slot = original.clone();
    wrong_slot.records[1].slot = 0;
    assert_eq!(wrong_slot.validate().unwrap_err().code, "RECORD");
    let mut wrong_bound = original.clone();
    wrong_bound.records[0].primitive_step_bound = 9;
    assert_eq!(wrong_bound.validate().unwrap_err().code, "RECORD");
    let mut duplicate = original;
    duplicate.records[1].request.address = address(1);
    assert_eq!(duplicate.validate().unwrap_err().code, "DUPLICATE_ADDRESS");
}

#[test]
fn one_primitive_matches_integer_reference_arithmetic() {
    let state = State::new([1, 2, 3, 4, 5, 6]).unwrap();
    let primitive = rng::step(&state).unwrap();
    assert_eq!(
        primitive.state.words,
        [2, 3, 1_996_432, 5, 6, 4_292_627_759]
    );
    assert_eq!(primitive.numerator, 4_335_760);
    assert!(primitive.uniform > 0.0 && primitive.uniform < 1.0);
    assert_eq!(state.words, [1, 2, 3, 4, 5, 6]);
}

#[test]
fn zero_difference_uses_positive_modulus_numerator() {
    // x=y=0 with nonzero starting triples exercises the <=0 branch exactly.
    let state = State::new([0, 0, 1, 0, 1, 0]).unwrap();
    let primitive = rng::step(&state).unwrap();
    assert_eq!(primitive.numerator, 4_294_967_087);
    assert!(primitive.uniform < 1.0 && primitive.uniform > 0.0);
    assert_eq!(primitive.state.words, [0, 1, 0, 1, 0, 0]);
}

#[test]
fn seed_state_slot_and_offset_bounds_refuse() {
    assert_eq!(rng::master(rng::MAX_SEED + 1).unwrap_err().code, "INTEGER");
    assert_eq!(State::new([0, 0, 0, 1, 2, 3]).unwrap_err().code, "STATE");
    assert_eq!(State::new([1, 2, 3, 0, 0, 0]).unwrap_err().code, "STATE");
    assert_eq!(
        State::new([4_294_967_087, 2, 3, 4, 5, 6]).unwrap_err().code,
        "STATE"
    );
    assert_eq!(
        State::new([1, 2, 3, 4_294_944_443, 5, 6]).unwrap_err().code,
        "STATE"
    );
    let state = rng::master(2026).unwrap();
    assert_eq!(
        rng::jump(&state, rng::MAX_SLOT + 1, 0).unwrap_err().code,
        "INTEGER"
    );
    assert_eq!(
        rng::jump(&state, 0, rng::MAX_OFFSET + 1).unwrap_err().code,
        "INTEGER"
    );
}

#[test]
fn offset_jump_matches_ordinary_transitions_and_composes() {
    let start = rng::master(2026).unwrap();
    assert_eq!(rng::jump(&start, 0, 0).unwrap(), start);
    let mut by_steps = start.clone();
    for _ in 0..32 {
        by_steps = rng::step(&by_steps).unwrap().state;
    }
    assert_eq!(rng::jump(&start, 0, 32).unwrap(), by_steps);
    let direct = rng::jump(&start, 17, 11).unwrap();
    let composed = rng::jump(&rng::jump(&start, 16, 4).unwrap(), 1, 7).unwrap();
    assert_eq!(direct, composed);
}

#[test]
fn cursor_batches_preserve_adjacent_primitive_spans() {
    let registry = registry(1).register(&[request(1, 8)]).unwrap().registry;
    let start = rng::open(&registry, &address(1), "normal-cosine-r1").unwrap();
    let first = rng::draw(&registry, &start, 3).unwrap();
    let second = rng::draw(&registry, &first.cursor, 5).unwrap();
    let whole = rng::draw(&registry, &start, 8).unwrap();
    let adjacent: Vec<_> = first
        .numerators
        .iter()
        .chain(&second.numerators)
        .copied()
        .collect();
    assert_eq!(adjacent, whole.numerators);
    assert_eq!(second.cursor, whole.cursor);
    assert_eq!(second.cursor.used, 8);
    rng::check_cursor(&registry, &second.cursor).unwrap();
    assert_eq!(start.used, 0);
}

#[test]
fn exhausted_cursor_accepts_only_zero_length_draw() {
    let registry = registry(1).register(&[request(1, 1)]).unwrap().registry;
    let start = rng::open(&registry, &address(1), "normal-cosine-r1").unwrap();
    let terminal = rng::draw(&registry, &start, 1).unwrap().cursor;
    assert_eq!(
        rng::draw(&registry, &terminal, 1).unwrap_err().code,
        "BUDGET"
    );
    let empty = rng::draw(&registry, &terminal, 0).unwrap();
    assert_eq!(empty.cursor, terminal);
    assert!(empty.numerators.is_empty());
    assert_eq!(empty.primitive_steps, 0);
}

#[test]
fn maximum_legal_budget_endpoint_is_exact() {
    let registry = registry(1)
        .register(&[request(1, rng::MAX_OFFSET)])
        .unwrap()
        .registry;
    let near_end = rng::cursor_at(
        &registry,
        &address(1),
        "normal-cosine-r1",
        rng::MAX_OFFSET - 3,
    )
    .unwrap();
    let end = rng::draw(&registry, &near_end, 3).unwrap();
    assert_eq!(end.cursor.used, rng::MAX_OFFSET);
    rng::check_cursor(&registry, &end.cursor).unwrap();
    assert_eq!(
        rng::draw(&registry, &near_end, 4).unwrap_err().code,
        "BUDGET"
    );
    assert_eq!(
        rng::draw(&registry, &near_end, rng::MAX_DRAW_COUNT + 1)
            .unwrap_err()
            .code,
        "INTEGER"
    );
}

#[test]
fn forged_cursors_and_wrong_contracts_refuse() {
    let registry = registry(2)
        .register(&[request(1, 8), request(2, 8)])
        .unwrap()
        .registry;
    assert_eq!(
        rng::open(&registry, &address(1), "wrong").unwrap_err().code,
        "CONTRACT"
    );
    let start = rng::open(&registry, &address(1), "normal-cosine-r1").unwrap();
    let mut changed = start.clone();
    changed.used = 1;
    assert_eq!(
        rng::check_cursor(&registry, &changed).unwrap_err().code,
        "CURSOR"
    );
    changed = start.clone();
    changed.state.words[0] ^= 1;
    assert_eq!(
        rng::check_cursor(&registry, &changed).unwrap_err().code,
        "CURSOR"
    );
    changed = start.clone();
    changed.config.seed = 2027;
    assert_eq!(
        rng::check_cursor(&registry, &changed).unwrap_err().code,
        "CURSOR"
    );
    changed = start.clone();
    changed.reference_backend = "different-profile".into();
    assert_eq!(
        rng::check_cursor(&registry, &changed).unwrap_err().code,
        "CURSOR"
    );
    changed = start;
    changed.record = registry.lookup(&address(2)).unwrap().clone();
    assert_eq!(
        rng::check_cursor(&registry, &changed).unwrap_err().code,
        "CURSOR"
    );
}

#[test]
fn configuration_and_request_bounds_are_checked_before_allocation() {
    assert_eq!(Config::new("demo", 0, 0).unwrap_err().code, "INTEGER");
    assert_eq!(
        Config::new("demo", 0, rng::MAX_CAPACITY + 1)
            .unwrap_err()
            .code,
        "INTEGER"
    );
    assert_eq!(
        Request::new(address(1), "r1", 0).unwrap_err().code,
        "INTEGER"
    );
    assert_eq!(
        Request::new(address(1), "r1", rng::MAX_OFFSET + 1)
            .unwrap_err()
            .code,
        "INTEGER"
    );
    assert!(Config::new("demo", rng::MAX_SEED, rng::MAX_CAPACITY).is_ok());
}
