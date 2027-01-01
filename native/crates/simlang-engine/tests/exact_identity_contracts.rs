use simlang_engine::exact::{Exact, MAX_DECIMAL_DIGITS, MAX_DECIMAL_EXPONENT};
use simlang_engine::identity::{
    CanonicalValue as Value, MAX_CANONICAL_BYTES, MAX_CANONICAL_DEPTH, canonical_bytes, identify,
    sha256_hex,
};

#[test]
fn finite_decimal_and_rational_spelling_preserve_exact_values() {
    let cases = [
        ("0.1", "1/10"),
        ("1/10", "1/10"),
        ("0.1000", "1/10"),
        ("1e-1", "1/10"),
        ("1.25e+2", "125/1"),
        ("3.0/1.2", "5/2"),
        ("-3/-6", "1/2"),
        ("-0.00", "0/1"),
        ("9007199254740993", "9007199254740993/1"),
        ("9007199254740993.0", "9007199254740993/1"),
    ];
    for (source, expected) in cases {
        assert_eq!(
            Exact::parse(source).unwrap().canonical(),
            expected,
            "{source}"
        );
    }
    assert_ne!(
        Exact::parse("9007199254740993").unwrap(),
        Exact::parse("9007199254740992").unwrap()
    );
}

#[test]
fn exact_arithmetic_reduces_without_float_shortcuts() {
    let tenth = Exact::parse("0.1").unwrap();
    let fifth = Exact::parse("0.2").unwrap();
    assert_eq!(
        tenth.checked_add(&fifth).unwrap(),
        Exact::parse("0.3").unwrap()
    );
    assert_eq!(tenth.checked_sub(&fifth).unwrap().canonical(), "-1/10");
    assert_eq!(tenth.checked_mul(&fifth).unwrap().canonical(), "1/50");
    assert_eq!(tenth.checked_div(&fifth).unwrap().canonical(), "1/2");
    assert_eq!(
        Exact::parse("2/3").unwrap().powi(-3).unwrap().canonical(),
        "27/8"
    );
    assert_eq!(
        Exact::parse("-2").unwrap().powi(3).unwrap().canonical(),
        "-8/1"
    );
    let large = Exact::new(i128::MAX, 2).unwrap();
    let reciprocal = Exact::new(2, i128::MAX).unwrap();
    assert_eq!(
        large.checked_mul(&reciprocal).unwrap(),
        Exact::integer(1).unwrap()
    );
    assert_eq!(
        Exact::new(1, i128::MAX)
            .unwrap()
            .checked_add(&Exact::new(i128::MAX - 1, i128::MAX).unwrap())
            .unwrap(),
        Exact::integer(1).unwrap()
    );
}

#[test]
fn counts_and_refinement_predicates_do_not_round() {
    assert_eq!(
        Exact::parse("9007199254740993").unwrap().to_u64(),
        Some(9_007_199_254_740_993)
    );
    assert_eq!(Exact::parse("1/10").unwrap().to_u64(), None);
    assert_eq!(Exact::parse("-1").unwrap().to_u64(), None);
    assert!(Exact::parse("0").unwrap().is_nonnegative());
    assert!(!Exact::parse("0").unwrap().is_positive());
    assert!(!Exact::parse("-1/10").unwrap().is_nonnegative());
    assert!(Exact::parse("2.00").unwrap().is_integer());
}

#[test]
fn exact_representation_and_domain_limits_refuse_explicitly() {
    assert_eq!(MAX_DECIMAL_DIGITS, 39);
    assert_eq!(MAX_DECIMAL_EXPONENT, 38);
    assert_eq!(
        Exact::parse(&i128::MAX.to_string()).unwrap().numerator(),
        i128::MAX
    );
    assert_eq!(
        Exact::parse("1e-38").unwrap().denominator(),
        10_i128.pow(38)
    );
    for input in [
        "1e39",
        "1e-39",
        "170141183460469231731687303715884105728",
        "1000000000000000000000000000000000000000",
    ] {
        assert_eq!(
            Exact::parse(input).unwrap_err().code,
            "EXACT_REPRESENTATION",
            "{input}"
        );
    }
    assert_eq!(
        Exact::integer(i128::MIN).unwrap_err().code,
        "EXACT_REPRESENTATION"
    );
    assert_eq!(
        Exact::integer(i128::MAX)
            .unwrap()
            .checked_add(&Exact::integer(1).unwrap())
            .unwrap_err()
            .code,
        "EXACT_REPRESENTATION"
    );
    assert_eq!(
        Exact::parse("0").unwrap().powi(-1).unwrap_err().code,
        "EXACT_DOMAIN"
    );
    assert_eq!(Exact::parse("1/0").unwrap_err().code, "EXACT_DOMAIN");
    for input in [
        "", ".1", "1.", " 1", "1 ", "NaN", "Infinity", "1/2/3", "1e", "1e1e1", "--1", "1_000", "١",
    ] {
        assert_eq!(
            Exact::parse(input).unwrap_err().code,
            "EXACT_SYNTAX",
            "{input}"
        );
    }
}

#[test]
fn sha256_matches_standard_functional_vectors() {
    for (bytes, expected) in [
        (
            b"".as_slice(),
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855",
        ),
        (
            b"abc".as_slice(),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
        ),
        (
            b"abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq".as_slice(),
            "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1",
        ),
    ] {
        assert_eq!(sha256_hex(bytes), expected);
    }
    assert_eq!(
        sha256_hex(&vec![b'a'; 1_000_000]),
        "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0"
    );
}

#[test]
fn canonical_schema_has_explicit_domain_type_and_utf8_byte_lengths() {
    let encoded = canonical_bytes("test/v1", &Value::Text("é".to_owned())).unwrap();
    let mut expected = b"SimLang-Canonical-v1\0".to_vec();
    expected.extend_from_slice(&7_u64.to_be_bytes());
    expected.extend_from_slice(b"test/v1");
    expected.push(3);
    expected.extend_from_slice(&2_u64.to_be_bytes());
    expected.extend_from_slice("é".as_bytes());
    assert_eq!(encoded, expected);
    assert_ne!(
        canonical_bytes("test/v1", &Value::Integer(1)).unwrap(),
        canonical_bytes("test/v1", &Value::Text("1".to_owned())).unwrap()
    );
    assert_ne!(
        canonical_bytes("test/v1", &Value::Text("abc".to_owned())).unwrap(),
        canonical_bytes("test/v1", &Value::Bytes(b"abc".to_vec())).unwrap()
    );
    assert_ne!(
        canonical_bytes("test/v1", &Value::Null).unwrap(),
        canonical_bytes("test/v2", &Value::Null).unwrap()
    );
}

#[test]
fn canonical_records_sort_keys_but_sequences_keep_order() {
    let first = Value::Record(vec![
        ("β".into(), Value::Integer(2)),
        ("a".into(), Value::Integer(1)),
    ]);
    let second = Value::Record(vec![
        ("a".into(), Value::Integer(1)),
        ("β".into(), Value::Integer(2)),
    ]);
    assert_eq!(
        identify("test/v1", &first).unwrap(),
        identify("test/v1", &second).unwrap()
    );
    assert_ne!(
        identify(
            "test/v1",
            &Value::List(vec![Value::Integer(1), Value::Integer(2)])
        )
        .unwrap()
        .sha256,
        identify(
            "test/v1",
            &Value::List(vec![Value::Integer(2), Value::Integer(1)])
        )
        .unwrap()
        .sha256
    );
    assert_ne!(
        identify("test/v1", &Value::Record(vec![])).unwrap().sha256,
        identify(
            "test/v1",
            &Value::Record(vec![("optional".into(), Value::Null)])
        )
        .unwrap()
        .sha256
    );
}

#[test]
fn canonical_exact_values_normalize_only_inside_explicit_rational_type() {
    let tenth = Value::Rational(Exact::parse("0.1000").unwrap());
    assert_eq!(
        canonical_bytes("value/v1", &tenth).unwrap(),
        canonical_bytes("value/v1", &Value::Rational(Exact::parse("1/10").unwrap())).unwrap()
    );
    assert_ne!(
        canonical_bytes("value/v1", &Value::Rational(Exact::integer(1).unwrap())).unwrap(),
        canonical_bytes("value/v1", &Value::Integer(1)).unwrap()
    );
    assert_ne!(
        canonical_bytes(
            "value/v1",
            &Value::Rational(Exact::parse("9007199254740993").unwrap())
        )
        .unwrap(),
        canonical_bytes(
            "value/v1",
            &Value::Rational(Exact::parse("9007199254740992").unwrap())
        )
        .unwrap()
    );
    let typed = |role: &str| {
        Value::Record(vec![
            ("role".into(), Value::Text(role.into())),
            ("value".into(), tenth.clone()),
        ])
    };
    assert_ne!(
        identify("value/v1", &typed("Estimate")).unwrap().sha256,
        identify("value/v1", &typed("StandardError"))
            .unwrap()
            .sha256
    );
    assert_ne!(
        canonical_bytes("value/v1", &Value::Text("é".into())).unwrap(),
        canonical_bytes("value/v1", &Value::Text("e\u{301}".into())).unwrap()
    );
}

#[test]
fn malformed_or_oversized_canonical_descriptors_refuse() {
    let duplicate = Value::Record(vec![
        ("x".into(), Value::Null),
        ("x".into(), Value::Boolean(false)),
    ]);
    assert_eq!(
        canonical_bytes("test/v1", &duplicate).unwrap_err().code,
        "IDENTITY_FIELDS"
    );
    for domain in ["", "with space", "nul\0name", "nonascii/é"] {
        assert_eq!(
            canonical_bytes(domain, &Value::Null).unwrap_err().code,
            "IDENTITY_DOMAIN"
        );
    }
    assert_eq!(
        canonical_bytes("test/v1", &Value::Bytes(vec![0; MAX_CANONICAL_BYTES]))
            .unwrap_err()
            .code,
        "IDENTITY_SIZE"
    );
    let mut nested = Value::Null;
    for _ in 0..=MAX_CANONICAL_DEPTH {
        nested = Value::List(vec![nested]);
    }
    assert_eq!(
        canonical_bytes("test/v1", &nested).unwrap_err().code,
        "IDENTITY_DEPTH"
    );
}
