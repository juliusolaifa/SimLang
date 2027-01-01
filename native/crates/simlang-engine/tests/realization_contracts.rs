use simlang_engine::checked::check_and_plan;
use simlang_engine::exact::Exact;
use simlang_engine::realization::{exact_to_binary64, qualification_realize};

const MEAN: &str = include_str!("../../../examples/SampleMeanDemo.sl");
const BOTH: &str = include_str!("../../../examples/NormalLocationAndVariance.sl");
fn realize(source: &str) -> simlang_engine::realization::QualificationReceipt {
    qualification_realize(&check_and_plan(source.as_bytes(), "qualification.sl", None).unwrap())
        .unwrap()
}
#[test]
fn complete_fixture_accounting_is_candidates_only() {
    let mean = realize(MEAN);
    let both = realize(BOTH);
    assert_eq!(
        (
            mean.qualification_units(),
            mean.primitive_words(),
            mean.method_invocations(),
            mean.role_candidates()
        ),
        (4, 32, 4, 4)
    );
    assert_eq!(
        (
            both.qualification_units(),
            both.primitive_words(),
            both.method_invocations(),
            both.role_candidates()
        ),
        (8, 96, 16, 40)
    );
    for r in [mean, both] {
        let text = r.to_json();
        for flag in [
            "runtime_ready",
            "dispatch_authorized",
            "scientific_admission",
            "committed",
            "store_accessed",
        ] {
            assert!(text.contains(&format!("\"{flag}\":false")));
        }
        assert!(text.contains("\"admitted_scientific_units\":0"));
        assert!(text.contains("\"unavailable_role_candidates\":0"));
    }
}
#[test]
fn deterministic_replay_is_bound_to_source_and_plan() {
    let first = realize(MEAN);
    let second = realize(MEAN);
    assert_eq!(first.identity(), second.identity());
    assert_eq!(first.to_json(), second.to_json());
    let renamed = realize(&MEAN.replace("SampleMean", "MyAverage"));
    assert_ne!(first.identity(), renamed.identity());
    assert!(renamed.to_json().contains("\"definition\":\"MyAverage\""));
    let changed = realize(&MEAN.replace("m = mean(X)", "m = mean(X) + 2"));
    assert_ne!(first.identity(), changed.identity());
}
#[test]
fn complete_roster_limits_refuse_instead_of_truncating() {
    let source = MEAN.replace("replicates = 4", "replicates = 65");
    let doc = check_and_plan(source.as_bytes(), "resource.sl", None).unwrap();
    assert_eq!(
        qualification_realize(&doc).unwrap_err().code,
        "REALIZATION_RESOURCE_LIMIT"
    );
    let source = MEAN.replace("v : ℝ₊ = 1", "v : ℝ₊ = 1000001");
    let doc = check_and_plan(source.as_bytes(), "law.sl", None).unwrap();
    assert_eq!(
        qualification_realize(&doc).unwrap_err().code,
        "REALIZATION_NORMAL_PROFILE"
    );
}
#[test]
fn unsupported_numeric_backend_refuses_before_qualification() {
    let source = MEAN.replace("m = mean(X)", "m = mean(X) + quantile(Normal(0, 1), 0.975)");
    let doc = check_and_plan(source.as_bytes(), "normal-quantile.sl", None).unwrap();
    assert_eq!(
        qualification_realize(&doc).unwrap_err().code,
        "REALIZATION_OPERATION_PROFILE"
    );
}
#[test]
fn failed_dependent_port_does_not_erase_available_sibling() {
    let source = MEAN
        .replace(
            "m = mean(X)",
            "m = mean(X)\n    d = m - m\n    se = sqrt(1 / (d^2))",
        )
        .replace(
            "output estimate : Estimate(T) = m",
            "output estimate : Estimate(T) = m\n    output standard_error : StandardError(T) = se",
        );
    let r = realize(&source);
    assert!(r.to_json().contains("\"available_role_candidates\":4"));
    assert!(r.to_json().contains("\"unavailable_role_candidates\":4"));
    assert!(r.to_json().contains("\"code\":\"ZERO_DIVISOR\""));
    assert!(
        r.to_json()
            .contains("\"standard_error_for\":{\"producer\":")
    );
    assert_eq!(r.primitive_words(), 32);
}
#[test]
fn named_arguments_and_superscripts_follow_checked_source() {
    let source = BOTH
        .replace("mean(X)", "mean(x = X)")
        .replace("sd(X)", "sd(x = X)")
        .replace("s^2", "s²")
        .replace(
            "quantile(StudentT(n - 1), 0.975)",
            "quantile(p = 0.975, D = StudentT(df = n - 1))",
        );
    let r = realize(&source);
    assert_eq!(r.role_candidates(), 40);
    assert!(r.to_json().contains("\"unavailable_role_candidates\":0"));
}
#[test]
fn conversion_uses_integer_midpoints_and_even_ties() {
    let convert = |s| exact_to_binary64(&Exact::parse(s).unwrap());
    assert_eq!(convert("0").to_bits(), 0);
    assert_eq!(convert("1/10").to_bits(), 0.1_f64.to_bits());
    assert_eq!(
        convert("9007199254740993").to_bits(),
        9007199254740992_f64.to_bits()
    );
    assert_eq!(
        convert("9007199254740995").to_bits(),
        9007199254740996_f64.to_bits()
    );
    assert_eq!(
        convert("-9007199254740993").to_bits(),
        (-9007199254740992_f64).to_bits()
    );
    assert_eq!(
        convert("18014398509481983/2").to_bits(),
        9007199254740992_f64.to_bits()
    );
    assert_eq!(
        convert("1/170141183460469231731687303715884105727").to_bits(),
        (2_f64.powi(-127)).to_bits()
    );
    assert_eq!(
        convert("170141183460469231731687303715884105727").to_bits(),
        (2_f64.powi(127)).to_bits()
    );
}
#[test]
fn source_truth_access_stays_closed_before_realization() {
    let source = MEAN
        .replace("public(n)", "public(n, mu)")
        .replace("input n : ℕ₊", "input n : ℕ₊\n    input hidden : ℝ")
        .replace("n = context.n,", "n = context.n, hidden = context.mu,");
    assert_eq!(
        check_and_plan(source.as_bytes(), "truth.sl", None)
            .unwrap_err()
            .code,
        "TRUTH_ACCESS"
    );
}

#[test]
fn exact_normal_boundary_cannot_be_widened_by_rounding() {
    let too_large = MEAN.replace("mu : ℝ = 0", "mu : ℝ = 1000000.000000000000000000000001");
    let doc = check_and_plan(too_large.as_bytes(), "exact-law.sl", None).unwrap();
    assert_eq!(
        qualification_realize(&doc).unwrap_err().code,
        "REALIZATION_NORMAL_PROFILE"
    );
}

#[test]
fn proven_nonzero_underflow_withholds_only_dependent_candidates() {
    for expression in ["q * 1e-38", "q / 1e38", "q^2"] {
        let source=MEAN.replace("m = mean(X)", &format!("m = mean(X)\n    t = sqrt(1e-38)\n    q = t^16\n    se = sqrt({expression})"))
            .replace("output estimate : Estimate(T) = m","output estimate : Estimate(T) = m\n    output standard_error : StandardError(T) = se");
        let r = realize(&source);
        assert!(r.to_json().contains("\"available_role_candidates\":4"));
        assert!(r.to_json().contains("\"unavailable_role_candidates\":4"));
        assert!(r.to_json().contains("\"code\":\"NONZERO_UNDERFLOW\""));
        assert_eq!(r.primitive_words(), 32);
    }
}

#[test]
fn standard_error_requires_its_exact_associated_available_estimate() {
    let source=MEAN.replace("m = mean(X)","m = mean(X)\n    d = m-m")
        .replace("output estimate : Estimate(T) = m","output estimate : Estimate(T) = m / d\n    output standard_error : StandardError(T) = sqrt(1)");
    let r = realize(&source);
    assert!(r.to_json().contains("\"available_role_candidates\":0"));
    assert!(r.to_json().contains("\"unavailable_role_candidates\":8"));
    assert_eq!(
        r.to_json().matches("\"unavailable_dependency\":{").count(),
        4
    );
    assert!(
        r.to_json()
            .contains("\"port\":\"estimate\",\"code\":\"ZERO_DIVISOR\"")
    );
    let reversed=source.replace("output estimate : Estimate(T) = m / d\n    output standard_error : StandardError(T) = sqrt(1)",
        "output standard_error : StandardError(T) = sqrt(1)\n    output estimate : Estimate(T) = m / d");
    assert_eq!(
        check_and_plan(reversed.as_bytes(), "reversed.sl", None)
            .unwrap_err()
            .code,
        "SE_ASSOCIATION"
    );
}
