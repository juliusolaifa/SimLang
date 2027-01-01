use simlang_engine::numerics::{self, NumericResult};

fn code<T: std::fmt::Debug>(result: NumericResult<T>) -> &'static str {
    result.expect_err("expected typed numerical refusal").code
}

fn close(actual: f64, expected: f64, tolerance: f64) {
    assert!(
        (actual - expected).abs() <= tolerance * expected.abs().max(1.0),
        "actual {actual:.17e}, expected {expected:.17e}"
    );
}

#[test]
fn finite_values_and_zero_are_explicit() {
    assert_eq!(numerics::checked_finite(-0.0).unwrap().to_bits(), 0);
    assert_eq!(
        numerics::checked_finite(f64::from_bits(1))
            .unwrap()
            .to_bits(),
        1
    );
    for value in [f64::NAN, f64::INFINITY, f64::NEG_INFINITY] {
        assert_eq!(
            code(numerics::checked_finite(value)),
            "NONFINITE_REPRESENTATION"
        );
    }
}

#[test]
fn mean_preserves_order_and_intermediate_refusals() {
    assert_eq!(numerics::ordered_mean(&[1e16, 1.0, -1e16]).unwrap(), 0.0);
    assert_eq!(
        numerics::ordered_mean(&[1e16, -1e16, 1.0]).unwrap(),
        1.0 / 3.0
    );
    assert_eq!(
        code(numerics::ordered_mean(&[f64::MAX, f64::MAX, -f64::MAX])),
        "NONFINITE_REPRESENTATION"
    );
    assert_eq!(
        code(numerics::ordered_mean(&[f64::from_bits(1), 0.0, 0.0])),
        "NONZERO_UNDERFLOW"
    );
    assert_eq!(numerics::ordered_mean(&[-0.0, 0.0]).unwrap().to_bits(), 0);
}

#[test]
fn sample_shape_and_input_limits_refuse_before_computation() {
    assert_eq!(code(numerics::ordered_mean(&[])), "MEAN_INPUT");
    assert_eq!(code(numerics::sample_sd(&[], false)), "SD_INPUT");
    assert_eq!(code(numerics::sample_sd(&[1.0], false)), "SD_INPUT");
    let oversized = vec![1.0; numerics::MAX_REDUCTION_COUNT + 1];
    assert_eq!(
        code(numerics::ordered_mean(&oversized)),
        "REDUCTION_RESOURCE"
    );
    assert_eq!(
        code(numerics::sample_sd(&oversized, false)),
        "REDUCTION_RESOURCE"
    );
    assert_eq!(
        code(numerics::ordered_mean(&[1.0, f64::NAN])),
        "NUMERIC_INPUT"
    );
    assert_eq!(
        code(numerics::sample_sd(&[1.0, f64::INFINITY], false)),
        "NUMERIC_INPUT"
    );
}

#[test]
fn sd_keeps_exact_and_rounded_constant_evidence_distinct() {
    assert_eq!(
        numerics::sample_sd(&[7.0, 7.0], false).unwrap().to_bits(),
        0
    );
    assert_eq!(
        code(numerics::sample_sd(&[7.0, 7.0], true)),
        "UNRESOLVED_ZERO_SD"
    );
    close(
        numerics::sample_sd(&[1.0, 2.0, 3.0, 4.0], true).unwrap(),
        (5.0_f64 / 3.0).sqrt(),
        2e-15,
    );
    let offset = 2.0_f64.powi(50);
    close(
        numerics::sample_sd(&[offset, offset + 1.0, offset + 2.0], true).unwrap(),
        1.0,
        2e-15,
    );
}

#[test]
fn sd_scales_overflowing_differences_and_preserves_range_failures() {
    let wide = numerics::sample_sd(&[-1e308, 0.0, 1e308], false).unwrap();
    close(wide, 1e308, 2e-15);
    assert_eq!(
        code(numerics::sample_sd(&[-f64::MAX, f64::MAX], false)),
        "NONFINITE_REPRESENTATION"
    );
    let mut tiny = vec![0.0; numerics::MAX_REDUCTION_COUNT];
    tiny[0] = f64::from_bits(1);
    assert_eq!(code(numerics::sample_sd(&tiny, false)), "NONZERO_UNDERFLOW");
}

#[test]
fn normal_is_ordered_cosine_transform_with_bounded_parameters() {
    let transformed = numerics::normal(0.0, 1.0, 0.5, 0.5).unwrap();
    close(transformed, -(2.0 * 2.0_f64.ln()).sqrt(), 2e-15);
    assert_eq!(
        numerics::normal(-transformed, 1.0, 0.5, 0.5)
            .unwrap()
            .to_bits(),
        0
    );
    assert_ne!(
        numerics::normal(0.0, 1.0, 0.25, 0.75).unwrap().to_bits(),
        numerics::normal(0.0, 1.0, 0.75, 0.25).unwrap().to_bits()
    );
    assert_eq!(code(numerics::normal(0.0, 0.0, 0.5, 0.5)), "NORMAL_INPUT");
    assert_eq!(code(numerics::normal(0.0, 1.0, 0.0, 0.5)), "NORMAL_INPUT");
    assert_eq!(code(numerics::normal(0.0, 1.0, 0.5, 1.0)), "NORMAL_INPUT");
    assert_eq!(
        code(numerics::normal(
            0.0,
            numerics::NORMAL_MIN_VARIANCE / 2.0,
            0.5,
            0.5
        )),
        "RC2_LAW_NUMERICAL_SCOPE"
    );
    assert_eq!(
        code(numerics::normal(f64::NAN, 1.0, 0.5, 0.5)),
        "NUMERIC_INPUT"
    );
}

#[test]
fn student_median_symmetry_and_known_cauchy_values() {
    for df in [0.25, 1.0, 2.0, 3.0, 7.0, 10_000.0] {
        assert_eq!(numerics::student_t_quantile(df, 0.5).unwrap().to_bits(), 0);
        let low = numerics::student_t_quantile(df, 0.125).unwrap();
        let high = numerics::student_t_quantile(df, 0.875).unwrap();
        assert_eq!(low, -high);
    }
    close(numerics::student_t_quantile(1.0, 0.75).unwrap(), 1.0, 2e-13);
    close(
        numerics::student_t_quantile(1.0, 0.875).unwrap(),
        1.0 + 2.0_f64.sqrt(),
        2e-13,
    );
    close(
        numerics::student_t_quantile(2.0, 0.75).unwrap(),
        (2.0_f64 / 3.0).sqrt(),
        2e-13,
    );
}

#[test]
fn student_boundaries_are_finite_and_adjacent_median_values_keep_sign() {
    for df in [numerics::STUDENT_MIN_DF, numerics::STUDENT_MAX_DF] {
        let low = numerics::student_t_quantile(df, numerics::STUDENT_MIN_PROBABILITY).unwrap();
        let high = numerics::student_t_quantile(df, numerics::STUDENT_MAX_PROBABILITY).unwrap();
        assert!(low.is_finite() && low < 0.0);
        assert_eq!(low, -high);
        let near_low =
            numerics::student_t_quantile(df, f64::from_bits(0.5_f64.to_bits() - 1)).unwrap();
        let near_high =
            numerics::student_t_quantile(df, f64::from_bits(0.5_f64.to_bits() + 1)).unwrap();
        assert!(near_low < 0.0 && near_high > 0.0);
    }
}

#[test]
fn student_domain_and_profile_refusals_are_separate() {
    for (df, p) in [(0.0, 0.5), (-1.0, 0.75), (1.0, 0.0), (1.0, 1.0)] {
        assert_eq!(code(numerics::student_t_quantile(df, p)), "QUANTILE_INPUT");
    }
    for (df, p) in [
        (0.125, 0.75),
        (10_001.0, 0.75),
        (1.0, numerics::STUDENT_MIN_PROBABILITY / 2.0),
        (1.0, 1.0 - numerics::STUDENT_MIN_PROBABILITY / 2.0),
    ] {
        assert_eq!(
            code(numerics::student_t_quantile(df, p)),
            "QUANTILE_NUMERICAL_SCOPE"
        );
    }
    assert_eq!(
        code(numerics::student_t_quantile(f64::INFINITY, 0.75)),
        "NUMERIC_INPUT"
    );
}
