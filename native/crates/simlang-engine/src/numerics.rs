//! Stateless, bounded numerical candidates for native qualification.
//!
//! These functions grant no execution, randomization, scientific admission or
//! persistence authority. Their finite binary64 results concern the supplied
//! represented operands. This candidate profile is neither a certified error
//! enclosure nor qualification of the complete RC2 mathematical library.
//!
//! The profile uses the target's Rust binary64 elementary functions, the normal
//! round-to-nearest environment, explicit operation order and no `mul_add` or
//! fast-math rewriting. The qualified target/toolchain must be recorded by the
//! caller. All available zeros are canonical positive zero.

use std::fmt;

pub const PROFILE_ID: &str = "rust-bounded-scalar-candidate-v0.1";
pub const MEAN_PROFILE_ID: &str = "ordered-binary64-sum-divide-candidate-v0.1";
pub const SD_PROFILE_ID: &str = "shifted-scaled-two-pass-compensated-sd-candidate-v0.1";
pub const NORMAL_PROFILE_ID: &str = "normal-cosine-two-uniform-candidate-v0.1";
pub const STUDENT_PROFILE_ID: &str = "student-inverse-beta-bisection-candidate-v0.1";

pub const MAX_REDUCTION_COUNT: usize = 4096;
pub const NORMAL_MAX_ABS_MEAN: f64 = 1_000_000.0;
pub const NORMAL_MIN_VARIANCE: f64 = 1.0 / 1_073_741_824.0;
pub const NORMAL_MAX_VARIANCE: f64 = 1_000_000.0;
pub const STUDENT_MIN_DF: f64 = 0.25;
pub const STUDENT_MAX_DF: f64 = 10_000.0;
pub const STUDENT_MIN_PROBABILITY: f64 = 1.0 / 4_294_967_296.0;
pub const STUDENT_MAX_PROBABILITY: f64 = 1.0 - STUDENT_MIN_PROBABILITY;
pub const STUDENT_MAX_BRACKET_STEPS: usize = 256;
pub const STUDENT_MAX_BISECTION_STEPS: usize = 256;
pub const STUDENT_MAX_BETA_STEPS: usize = 1024;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericError {
    pub code: &'static str,
    pub message: String,
}

impl fmt::Display for NumericError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}

impl std::error::Error for NumericError {}

pub type NumericResult<T> = Result<T, NumericError>;

fn error(code: &'static str, message: impl Into<String>) -> NumericError {
    NumericError {
        code,
        message: message.into(),
    }
}

fn finite_inputs(values: &[f64]) -> NumericResult<()> {
    if values.iter().all(|value| value.is_finite()) {
        Ok(())
    } else {
        Err(error("NUMERIC_INPUT", "finite binary64 operands required"))
    }
}

/// Check a numerical result and normalize either zero representation to +0.
pub fn checked_finite(value: f64) -> NumericResult<f64> {
    if !value.is_finite() {
        Err(error(
            "NONFINITE_REPRESENTATION",
            "operation produced a nonfinite binary64 result",
        ))
    } else if value == 0.0 {
        Ok(0.0)
    } else {
        Ok(value)
    }
}

fn reduction_inputs(values: &[f64], minimum: usize, code: &'static str) -> NumericResult<()> {
    if values.len() > MAX_REDUCTION_COUNT {
        return Err(error(
            "REDUCTION_RESOURCE",
            "sample exceeds the 4096-element numerical profile",
        ));
    }
    if values.len() < minimum {
        return Err(error(
            code,
            format!("at least {minimum} observations required"),
        ));
    }
    finite_inputs(values)
}

/// Frozen source-level mean order: left-fold binary64 additions, then divide.
///
/// An overflowing intermediate is refused even if a later addend would cancel
/// it. This is deliberately distinct from the reduction inside `sample_sd`.
pub fn ordered_mean(values: &[f64]) -> NumericResult<f64> {
    reduction_inputs(values, 1, "MEAN_INPUT")?;
    let mut total = 0.0;
    for value in values {
        total = checked_finite(total + value)?;
    }
    let answer = checked_finite(total / values.len() as f64)?;
    if answer == 0.0 && total != 0.0 {
        return Err(error(
            "NONZERO_UNDERFLOW",
            "nonzero represented mean rounded to zero",
        ));
    }
    Ok(answer)
}

// The SD reference uses base R mean/sum inside a shifted/scaled algorithm.
// This separately named candidate uses compensated binary64 accumulation for
// those bounded internal reductions. It makes no bitwise-R-reduction claim.
fn compensated_sum(values: impl IntoIterator<Item = f64>) -> f64 {
    let mut total: f64 = 0.0;
    let mut correction = 0.0;
    for value in values {
        let next = total + value;
        correction += if total.abs() >= value.abs() {
            (total - next) + value
        } else {
            (value - next) + total
        };
        total = next;
    }
    total + correction
}

/// Shifted/scaled two-pass sample SD with explicit represented-zero provenance.
///
/// `rounded` means the supplied observations are rounded realizations of
/// mathematical observations. An all-equal represented sample then cannot
/// certify zero mathematical SD. Exact supplied constants may return zero.
pub fn sample_sd(values: &[f64], rounded: bool) -> NumericResult<f64> {
    reduction_inputs(values, 2, "SD_INPUT")?;
    if values.iter().all(|value| *value == values[0]) {
        if rounded {
            return Err(error(
                "UNRESOLVED_ZERO_SD",
                "rounded observations do not establish a constant mathematical sample",
            ));
        }
        return Ok(0.0);
    }

    let differences: Vec<f64> = values.iter().map(|value| value - values[0]).collect();
    let shifted = differences.iter().all(|value| value.is_finite());
    let basis = if shifted { &differences } else { values };
    let scale = basis
        .iter()
        .fold(0.0_f64, |maximum, value| maximum.max(value.abs()));
    // Unequal finite binary64 operands give a positive finite scale in either
    // branch. Keep the check explicit rather than divide on an assumed domain.
    if scale == 0.0 || !scale.is_finite() {
        return Err(error(
            "SD_INPUT",
            "positive finite SD scaling factor required",
        ));
    }
    let scaled: Vec<f64> = basis.iter().map(|value| value / scale).collect();
    let count = scaled.len() as f64;
    let initial_mean = compensated_sum(scaled.iter().copied()) / count;
    let center =
        initial_mean + compensated_sum(scaled.iter().map(|value| value - initial_mean)) / count;
    let squares = compensated_sum(scaled.iter().map(|value| {
        let deviation = value - center;
        deviation * deviation
    }));
    let answer = checked_finite(scale * (squares / (count - 1.0)).sqrt())?;
    if answer == 0.0 {
        return Err(error(
            "NONZERO_UNDERFLOW",
            "nonconstant represented sample SD rounded to zero",
        ));
    }
    Ok(answer)
}

/// Scalar cosine Box-Muller candidate from one already assigned ordered pair.
///
/// The caller owns packet authentication and full-batch consumption. This
/// function cannot draw, cache a sine variate, change a cursor or admit a sample.
pub fn normal(mean: f64, variance: f64, u1: f64, u2: f64) -> NumericResult<f64> {
    finite_inputs(&[mean, variance, u1, u2])?;
    if variance <= 0.0 || u1 <= 0.0 || u1 >= 1.0 || u2 <= 0.0 || u2 >= 1.0 {
        return Err(error(
            "NORMAL_INPUT",
            "positive variance and two represented open uniforms required",
        ));
    }
    if mean.abs() > NORMAL_MAX_ABS_MEAN
        || !(NORMAL_MIN_VARIANCE..=NORMAL_MAX_VARIANCE).contains(&variance)
    {
        return Err(error(
            "RC2_LAW_NUMERICAL_SCOPE",
            "Normal parameters lie outside this bounded candidate profile",
        ));
    }
    let radius = (-2.0 * u1.ln()).sqrt();
    let angle = (2.0 * std::f64::consts::PI) * u2;
    let z = radius * angle.cos();
    let shift = checked_finite(variance.sqrt() * z)?;
    if shift == 0.0 && z != 0.0 {
        return Err(error(
            "NONZERO_UNDERFLOW",
            "nonzero represented Normal shift rounded to zero",
        ));
    }
    checked_finite(mean + shift)
}

// Stirling correction through x^-19, used only for x >= 16. The fixed
// approximation is part of this candidate profile, not an interval certificate.
fn stirling_correction(x: f64) -> f64 {
    let inverse = 1.0 / x;
    let square = inverse * inverse;
    let series = 1.0 / 12.0
        + square
            * (-1.0 / 360.0
                + square
                    * (1.0 / 1260.0
                        + square
                            * (-1.0 / 1680.0
                                + square
                                    * (1.0 / 1188.0
                                        + square
                                            * (-691.0 / 360360.0
                                                + square
                                                    * (1.0 / 156.0
                                                        + square
                                                            * (-3617.0 / 122400.0
                                                                + square
                                                                    * (43867.0 / 244188.0
                                                                        + square
                                                                            * (-174611.0
                                                                                / 125400.0)))))))));
    inverse * series
}

// log B(a, 1/2) without subtracting two large log-Gamma values. The recurrence
// raises small a before a stable Stirling-ratio difference using log1p.
fn log_beta_half(mut a: f64) -> f64 {
    let mut increments = Vec::with_capacity(16);
    while a < 16.0 {
        increments.push((0.5 / a).ln_1p());
        a += 1.0;
    }
    let gamma_ratio = 0.5 * a.ln()
        + (a * (0.5 / a).ln_1p() - 0.5)
        + (stirling_correction(a + 0.5) - stirling_correction(a));
    0.5 * std::f64::consts::PI.ln() - gamma_ratio + compensated_sum(increments)
}

fn convergence_error(message: &'static str) -> NumericError {
    error("QUANTILE_CONVERGENCE", message)
}

fn bounded_denominator(value: f64) -> f64 {
    const TINY: f64 = 1e-300;
    if value.abs() < TINY {
        TINY.copysign(value)
    } else {
        value
    }
}

// Modified Lentz evaluation of the incomplete-beta continued fraction.
fn beta_fraction(a: f64, b: f64, x: f64) -> NumericResult<f64> {
    let sum = a + b;
    let plus = a + 1.0;
    let minus = a - 1.0;
    let mut c = 1.0;
    let mut d = 1.0 / bounded_denominator(1.0 - sum * x / plus);
    let mut h = d;
    for iteration in 1..=STUDENT_MAX_BETA_STEPS {
        let m = iteration as f64;
        let twice = 2.0 * m;
        let even = m * (b - m) * x / ((minus + twice) * (a + twice));
        d = 1.0 / bounded_denominator(1.0 + even * d);
        c = bounded_denominator(1.0 + even / c);
        h *= d * c;
        let odd = -(a + m) * (sum + m) * x / ((a + twice) * (plus + twice));
        d = 1.0 / bounded_denominator(1.0 + odd * d);
        c = bounded_denominator(1.0 + odd / c);
        let change = d * c;
        h *= change;
        if !h.is_finite() || !change.is_finite() {
            return Err(convergence_error(
                "incomplete-beta iteration became nonfinite",
            ));
        }
        if (change - 1.0).abs() <= 8.0 * f64::EPSILON {
            if h <= 0.0 {
                return Err(convergence_error("incomplete-beta fraction is nonpositive"));
            }
            return Ok(h);
        }
    }
    Err(convergence_error(
        "incomplete-beta iteration budget exhausted",
    ))
}

fn regularized_beta(x: f64, a: f64, b: f64, log_beta: f64) -> NumericResult<f64> {
    if x <= 0.0 {
        return Ok(0.0);
    }
    if x >= 1.0 {
        return Ok(1.0);
    }
    let log_front = a * x.ln() + b * (-x).ln_1p() - log_beta;
    let front = log_front.exp();
    let value = if x < (a + 1.0) / (a + b + 2.0) {
        front * beta_fraction(a, b, x)? / a
    } else {
        1.0 - front * beta_fraction(b, a, 1.0 - x)? / b
    };
    if !value.is_finite() || !(0.0..=1.0).contains(&value) {
        return Err(convergence_error(
            "incomplete-beta result left the probability range",
        ));
    }
    Ok(value)
}

fn student_probability(t: f64, df: f64, central: bool, log_beta: f64) -> NumericResult<f64> {
    let square = t * t;
    let denominator = df + square;
    if !denominator.is_finite() {
        return Err(convergence_error(
            "Student bracket exceeded the finite numerical range",
        ));
    }
    if central {
        // Compute F(t)-1/2 directly, preserving probabilities adjacent to 1/2.
        Ok(0.5 * regularized_beta(square / denominator, 0.5, df / 2.0, log_beta)?)
    } else {
        // Compute the small survival probability directly, never as 1-F(t).
        Ok(0.5 * regularized_beta(df / denominator, df / 2.0, 0.5, log_beta)?)
    }
}

// Positive abscissae and weights of the 16-point Gauss–Legendre rule.
const NORMAL_TAIL_QUADRATURE: [(f64, f64); 8] = [
    (0.095_012_509_837_637_44, 0.189_450_610_455_068_5),
    (0.281_603_550_779_258_9, 0.182_603_415_044_923_6),
    (0.458_016_777_657_227_4, 0.169_156_519_395_002_54),
    (0.617_876_244_402_643_8, 0.149_595_988_816_576_73),
    (0.755_404_408_355_003, 0.124_628_971_255_533_87),
    (0.865_631_202_387_831_8, 0.095_158_511_682_492_78),
    (0.944_575_023_073_232_6, 0.062_253_523_938_647_89),
    (0.989_400_934_991_649_9, 0.027_152_459_411_754_095),
];

fn representable_tail(value: f64) -> NumericResult<f64> {
    if !(f64::MIN_POSITIVE..=1.0).contains(&value) {
        return Err(error(
            "TAIL_NUMERICAL_SCOPE",
            "tail leaves normal binary64 probability range",
        ));
    }
    Ok(value)
}

/// Two-sided Normal probability from a positive, bounded quadrature.
pub(crate) fn normal_two_sided(statistic: f64) -> NumericResult<f64> {
    finite_inputs(&[statistic])?;
    let z = statistic.abs();
    if z == 0.0 {
        return Ok(1.0);
    }
    // For z >= 38 the two-sided tail is smaller than the minimum
    // normal binary64 number, using the Normal Mills upper bound.
    if z >= 38.0 {
        return Err(error(
            "TAIL_NUMERICAL_SCOPE",
            "Normal tail is smaller than the numerical envelope",
        ));
    }
    let scale = z.max(1.0);
    let linear = z / scale;
    let quadratic = 0.5 / (scale * scale);
    let integrand = |u: f64| (-linear * u - quadratic * u * u).exp();
    let integral = compensated_sum((0..96).map(|index| {
        let midpoint = (f64::from(index) + 0.5) * 0.5;
        let panel: f64 = NORMAL_TAIL_QUADRATURE
            .iter()
            .map(|&(node, weight)| {
                let shift = 0.25 * node;
                weight * (integrand(midpoint - shift) + integrand(midpoint + shift))
            })
            .sum();
        0.25 * panel
    }));
    let tail = std::f64::consts::FRAC_2_SQRT_PI
        * std::f64::consts::FRAC_1_SQRT_2
        * (-0.5 * z * z).exp()
        * (integral / scale);
    representable_tail(tail)
}

/// Two-sided Student probability through the existing direct beta tail.
pub(crate) fn student_two_sided(statistic: f64, df: f64) -> NumericResult<f64> {
    finite_inputs(&[statistic, df])?;
    if !(STUDENT_MIN_DF..=STUDENT_MAX_DF).contains(&df) {
        return Err(error(
            "TAIL_NUMERICAL_SCOPE",
            "Student degrees of freedom leave the numerical profile",
        ));
    }
    representable_tail(
        2.0 * student_probability(statistic.abs(), df, false, log_beta_half(df / 2.0))?,
    )
}

/// Bounded Student quantile from a symmetric incomplete-beta inversion.
///
/// The bracket and continued fraction have explicit finite iteration budgets.
/// Central probabilities and small tails use separate direct evaluations to
/// avoid subtractive loss. Interval contraction establishes solver termination,
/// not a certified enclosure of the exact distribution quantile.
pub fn student_t_quantile(df: f64, p: f64) -> NumericResult<f64> {
    finite_inputs(&[df, p])?;
    if df <= 0.0 || p <= 0.0 || p >= 1.0 {
        return Err(error(
            "QUANTILE_INPUT",
            "positive degrees of freedom and interior probability required",
        ));
    }
    if !(STUDENT_MIN_DF..=STUDENT_MAX_DF).contains(&df)
        || !(STUDENT_MIN_PROBABILITY..=STUDENT_MAX_PROBABILITY).contains(&p)
    {
        return Err(error(
            "QUANTILE_NUMERICAL_SCOPE",
            "Student parameters lie outside this bounded candidate profile",
        ));
    }
    if p == 0.5 {
        return Ok(0.0);
    }
    let tail = if p < 0.5 { p } else { 1.0 - p };
    let central = tail >= 0.25;
    let target = if central { (p - 0.5).abs() } else { tail };
    let log_beta = log_beta_half(df / 2.0);
    let below = |t: f64| -> NumericResult<bool> {
        let probability = student_probability(t, df, central, log_beta)?;
        Ok(if central {
            probability < target
        } else {
            probability > target
        })
    };

    let mut lower = 0.0;
    let mut upper = 1.0;
    let mut bracketed = false;
    for _ in 0..STUDENT_MAX_BRACKET_STEPS {
        if !below(upper)? {
            bracketed = true;
            break;
        }
        lower = upper;
        upper *= 2.0;
    }
    if !bracketed {
        return Err(convergence_error(
            "Student quantile bracket budget exhausted",
        ));
    }
    for _ in 0..STUDENT_MAX_BISECTION_STEPS {
        let middle = lower + (upper - lower) * 0.5;
        if middle == lower || middle == upper {
            let answer = if p < 0.5 { -middle } else { middle };
            if answer == 0.0 {
                return Err(error(
                    "NONZERO_UNDERFLOW",
                    "nonmedian Student quantile rounded to zero",
                ));
            }
            return checked_finite(answer);
        }
        if below(middle)? {
            lower = middle;
        } else {
            upper = middle;
        }
    }
    Err(convergence_error(
        "Student quantile bisection budget exhausted",
    ))
}
