//! Numerical candidates on supplied ordered A3/A4 operands. The fitted
//! carriers do not grant observation authority, scientific admission or
//! execution outside this numerical library.

pub use crate::likelihood_order::PoissonLikelihoodBounds;
use crate::numerics;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Family {
    GaussianIdentity,
    PoissonLog,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Model {
    Full,
    InterceptOnly,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Coefficient {
    Estimated {
        value: f64,
        standard_error: Option<f64>,
    },
    StructurallyFixedZero,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum FitRefusal {
    InvalidObservedCarrier,
    InvalidPoissonResponse,
    RankDeficientDesign,
    NonexistentFinitePoissonMle,
    UnsupportedBalancedProfile,
    PoissonCountOutsideNumericalDomain,
    UnresolvedCoefficient,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum FitDisposition {
    Invalid,
    TerminalScientificFailure,
    Unresolved,
}

impl FitRefusal {
    pub fn disposition(self) -> FitDisposition {
        match self {
            Self::InvalidObservedCarrier | Self::InvalidPoissonResponse => FitDisposition::Invalid,
            Self::RankDeficientDesign | Self::NonexistentFinitePoissonMle => {
                FitDisposition::TerminalScientificFailure
            }
            Self::UnsupportedBalancedProfile
            | Self::PoissonCountOutsideNumericalDomain
            | Self::UnresolvedCoefficient => FitDisposition::Unresolved,
        }
    }
}

/// A borrowed supplied operand pair. Its lifetime and identity are used to
/// refuse unmatched numerical comparisons, not to authenticate scientific rows.
#[derive(Debug)]
pub struct SuppliedRows<'a> {
    predictor: &'a [f64],
    response: &'a [f64],
}

impl<'a> SuppliedRows<'a> {
    pub fn new(predictor: &'a [f64], response: &'a [f64]) -> Self {
        Self {
            predictor,
            response,
        }
    }

    pub fn fit(&self, family: Family, model: Model) -> Result<SuppliedFit<'_, 'a>, FitRefusal> {
        let n = self.response.len();
        if !(3..=50_000).contains(&n)
            || n != self.predictor.len()
            || self
                .predictor
                .iter()
                .chain(self.response)
                .any(|v| !v.is_finite())
        {
            return Err(FitRefusal::InvalidObservedCarrier);
        }
        if family == Family::PoissonLog
            && self.response.iter().any(|v| *v < 0.0 || v.fract() != 0.0)
        {
            return Err(FitRefusal::InvalidPoissonResponse);
        }
        if model == Model::Full && self.predictor.iter().all(|x| *x == self.predictor[0]) {
            return Err(FitRefusal::RankDeficientDesign);
        }
        if family == Family::PoissonLog && self.response.iter().any(|v| *v > 4096.0) {
            return Err(FitRefusal::PoissonCountOutsideNumericalDomain);
        }
        let half = n / 2;
        if !matches!(n, 20 | 40)
            || self.predictor[..half].iter().any(|x| *x != -1.0)
            || self.predictor[half..].iter().any(|x| *x != 1.0)
        {
            return Err(FitRefusal::UnsupportedBalancedProfile);
        }
        let rank = if model == Model::Full { 2 } else { 1 };
        let (intercept, slope, standard_error, totals) = match family {
            Family::GaussianIdentity => {
                let (intercept, slope, se) = self.gaussian(model, rank)?;
                (intercept, slope, se, None)
            }
            Family::PoissonLog => {
                // Counts are exact, each is at most 4096 and n is at most 40.
                let sum = |rows: &[f64]| rows.iter().map(|y| *y as u64).sum::<u64>();
                let left = sum(&self.response[..half]);
                let right = sum(&self.response[half..]);
                let total = left + right;
                if total == 0 || (model == Model::Full && (left == 0 || right == 0)) {
                    return Err(FitRefusal::NonexistentFinitePoissonMle);
                }
                match model {
                    Model::Full => {
                        let lo = (left as f64 / half as f64).ln();
                        let hi = (right as f64 / half as f64).ln();
                        let se = 0.5 * (1.0 / left as f64 + 1.0 / right as f64).sqrt();
                        (
                            0.5 * (lo + hi),
                            0.5 * (hi - lo),
                            Some(se),
                            Some([left, right]),
                        )
                    }
                    Model::InterceptOnly => {
                        let rate = total as f64 / n as f64;
                        (
                            rate.ln(),
                            0.0,
                            Some(1.0 / (total as f64).sqrt()),
                            Some([left, right]),
                        )
                    }
                }
            }
        };
        let intercept =
            numerics::checked_finite(intercept).map_err(|_| FitRefusal::UnresolvedCoefficient)?;
        let slope =
            numerics::checked_finite(slope).map_err(|_| FitRefusal::UnresolvedCoefficient)?;
        Ok(SuppliedFit {
            rows: self,
            family,
            model,
            residual_df: n - rank,
            coefficients: [
                Coefficient::Estimated {
                    value: intercept,
                    standard_error,
                },
                if model == Model::Full {
                    Coefficient::Estimated {
                        value: slope,
                        standard_error,
                    }
                } else {
                    Coefficient::StructurallyFixedZero
                },
            ],
            totals,
        })
    }

    fn gaussian(&self, model: Model, rank: usize) -> Result<(f64, f64, Option<f64>), FitRefusal> {
        let mean = |rows: &[f64]| {
            numerics::ordered_mean(rows).map_err(|_| FitRefusal::UnresolvedCoefficient)
        };
        let n = self.response.len();
        let half = n / 2;
        let (intercept, slope, left, right) = match model {
            Model::Full => {
                let left = mean(&self.response[..half])?;
                let right = mean(&self.response[half..])?;
                (
                    0.5 * left + 0.5 * right,
                    0.5 * right - 0.5 * left,
                    left,
                    right,
                )
            }
            Model::InterceptOnly => {
                let center = mean(self.response)?;
                (center, 0.0, center, center)
            }
        };
        let norm = self
            .response
            .iter()
            .enumerate()
            .fold(0.0_f64, |norm, (index, y)| {
                let center = if index < half { left } else { right };
                norm.hypot(*y - center)
            });
        let se = norm / ((n * (n - rank)) as f64).sqrt();
        let available = (se.is_finite() && se > 0.0).then_some(se);
        Ok((intercept, slope, available))
    }
}

#[derive(Debug)]
pub struct SuppliedFit<'input, 'rows> {
    rows: &'input SuppliedRows<'rows>,
    family: Family,
    model: Model,
    residual_df: usize,
    coefficients: [Coefficient; 2],
    totals: Option<[u64; 2]>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum IntervalProcedure {
    Student95,
    Wald95,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum InferenceRefusal {
    InapplicableModel,
    UnavailableStandardError,
    MismatchedObservedOperands,
    UnresolvedNumerics,
}

impl SuppliedFit<'_, '_> {
    pub fn coefficients(&self) -> &[Coefficient; 2] {
        &self.coefficients
    }

    pub fn residual_df(&self) -> usize {
        self.residual_df
    }

    /// Candidate slope interval at the registered 95% level.
    pub fn slope_interval(
        &self,
        procedure: IntervalProcedure,
    ) -> Result<[f64; 2], InferenceRefusal> {
        let (value, se) = slope_with_se(self.family, self.model, self.coefficients[1], procedure)?;
        slope95_endpoints(value, se, self.residual_df, procedure)
    }

    /// Candidate two-sided test of a zero slope under the supplying fit.
    pub fn slope_test(
        &self,
        procedure: IntervalProcedure,
    ) -> Result<SuppliedSlopeTest, InferenceRefusal> {
        let (slope, se) = slope_with_se(self.family, self.model, self.coefficients[1], procedure)?;
        let statistic = slope / se;
        let probability = match procedure {
            IntervalProcedure::Student95 => {
                numerics::student_two_sided(statistic, self.residual_df as f64)
            }
            IntervalProcedure::Wald95 => numerics::normal_two_sided(statistic),
        }
        .map_err(|_| InferenceRefusal::UnresolvedNumerics)?;
        Ok(SuppliedSlopeTest {
            statistic,
            probability,
        })
    }
}

pub(crate) fn slope_with_se(
    family: Family,
    model: Model,
    slope: Coefficient,
    procedure: IntervalProcedure,
) -> Result<(f64, f64), InferenceRefusal> {
    if model != Model::Full
        || (procedure == IntervalProcedure::Student95 && family != Family::GaussianIdentity)
    {
        return Err(InferenceRefusal::InapplicableModel);
    }
    match slope {
        Coefficient::Estimated {
            value,
            standard_error: Some(se),
        } => Ok((value, se)),
        _ => Err(InferenceRefusal::UnavailableStandardError),
    }
}

pub(crate) const WALD95_CRITICAL: f64 = 1.959_963_984_540_054;

pub(crate) fn slope95_endpoints(
    value: f64,
    se: f64,
    residual_df: usize,
    procedure: IntervalProcedure,
) -> Result<[f64; 2], InferenceRefusal> {
    let critical = match procedure {
        IntervalProcedure::Student95 => numerics::student_t_quantile(residual_df as f64, 0.975)
            .map_err(|_| InferenceRefusal::UnresolvedNumerics)?,
        IntervalProcedure::Wald95 => WALD95_CRITICAL,
    };
    let halfwidth = se * critical;
    let endpoints = [value - halfwidth, value + halfwidth];
    if !endpoints.iter().all(|v| v.is_finite()) || endpoints[0] >= endpoints[1] {
        return Err(InferenceRefusal::UnresolvedNumerics);
    }
    Ok(endpoints)
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SuppliedSlopeTest {
    statistic: f64,
    probability: f64,
}

impl SuppliedSlopeTest {
    pub fn statistic(&self) -> f64 {
        self.statistic
    }

    pub fn probability(&self) -> f64 {
        self.probability
    }

    /// Compare the represented value to the registered exact 0.05 level.
    /// Binary64 0.05 rounds upward and its immediate predecessor is below
    /// the exact decimal. The strict binary64 cut selects the same values.
    pub fn reject(&self) -> bool {
        self.probability < 0.05
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum PoissonLikelihoodRatio {
    StructuralZero,
    Positive(f64),
}

/// Candidate deviance statistic for distinct, matched supplied numerical fits.
/// The chi-square reference and scientific admission belong to the caller's
/// separate registered inference and evidence contract.
pub fn poisson_likelihood_ratio(
    full: &SuppliedFit<'_, '_>,
    restricted: &SuppliedFit<'_, '_>,
) -> Result<PoissonLikelihoodRatio, InferenceRefusal> {
    poisson_likelihood_from_totals(matched_poisson_totals(full, restricted)?)
}

pub(crate) fn poisson_likelihood_from_totals(
    [left, right]: [u64; 2],
) -> Result<PoissonLikelihoodRatio, InferenceRefusal> {
    if left == right {
        return Ok(PoissonLikelihoodRatio::StructuralZero);
    }
    let total = (left + right) as f64;
    let contrast = left.abs_diff(right) as f64 / total;
    let term = if contrast <= 0.25 {
        // 2 * sum(delta^(2k)/(2k*(2k-1))). This positive series avoids
        // cancellation at the smallest supported difference in group totals.
        let squared = contrast * contrast;
        let mut power = squared;
        let mut sum = 0.0;
        for k in 1..=16 {
            let even = 2 * k;
            sum += power / (even * (even - 1)) as f64;
            power *= squared;
        }
        2.0 * sum
    } else {
        (1.0 - contrast) * (-contrast).ln_1p() + (1.0 + contrast) * contrast.ln_1p()
    };
    let value = total * term;
    if !value.is_finite() || value <= 0.0 {
        return Err(InferenceRefusal::UnresolvedNumerics);
    }
    Ok(PoissonLikelihoodRatio::Positive(value))
}

fn matched_poisson_totals(
    full: &SuppliedFit<'_, '_>,
    restricted: &SuppliedFit<'_, '_>,
) -> Result<[u64; 2], InferenceRefusal> {
    if full.family != Family::PoissonLog
        || restricted.family != Family::PoissonLog
        || full.model != Model::Full
        || restricted.model != Model::InterceptOnly
    {
        return Err(InferenceRefusal::InapplicableModel);
    }
    if !std::ptr::eq(full.rows, restricted.rows) || full.totals != restricted.totals {
        return Err(InferenceRefusal::MismatchedObservedOperands);
    }
    full.totals.ok_or(InferenceRefusal::UnresolvedNumerics)
}

/// Decision enclosure for authentic matched supplied fit roles.
pub fn poisson_likelihood_decision_evidence(
    full: &SuppliedFit<'_, '_>,
    restricted: &SuppliedFit<'_, '_>,
) -> Result<PoissonLikelihoodBounds, InferenceRefusal> {
    let [left, right] = matched_poisson_totals(full, restricted)?;
    Ok(crate::likelihood_order::deviance_bounds(left, right))
}

/// Asymptotic chi-square-one probability candidate for matched supplied fits.
/// A decision requires certified likelihood ordering at the registered
/// level and agreement with the represented numerical probability.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SuppliedLikelihoodRatioTest {
    pub statistic: PoissonLikelihoodRatio,
    pub probability: f64,
    pub reject: Option<bool>,
}

pub fn poisson_likelihood_ratio_test(
    full: &SuppliedFit<'_, '_>,
    restricted: &SuppliedFit<'_, '_>,
) -> Result<SuppliedLikelihoodRatioTest, InferenceRefusal> {
    let statistic = poisson_likelihood_ratio(full, restricted)?;
    let probability = match statistic {
        PoissonLikelihoodRatio::StructuralZero => 1.0,
        PoissonLikelihoodRatio::Positive(value) => numerics::normal_two_sided(value.sqrt())
            .map_err(|_| InferenceRefusal::UnresolvedNumerics)?,
    };
    let bounds = poisson_likelihood_decision_evidence(full, restricted)?;
    let reject = bounds
        .decision()
        .filter(|decision| *decision == (probability < 0.05));
    Ok(SuppliedLikelihoodRatioTest {
        statistic,
        probability,
        reject,
    })
}

#[cfg(test)]
mod tail_controls {
    use super::*;

    #[test]
    fn strict_cut_keeps_equality_and_distinguishes_adjacent_probabilities() {
        for (probability, reject) in [
            (0.05_f64.next_down(), true),
            (0.05, false),
            (0.05_f64.next_up(), false),
        ] {
            assert_eq!(
                SuppliedSlopeTest {
                    statistic: 2.0,
                    probability
                }
                .reject(),
                reject
            );
        }
    }

    #[test]
    fn tails_match_independent_base_r_references_and_refuse_underflow() {
        const TSV: &str =
            include_str!("../../../../qualification/p6-m1-supplied-fitting/a4/reference.tsv");
        for line in TSV.lines().skip(1) {
            let [z, normal, t18, t38]: [f64; 4] = line
                .split('\t')
                .map(|field| field.parse().unwrap())
                .collect::<Vec<_>>()
                .try_into()
                .unwrap();
            let bounds = |actual: f64, expected: f64| {
                assert!(
                    (actual / expected - 1.0).abs() <= 3e-12,
                    "z={z}: actual {actual}, reference {expected}"
                );
            };
            for sign in [-1.0, 1.0] {
                bounds(numerics::normal_two_sided(sign * z).unwrap(), normal);
                bounds(numerics::student_two_sided(sign * z, 18.0).unwrap(), t18);
                bounds(numerics::student_two_sided(sign * z, 38.0).unwrap(), t38);
            }
        }
        assert_eq!(numerics::normal_two_sided(0.0).unwrap(), 1.0);
        assert_eq!(numerics::student_two_sided(0.0, 18.0).unwrap(), 1.0);
        assert!(numerics::normal_two_sided(38.0).is_err());
        assert!(numerics::normal_two_sided(f64::NAN).is_err());
        assert!(numerics::student_two_sided(1.0, 0.0).is_err());
    }
}
