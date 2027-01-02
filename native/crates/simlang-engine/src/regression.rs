//! Numerical candidates on supplied ordered A3/A4 operands. The fitted
//! carriers do not grant observation authority, scientific admission or
//! execution outside this numerical library.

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
        if self.model != Model::Full
            || (procedure == IntervalProcedure::Student95
                && self.family != Family::GaussianIdentity)
        {
            return Err(InferenceRefusal::InapplicableModel);
        }
        let Coefficient::Estimated {
            value,
            standard_error: Some(se),
        } = self.coefficients[1]
        else {
            return Err(InferenceRefusal::UnavailableStandardError);
        };
        let critical = match procedure {
            IntervalProcedure::Student95 => {
                numerics::student_t_quantile(self.residual_df as f64, 0.975)
                    .map_err(|_| InferenceRefusal::UnresolvedNumerics)?
            }
            IntervalProcedure::Wald95 => 1.959_963_984_540_054,
        };
        let halfwidth = se * critical;
        let endpoints = [value - halfwidth, value + halfwidth];
        if !endpoints.iter().all(|v| v.is_finite()) || endpoints[0] >= endpoints[1] {
            return Err(InferenceRefusal::UnresolvedNumerics);
        }
        Ok(endpoints)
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
    let [left, right] = full.totals.ok_or(InferenceRefusal::UnresolvedNumerics)?;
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
