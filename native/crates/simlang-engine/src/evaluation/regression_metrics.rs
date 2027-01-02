//! Bounded reductions for the ordered intercept/slope regression carrier.

use super::{Numeric, as_scalar, reduce, scalar};
use crate::frontend::Json;
use crate::realization::Value;

type MetricError = (&'static str, String);
type Moments<const N: usize> = ([f64; N], Option<[[f64; N]; N]>);

pub(super) const AXES: [&str; 2] = ["intercept", "slope"];

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Estimator {
    Bias,
    Mse,
    Rmse,
    PairedBias,
}

impl Estimator {
    pub(super) fn parse(name: &str) -> Option<Self> {
        match name {
            "bias" => Some(Self::Bias),
            "mse" => Some(Self::Mse),
            "rmse" => Some(Self::Rmse),
            "paired_difference" => Some(Self::PairedBias),
            _ => None,
        }
    }
}

fn mean(values: &[f64]) -> Result<f64, (&'static str, String)> {
    reduce("bias", values).map(|value| as_scalar(&value))
}

fn numeric(value: f64) -> Result<f64, (&'static str, String)> {
    scalar(value).map(|value| as_scalar(&value))
}

fn covariance_of_means<const N: usize>(
    contributions: &[[f64; N]],
    centres: &[f64; N],
) -> Result<[[f64; N]; N], (&'static str, String)> {
    let n = contributions.len();
    if n < 2 {
        return Err((
            "EVALUATION_MCSE_COHORT",
            "Monte Carlo uncertainty requires at least two original replications".to_owned(),
        ));
    }
    let mut covariance = [[0.0; N]; N];
    for row in 0..N {
        for column in row..N {
            let products = contributions
                .iter()
                .map(|point| {
                    numeric((point[row] - centres[row]) * (point[column] - centres[column]))
                })
                .collect::<Result<Vec<_>, _>>()?;
            let value = numeric(mean(&products)? / (n - 1) as f64)?;
            covariance[row][column] = value;
            covariance[column][row] = value;
        }
    }
    Ok(covariance)
}

fn moments<const N: usize>(values: &[[f64; N]], mcse: bool) -> Result<Moments<N>, MetricError> {
    let mut centres = [0.0; N];
    for (axis, centre) in centres.iter_mut().enumerate() {
        let coordinate = values.iter().map(|row| row[axis]).collect::<Vec<_>>();
        *centre = mean(&coordinate)?;
    }
    let covariance = if mcse {
        Some(covariance_of_means(values, &centres)?)
    } else {
        None
    };
    Ok((centres, covariance))
}

fn matrix<const N: usize>(values: [[f64; N]; N]) -> Json {
    Json::Array(
        values
            .iter()
            .map(|row| {
                Json::Array(
                    row.iter()
                        .map(|entry| Json::string(format!("{:016x}", entry.to_bits())))
                        .collect(),
                )
            })
            .collect(),
    )
}

fn labels(values: &[&str]) -> Json {
    Json::Array(values.iter().map(Json::string).collect())
}

fn uncertainty<const N: usize>(values: [[f64; N]; N], coordinates: &[&str]) -> Json {
    Json::object(vec![
        (
            "method",
            Json::string("sample_covariance_divided_by_replication_count"),
        ),
        ("coordinates", labels(coordinates)),
        ("covariance_of_mean_bits", matrix(values)),
    ])
}

pub(super) struct Reduction {
    pub(super) value: Json,
    pub(super) uncertainty: Json,
    pub(super) risk: Json,
}

fn reduced(
    values: [f64; 2],
    cov: Option<[[f64; 2]; 2]>,
) -> Result<Reduction, (&'static str, String)> {
    let (result, mcse) = cov.map_or((values, Json::Null), |c| {
        ([c[0][0].sqrt(), c[1][1].sqrt()], uncertainty(c, &AXES))
    });
    Ok(Reduction {
        value: Json::object(vec![
            ("kind", Json::string("ordered_regression_vector")),
            ("coordinates", labels(&AXES)),
            (
                "value_bits",
                Json::Array(
                    result
                        .iter()
                        .map(|x| Json::string(format!("{:016x}", x.to_bits())))
                        .collect(),
                ),
            ),
        ]),
        uncertainty: mcse,
        risk: Json::Null,
    })
}

pub(super) fn failure_rate(values: &[f64]) -> Numeric {
    mean(values).and_then(scalar)
}

/// Cohorts contain only authenticated, fixed, unit-aligned contributions.
/// The caller selects applicability and verifies the logical pairing.
pub(super) fn calculate(
    estimator: Estimator,
    values: &[[f64; 2]],
    paired: Option<&[[f64; 2]]>,
    mcse: bool,
) -> Result<Reduction, (&'static str, String)> {
    match estimator {
        Estimator::Bias => {
            let (centre, covariance) = moments(values, mcse)?;
            reduced(centre, covariance)
        }
        Estimator::PairedBias => {
            let other = paired
                .filter(|other| other.len() == values.len())
                .ok_or_else(|| {
                    (
                        "EVALUATION_PAIRED_COHORT",
                        "complete aligned bias contributions required".to_owned(),
                    )
                })?;
            let differences = values
                .iter()
                .zip(other)
                .map(|(l, r)| Ok([numeric(l[0] - r[0])?, numeric(l[1] - r[1])?]))
                .collect::<Result<Vec<_>, _>>()?;
            let (centre, covariance) = moments(&differences, mcse)?;
            reduced(centre, covariance)
        }
        Estimator::Mse => {
            let products = values
                .iter()
                .map(|&[a, b]| Ok([numeric(a * a)?, numeric(a * b)?, numeric(b * b)?]))
                .collect::<Result<Vec<_>, _>>()?;
            let (centre, covariance) = moments(&products, mcse)?;
            let (values, mcse) = covariance.map_or((centre, Json::Null), |c| {
                (
                    [c[0][0].sqrt(), c[1][1].sqrt(), c[2][2].sqrt()],
                    uncertainty(c, &["11", "12", "22"]),
                )
            });
            let [a, b, c] = values;
            Ok(Reduction {
                value: Json::object(vec![
                    ("kind", Json::string("ordered_regression_symmetric_matrix")),
                    ("coordinates", labels(&AXES)),
                    ("value_bits", matrix([[a, b], [b, c]])),
                ]),
                uncertainty: mcse,
                risk: Json::Null,
            })
        }
        Estimator::Rmse => {
            let risks = values
                .iter()
                .map(|&[a, b]| Ok([numeric(numeric(a * a)? + numeric(b * b)?)?]))
                .collect::<Result<Vec<_>, _>>()?;
            let ([risk], covariance) = moments(&risks, mcse)?;
            let root = risk.sqrt();
            let mut uncertainty = Json::Null;
            let value = if let Some([[variance]]) = covariance {
                if root <= 0.0 {
                    return Err((
                        "EVALUATION_MCSE_IRREGULAR_RMSE",
                        "root of the quadratic risk requires a strictly positive plug-in estimate"
                            .to_owned(),
                    ));
                }
                uncertainty = Json::object(vec![
                    (
                        "method",
                        Json::string("delta_method_square_root_of_quadratic_risk"),
                    ),
                    (
                        "quadratic_risk_mc_variance_bits",
                        Json::string(format!("{:016x}", variance.to_bits())),
                    ),
                ]);
                numeric(variance.sqrt() / (2.0 * root))?
            } else {
                root
            };
            Ok(Reduction {
                value: Value::Rounded(value).json(),
                uncertainty,
                risk: Value::Rounded(risk).json(),
            })
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{Estimator, as_scalar, calculate, failure_rate};
    #[test]
    fn paired_difference_uses_variation_of_unit_aligned_differences() {
        let left = [[1.0, 2.0], [3.0, 4.0], [5.0, 6.0], [7.0, 8.0]];
        let right = [[0.0, 1.0], [2.0, 3.0], [4.0, 5.0], [6.0, 7.0]];
        let result = calculate(Estimator::PairedBias, &left, Some(&right), true).unwrap();
        assert_eq!(
            result.value.get("value_bits").unwrap().render(),
            r#"["0000000000000000","0000000000000000"]"#
        );
    }
    #[test]
    fn incomplete_poisson_support_preserves_available_restricted_sibling() {
        use crate::regression::{Family, FitRefusal, Model, SuppliedRows};
        let x = std::array::from_fn::<_, 20, _>(|i| if i < 10 { -1.0 } else { 1.0 });
        let y = std::array::from_fn::<_, 20, _>(|i| if i < 10 { 0.0 } else { 2.0 });
        let operands = SuppliedRows::new(&x, &y);
        assert_eq!(
            operands.fit(Family::PoissonLog, Model::Full).unwrap_err(),
            FitRefusal::NonexistentFinitePoissonMle,
        );
        let restricted = operands
            .fit(Family::PoissonLog, Model::InterceptOnly)
            .unwrap();
        assert_eq!(
            restricted.coefficients()[1],
            crate::regression::Coefficient::StructurallyFixedZero,
        );
        assert_eq!(as_scalar(&failure_rate(&[1.0, 0.0]).unwrap()), 0.5);
        assert_eq!(as_scalar(&failure_rate(&[0.0, 0.0]).unwrap()), 0.0);
    }

    #[test]
    fn zero_quadratic_risk_withholds_root_delta_method() {
        let result = calculate(Estimator::Rmse, &[[0.0; 2]; 4], None, true);
        assert_eq!(result.err().unwrap().0, "EVALUATION_MCSE_IRREGULAR_RMSE");
    }
}
