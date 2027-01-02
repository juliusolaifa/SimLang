//! Source syntax and typed evidence for the adopted unweighted regression model.

use crate::frontend::Json;
use crate::regression::{Coefficient, Family, FitDisposition, FitRefusal, Model, SuppliedRows};

pub(crate) const DOMAIN: &str = "RegisteredRegressionFit";
pub(crate) const STANDARD_ERRORS_DOMAIN: &str = "RegisteredRegressionStandardErrors";
pub(crate) const PROFILE: &str = "native-balanced-regression-r1";

fn attribute<'a>(value: &'a Json, name: &str) -> &'a str {
    value.get(name).and_then(Json::as_str).unwrap_or("")
}

fn ungroup(mut node: &Json) -> &Json {
    while attribute(node, "tag") == "group" {
        node = node.get("expression").unwrap_or(&Json::Null);
    }
    node
}

fn args<'a, const N: usize>(node: &'a Json, names: [&str; N]) -> Option<[&'a Json; N]> {
    let mut binding = [None; N];
    let mut position = 0;
    for item in ungroup(node).get("arguments")?.as_array()? {
        let index = if let Some(name) = item.get("name")?.as_str() {
            names.iter().position(|candidate| *candidate == name)?
        } else {
            let i = position;
            position += 1;
            i
        };
        let slot = binding.get_mut(index)?;
        if slot.is_some() {
            return None;
        }
        *slot = Some(ungroup(item.get("expression")?));
    }
    if binding.iter().any(Option::is_none) {
        return None;
    }
    Some(binding.map(Option::unwrap))
}

fn direct_call(node: &Json, name: &str) -> bool {
    ungroup(node).get("callee").is_some_and(|callee| {
        attribute(callee, "tag") == "name" && attribute(callee, "name") == name
    })
}

fn identifier(node: &Json) -> Option<&str> {
    (attribute(node, "tag") == "name").then(|| attribute(node, "name"))
}

pub(crate) fn is_fit(node: &Json) -> bool {
    ungroup(node).get("callee").is_some_and(|callee| {
        attribute(callee, "tag") == "qualified"
            && attribute(callee, "namespace") == "stats"
            && attribute(callee, "name") == "regression"
    })
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct FitCall<'a> {
    pub(crate) model: Model,
    pub(crate) family_formal: &'a str,
    pub(crate) predictor_formal: &'a str,
    pub(crate) response_formal: &'a str,
}

impl<'a> FitCall<'a> {
    pub(crate) fn parse(node: &'a Json) -> Option<Self> {
        if !is_fit(node) {
            return None;
        }
        let [formula, data, family] = args(node, ["formula", "data", "model"])?;
        if !direct_call(formula, "RFormula") || !direct_call(data, "data") {
            return None;
        }
        let [spec] = args(formula, ["text"])?;
        if attribute(spec, "tag") != "string" {
            return None;
        }
        let model = match attribute(spec, "value") {
            "y ~ x" => Model::Full,
            "y ~ 1" => Model::InterceptOnly,
            _ => return None,
        };
        let [x, y] = args(data, ["x", "y"])?;
        Some(Self {
            model,
            family_formal: identifier(family)?,
            predictor_formal: identifier(x)?,
            response_formal: identifier(y)?,
        })
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Projection {
    Estimate,
    StandardError,
    ResidualDf,
    Coefficients,
    ModelStandardErrors,
}

pub(crate) fn projection_name(callee: &str) -> Option<Projection> {
    match callee {
        "coefficient_coordinate" => Some(Projection::Estimate),
        "standard_error_coordinate" => Some(Projection::StandardError),
        "residual_degrees_of_freedom" => Some(Projection::ResidualDf),
        "coefficients" => Some(Projection::Coefficients),
        "model_standard_errors" => Some(Projection::ModelStandardErrors),
        _ => None,
    }
}

pub(crate) fn parse_projection(node: &Json, op: Projection) -> Option<(&str, usize)> {
    if matches!(
        op,
        Projection::ResidualDf | Projection::Coefficients | Projection::ModelStandardErrors
    ) {
        let [fit] = args(node, ["fit"])?;
        return Some((identifier(fit)?, 0));
    }
    let [fit, coordinate] = args(node, ["fit", "coordinate"])?;
    if attribute(coordinate, "tag") != "string" {
        return None;
    }
    let axis = match attribute(coordinate, "value") {
        "intercept" => 0,
        "slope" => 1,
        _ => return None,
    };
    Some((identifier(fit)?, axis))
}

pub(crate) fn family(code: u64) -> Option<Family> {
    match code {
        1 => Some(Family::GaussianIdentity),
        2 => Some(Family::PoissonLog),
        _ => None,
    }
}

fn model_name(model: Model) -> &'static str {
    match model {
        Model::Full => "full",
        Model::InterceptOnly => "intercept_only",
    }
}

fn family_name(family: Family) -> &'static str {
    match family {
        Family::GaussianIdentity => "gaussian_identity",
        Family::PoissonLog => "poisson_log",
    }
}

fn rank(model: Model) -> usize {
    match model {
        Model::Full => 2,
        Model::InterceptOnly => 1,
    }
}

const AXES: [&str; 2] = ["intercept", "slope"];

pub(crate) fn refusal_code(reason: FitRefusal) -> &'static str {
    match reason {
        FitRefusal::InvalidObservedCarrier => "FIT_INVALID_OBSERVED_CARRIER",
        FitRefusal::InvalidPoissonResponse => "FIT_INVALID_POISSON_RESPONSE",
        FitRefusal::RankDeficientDesign => "FIT_RANK_DEFICIENT_DESIGN",
        FitRefusal::NonexistentFinitePoissonMle => "FIT_NO_FINITE_POISSON_MLE",
        FitRefusal::UnsupportedBalancedProfile => "FIT_UNSUPPORTED_BALANCED_PROFILE",
        FitRefusal::PoissonCountOutsideNumericalDomain => "FIT_POISSON_COUNT_NUMERICAL_DOMAIN",
        FitRefusal::UnresolvedCoefficient => "FIT_UNRESOLVED_COEFFICIENT",
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum CoordinateStandardError {
    Estimated(Option<f64>),
    Fixed,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct CoefficientStandardErrors(pub(crate) [CoordinateStandardError; 2]);

impl CoefficientStandardErrors {
    pub(crate) fn from_coefficients(coefficients: [Coefficient; 2]) -> Self {
        Self(coefficients.map(|term| match term {
            Coefficient::Estimated { standard_error, .. } => {
                CoordinateStandardError::Estimated(standard_error)
            }
            Coefficient::StructurallyFixedZero => CoordinateStandardError::Fixed,
        }))
    }

    pub(crate) fn json(self) -> Json {
        Json::object(vec![
            (
                "kind",
                Json::string("registered_coefficient_standard_errors"),
            ),
            (
                "coordinates",
                Json::Array(
                    AXES.into_iter()
                        .zip(self.0)
                        .map(|(axis, coordinate)| {
                            let (estimated, bits) = match coordinate {
                                CoordinateStandardError::Estimated(value) => (
                                    true,
                                    value.map_or(Json::Null, |se| {
                                        Json::string(format!("{:016x}", se.to_bits()))
                                    }),
                                ),
                                CoordinateStandardError::Fixed => (false, Json::Null),
                            };
                            Json::object(vec![
                                ("coordinate", Json::string(axis)),
                                ("estimated", Json::Bool(estimated)),
                                ("se_bits", bits),
                            ])
                        })
                        .collect(),
                ),
            ),
        ])
    }

    pub(crate) fn decode(value: &Json) -> Option<Self> {
        let [intercept, slope] = value.get("coordinates")?.as_array()? else {
            return None;
        };
        let read = |name, coordinate: &Json| {
            if attribute(coordinate, "coordinate") != name {
                return None;
            }
            match (coordinate.get("estimated")?, coordinate.get("se_bits")?) {
                (Json::Bool(false), Json::Null) if name == "slope" => {
                    Some(CoordinateStandardError::Fixed)
                }
                (Json::Bool(true), Json::Null) => Some(CoordinateStandardError::Estimated(None)),
                (Json::Bool(true), bits) => crate::recovery::decode_binary64(bits)
                    .filter(|se| se.is_finite() && *se > 0.0)
                    .map(|se| CoordinateStandardError::Estimated(Some(se))),
                _ => None,
            }
        };
        let carrier = Self([read("intercept", intercept)?, read("slope", slope)?]);
        (carrier.json() == *value).then_some(carrier)
    }
}

const REFUSALS: [FitRefusal; 7] = [
    FitRefusal::InvalidObservedCarrier,
    FitRefusal::InvalidPoissonResponse,
    FitRefusal::RankDeficientDesign,
    FitRefusal::NonexistentFinitePoissonMle,
    FitRefusal::UnsupportedBalancedProfile,
    FitRefusal::PoissonCountOutsideNumericalDomain,
    FitRefusal::UnresolvedCoefficient,
];

#[derive(Debug, Clone)]
pub(crate) struct FitValue {
    pub(crate) family: Family,
    pub(crate) model: Model,
    pub(crate) rows: usize,
    pub(crate) result: Result<[Coefficient; 2], FitRefusal>,
}

impl FitValue {
    pub(crate) fn compute(family: Family, model: Model, x: &[f64], y: &[f64]) -> Self {
        let rows = SuppliedRows::new(x, y);
        let result = rows.fit(family, model).map(|fit| *fit.coefficients());
        Self {
            family,
            model,
            rows: x.len(),
            result,
        }
    }

    pub(crate) fn residual_df(&self) -> Option<usize> {
        self.result
            .as_ref()
            .ok()
            .map(|_| self.rows - rank(self.model))
    }

    pub(crate) fn json(&self) -> Json {
        let (status, reason, coefficients) = match &self.result {
            Ok(terms) => (
                "Available",
                Json::Null,
                Json::Array(
                    AXES.into_iter()
                        .zip(terms)
                        .map(|(name, term)| {
                            let (estimated, bits, se) = match term {
                                Coefficient::Estimated {
                                    value,
                                    standard_error,
                                } => (
                                    true,
                                    Json::string(format!("{:016x}", value.to_bits())),
                                    standard_error.map_or(Json::Null, |x| {
                                        Json::string(format!("{:016x}", x.to_bits()))
                                    }),
                                ),
                                Coefficient::StructurallyFixedZero => {
                                    (false, Json::string("0000000000000000"), Json::Null)
                                }
                            };
                            Json::object(vec![
                                ("coordinate", Json::string(name)),
                                ("estimated", Json::Bool(estimated)),
                                ("bits", bits),
                                ("se_bits", se),
                            ])
                        })
                        .collect(),
                ),
            ),
            Err(reason) => (
                match reason.disposition() {
                    FitDisposition::Invalid => "Invalid",
                    FitDisposition::TerminalScientificFailure => "TerminalScientificFailure",
                    FitDisposition::Unresolved => "Unresolved",
                },
                Json::string(refusal_code(*reason)),
                Json::Null,
            ),
        };
        Json::object(vec![
            ("kind", Json::string("registered_regression_fit")),
            ("profile", Json::string(PROFILE)),
            ("family", Json::string(family_name(self.family))),
            ("model", Json::string(model_name(self.model))),
            ("rows", Json::number(self.rows)),
            ("status", Json::string(status)),
            ("reason", reason),
            (
                "model_rank",
                self.residual_df()
                    .map_or(Json::Null, |_| Json::number(rank(self.model))),
            ),
            (
                "residual_df",
                self.residual_df().map_or(Json::Null, Json::number),
            ),
            ("coefficients", coefficients),
        ])
    }

    pub(crate) fn decode(json: &Json) -> Option<Self> {
        let family = match attribute(json, "family") {
            "gaussian_identity" => Family::GaussianIdentity,
            "poisson_log" => Family::PoissonLog,
            _ => return None,
        };
        let model = match attribute(json, "model") {
            "full" => Model::Full,
            "intercept_only" => Model::InterceptOnly,
            _ => return None,
        };
        let rows = json.get("rows")?.as_number()?;
        if !matches!(rows, 20 | 40) {
            return None;
        }
        let result = if attribute(json, "status") == "Available" {
            let [a, b] = json.get("coefficients")?.as_array()? else {
                return None;
            };
            let read = |value: &Json, is_fixed: bool| {
                let coefficient = crate::recovery::decode_binary64(value.get("bits")?)?;
                if is_fixed {
                    return (coefficient.to_bits() == 0 && value.get("se_bits")? == &Json::Null)
                        .then_some(Coefficient::StructurallyFixedZero);
                }
                let standard_error = match value.get("se_bits")? {
                    Json::Null => None,
                    encoded => Some(crate::recovery::decode_binary64(encoded)?),
                };
                if standard_error.is_some_and(|se| se <= 0.0) {
                    return None;
                }
                Some(Coefficient::Estimated {
                    value: coefficient,
                    standard_error,
                })
            };
            Ok([read(a, false)?, read(b, model == Model::InterceptOnly)?])
        } else {
            Err(REFUSALS
                .into_iter()
                .find(|reason| refusal_code(*reason) == attribute(json, "reason"))?)
        };
        let value = Self {
            family,
            model,
            rows,
            result,
        };
        (value.json() == *json).then_some(value)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn typed_fit_preserves_structural_zero_and_bounded_failure_classes() {
        let x = crate::ordered_rows::predictor(20);
        let y = [2.0; 20];
        let restricted = FitValue::compute(Family::PoissonLog, Model::InterceptOnly, &x, &y);
        assert_eq!(restricted.residual_df(), Some(19));
        assert_eq!(
            restricted.result.unwrap()[1],
            Coefficient::StructurallyFixedZero
        );
        assert!(FitValue::decode(&restricted.json()).is_some());
        let mut y = y;
        y[..10].fill(0.0);
        let full = FitValue::compute(Family::PoissonLog, Model::Full, &x, &y);
        assert_eq!(full.result, Err(FitRefusal::NonexistentFinitePoissonMle));
        assert_eq!(
            attribute(&full.json(), "status"),
            "TerminalScientificFailure"
        );
        assert!(FitValue::decode(&full.json()).is_some());
        let bad = FitValue::compute(Family::PoissonLog, Model::Full, &x, &[0.25; 20]);
        assert_eq!(attribute(&bad.json(), "status"), "Invalid");
        let oversized = FitValue::compute(Family::PoissonLog, Model::Full, &x, &[4100.0; 20]);
        assert_eq!(attribute(&oversized.json(), "status"), "Unresolved");
    }
}
