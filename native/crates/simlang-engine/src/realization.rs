//! Source-bound, bounded numerical qualification realization.
//!
//! This service evaluates candidates for deterministic conformance evidence. It
//! is not a production executor: no durable BEGIN, readiness, scientific
//! admission, result commitment, metrics or store is constructed here. The only
//! plan input is an opaque document returned by the in-process source checker.

use crate::checked::VerifiedDocument;
use crate::exact::Exact;
use crate::frontend::Json;
use crate::identity::{self, CanonicalValue};
use crate::numerics;
use crate::registered_fit::{self, FitCall, FitValue, Projection};
use crate::regression::{Coefficient, IntervalProcedure, slope_with_se, slope95_endpoints};
use crate::rng;
use std::collections::BTreeMap;

pub const PROFILE_ID: &str = "source-bound-normal-candidate-qualification-v1";
pub const CONVERSION_PROFILE: &str = "i128-rational-binary64-nearest-even-v1";
pub const ARITHMETIC_PROFILE: &str = "exact-or-ordered-binary64-scalar-v1";
pub const MAX_QUALIFICATION_UNITS: usize = 64;
pub const MAX_QUALIFICATION_SCALARS: usize = 8192;
pub const MAX_QUALIFICATION_METHODS: usize = 256;
pub const MAX_QUALIFICATION_PORTS: usize = 1024;
pub const MAX_QUALIFICATION_EXPRESSIONS: usize = 65_536;
pub const MAX_RECEIPT_BYTES: usize = 16 * 1024 * 1024;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RealizationError {
    pub code: &'static str,
    pub message: String,
}
impl RealizationError {
    fn new(code: &'static str, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
        }
    }
    pub fn to_json(&self) -> String {
        Json::object(vec![
            ("status", Json::string("Refused")),
            ("stage", Json::string("qualification_realization")),
            ("code", Json::string(self.code)),
            ("message", Json::string(&self.message)),
            ("runtime_ready", Json::Bool(false)),
            ("dispatch_authorized", Json::Bool(false)),
            ("scientific_admission", Json::Bool(false)),
            ("store_accessed", Json::Bool(false)),
        ])
        .render()
    }
}
impl std::fmt::Display for RealizationError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}
impl std::error::Error for RealizationError {}
impl From<rng::RngError> for RealizationError {
    fn from(e: rng::RngError) -> Self {
        Self::new(e.code, e.message)
    }
}
impl From<numerics::NumericError> for RealizationError {
    fn from(e: numerics::NumericError) -> Self {
        Self::new(e.code, e.message)
    }
}
impl From<crate::exact::ExactError> for RealizationError {
    fn from(e: crate::exact::ExactError) -> Self {
        Self::new(e.code, e.message)
    }
}
type Result<T> = std::result::Result<T, RealizationError>;
fn require(ok: bool, code: &'static str, message: &str) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(RealizationError::new(code, message))
    }
}
fn field<'a>(v: &'a Json, key: &str) -> Result<&'a Json> {
    v.get(key).ok_or_else(|| {
        RealizationError::new(
            "REALIZATION_BINDING",
            format!("missing checked field {key}"),
        )
    })
}
fn text<'a>(v: &'a Json, key: &str) -> Result<&'a str> {
    field(v, key)?.as_str().ok_or_else(|| {
        RealizationError::new(
            "REALIZATION_BINDING",
            format!("checked field {key} is not text"),
        )
    })
}
fn list<'a>(v: &'a Json, key: &str) -> Result<&'a [Json]> {
    field(v, key)?.as_array().ok_or_else(|| {
        RealizationError::new(
            "REALIZATION_BINDING",
            format!("checked field {key} is not a list"),
        )
    })
}
fn count(v: &Json, key: &str) -> Result<usize> {
    field(v, key)?.as_number().ok_or_else(|| {
        RealizationError::new(
            "REALIZATION_BINDING",
            format!("checked field {key} is not a count"),
        )
    })
}
fn key(role: &str, parts: &[&str]) -> String {
    std::iter::once(role)
        .chain(parts.iter().copied())
        .map(|s| format!("{}:{s}", s.len()))
        .collect::<Vec<_>>()
        .join("|")
}
fn canonical(v: &Json) -> CanonicalValue {
    match v {
        Json::Null => CanonicalValue::Null,
        Json::Bool(v) => CanonicalValue::Boolean(*v),
        Json::Number(v) => CanonicalValue::Integer(*v as i128),
        Json::String(v) => CanonicalValue::Text(v.clone()),
        Json::Array(v) => CanonicalValue::List(v.iter().map(canonical).collect()),
        Json::Object(v) | Json::Node { fields: v, .. } => {
            CanonicalValue::Record(v.iter().map(|(k, v)| (k.clone(), canonical(v))).collect())
        }
    }
}
fn identify(domain: &str, v: &Json) -> Result<String> {
    identity::identify(domain, &canonical(v))
        .map(|x| x.sha256)
        .map_err(|e| RealizationError::new(e.code, e.message))
}
fn identified(domain: &str, mut fields: Vec<(&str, Json)>) -> Result<Json> {
    let id = identify(domain, &Json::object(fields.clone()))?;
    fields.push(("identity", Json::string(id)));
    Ok(Json::object(fields))
}
fn string_array<I: IntoIterator<Item = String>>(values: I) -> Json {
    Json::Array(values.into_iter().map(Json::string).collect())
}
fn word_array(values: &[u32]) -> Json {
    Json::Array(values.iter().map(|v| Json::number(*v as usize)).collect())
}
fn bits(value: f64) -> String {
    format!("{:016x}", value.to_bits())
}

// Continued-fraction comparison avoids cross-products outside the Exact envelope.
fn positive_ratio_cmp(mut a: u128, mut b: u128, mut c: u128, mut d: u128) -> std::cmp::Ordering {
    let mut reverse = false;
    loop {
        let order = (a / b).cmp(&(c / d));
        if order != std::cmp::Ordering::Equal {
            return if reverse { order.reverse() } else { order };
        }
        let (r, s) = (a % b, c % d);
        if r == 0 || s == 0 {
            let order = r.cmp(&s);
            return if reverse { order.reverse() } else { order };
        }
        (a, b, c, d) = (b, r, d, s);
        reverse = !reverse;
    }
}
pub(crate) fn exact_positive_range(value: &Exact, minimum: &Exact, maximum: &Exact) -> bool {
    value.is_nonnegative()
        && positive_ratio_cmp(
            value.numerator().unsigned_abs(),
            value.denominator() as u128,
            minimum.numerator().unsigned_abs(),
            minimum.denominator() as u128,
        ) != std::cmp::Ordering::Less
        && positive_ratio_cmp(
            value.numerator().unsigned_abs(),
            value.denominator() as u128,
            maximum.numerator().unsigned_abs(),
            maximum.denominator() as u128,
        ) != std::cmp::Ordering::Greater
}

/// Correct nearest, ties-to-even conversion for the complete bounded Exact
/// carrier. Its ratio lies in the normal binary64 range, so no subnormal or
/// overflow alternative is hidden. Integer remainders provide the midpoint test.
pub fn exact_to_binary64(value: &Exact) -> f64 {
    let a = value.numerator().unsigned_abs();
    if a == 0 {
        return 0.0;
    }
    let b = value.denominator() as u128;
    let mut exponent = (128 - a.leading_zeros()) as i32 - (128 - b.leading_zeros()) as i32;
    let below = if exponent >= 0 {
        a < (b << exponent)
    } else {
        (a << -exponent) < b
    };
    if below {
        exponent -= 1;
    }
    // The normalized denominator and numerator fit u128. At most one extra
    // numerator bit beyond the original symmetric i128 magnitude is required.
    let (n, d) = if exponent >= 0 {
        (a, b << exponent)
    } else {
        (a << -exponent, b)
    };
    let mut rem = n - d;
    let mut significand = 1_u64;
    for _ in 0..52 {
        rem *= 2;
        significand <<= 1;
        if rem >= d {
            significand += 1;
            rem -= d;
        }
    }
    // Compare 2*rem with d without overflowing even at the envelope boundary.
    let greater = rem > d - rem;
    let tie = rem == d - rem;
    if greater || (tie && significand & 1 == 1) {
        significand += 1;
    }
    if significand == 1_u64 << 53 {
        significand >>= 1;
        exponent += 1;
    }
    let sign = if value.numerator() < 0 {
        1_u64 << 63
    } else {
        0
    };
    let encoding = sign | (((exponent + 1023) as u64) << 52) | (significand - (1_u64 << 52));
    f64::from_bits(encoding)
}

#[derive(Clone, Debug)]
pub(crate) enum Value {
    Exact(Exact),
    Rounded(f64),
    Boolean(bool),
    Vector(Vec<f64>),
    StudentT(f64),
    ScalarLaw(crate::probability::ScalarLaw),
    Interval(f64, f64),
    RegressionFit(FitValue),
    RegressionStandardErrors(registered_fit::CoefficientStandardErrors),
}
impl Value {
    fn scalar(&self) -> Result<f64> {
        match self {
            Self::Exact(v) => Ok(exact_to_binary64(v)),
            Self::Rounded(v) => Ok(*v),
            _ => Err(RealizationError::new(
                "REALIZATION_CARRIER",
                "numeric scalar required",
            )),
        }
    }
    pub(crate) fn json(&self) -> Json {
        match self {
            Self::Exact(v) => Json::object(vec![
                ("kind", Json::string("scalar")),
                ("bits", Json::string(bits(exact_to_binary64(v)))),
                ("display", Json::string(exact_to_binary64(v).to_string())),
                ("exact", Json::string(v.canonical())),
                ("conversion_profile", Json::string(CONVERSION_PROFILE)),
            ]),
            Self::Rounded(v) => Json::object(vec![
                ("kind", Json::string("scalar")),
                ("bits", Json::string(bits(*v))),
                ("display", Json::string(v.to_string())),
                ("exact", Json::Null),
            ]),
            Self::Boolean(v) => Json::object(vec![
                ("kind", Json::string("boolean")),
                ("value", Json::Bool(*v)),
            ]),
            Self::Vector(v) => Json::object(vec![
                ("kind", Json::string("vector")),
                ("value_bits", string_array(v.iter().map(|x| bits(*x)))),
            ]),
            Self::ScalarLaw(law) => law.law_json(),
            Self::StudentT(v) => Json::object(vec![
                ("kind", Json::string("law")),
                ("name", Json::string("StudentT")),
                ("df_bits", Json::string(bits(*v))),
            ]),
            Self::RegressionFit(fit) => fit.json(),
            Self::RegressionStandardErrors(errors) => errors.json(),
            Self::Interval(a, b) => Json::object(vec![
                ("kind", Json::string("interval")),
                ("lower_bits", Json::string(bits(*a))),
                ("upper_bits", Json::string(bits(*b))),
                ("closed", Json::Bool(true)),
            ]),
        }
    }
}
fn scalar(v: f64) -> Result<Value> {
    Ok(Value::Rounded(numerics::checked_finite(v)?))
}
fn ungroup(mut v: &Json) -> Result<&Json> {
    while text(v, "tag")? == "group" {
        v = field(v, "expression")?;
    }
    Ok(v)
}
fn arguments<'a>(node: &'a Json, names: &[&str]) -> Result<Vec<&'a Json>> {
    let mut bound = vec![None; names.len()];
    let mut next = 0;
    for arg in list(node, "arguments")? {
        let position = if let Some(name) = field(arg, "name")?.as_str() {
            names.iter().position(|p| *p == name).ok_or_else(|| {
                RealizationError::new("REALIZATION_ARGUMENT", "unknown named argument")
            })?
        } else {
            let p = next;
            next += 1;
            p
        };
        require(
            position < names.len() && bound[position].is_none(),
            "REALIZATION_ARGUMENT",
            "duplicate or excessive arguments",
        )?;
        bound[position] = Some(field(arg, "expression")?);
    }
    bound
        .into_iter()
        .map(|x| x.ok_or_else(|| RealizationError::new("REALIZATION_ARGUMENT", "missing argument")))
        .collect()
}
fn nonzero_result(value: f64, proved_nonzero: bool) -> Result<f64> {
    let value = numerics::checked_finite(value)?;
    require(
        !proved_nonzero || value != 0.0,
        "NONZERO_UNDERFLOW",
        "proved-nonzero represented operation rounded to zero",
    )?;
    Ok(value)
}

fn numeric_binary(op: &str, a: Value, b: Value) -> Result<Value> {
    if let (Value::Exact(a), Value::Exact(b)) = (&a, &b) {
        let result = match op {
            "+" => a.checked_add(b),
            "-" => a.checked_sub(b),
            "*" => a.checked_mul(b),
            "/" => a.checked_div(b),
            "^" => {
                require(
                    b.is_integer() && (-32..=32).contains(&b.numerator()),
                    "REALIZATION_POWER",
                    "exact integer exponent in [-32,32] required",
                )?;
                a.powi(b.numerator() as i32)
            }
            _ => {
                return Err(RealizationError::new(
                    "REALIZATION_OPERATION_PROFILE",
                    "unsupported arithmetic",
                ));
            }
        }?;
        return Ok(Value::Exact(result));
    }
    let x = a.scalar()?;
    let y = b.scalar()?;
    let value = match op {
        "+" => x + y,
        "-" => x - y,
        "*" => nonzero_result(x * y, x != 0.0 && y != 0.0)?,
        "/" => {
            require(y != 0.0, "ZERO_DIVISOR", "represented denominator is zero")?;
            nonzero_result(x / y, x != 0.0)?
        }
        "^" => {
            let Value::Exact(e) = b else {
                return Err(RealizationError::new(
                    "REALIZATION_POWER",
                    "exact exponent required",
                ));
            };
            require(
                e.is_integer() && (-32..=32).contains(&e.numerator()),
                "REALIZATION_POWER",
                "integer exponent outside profile",
            )?;
            let exponent = e.numerator() as i32;
            require(
                x != 0.0 || exponent > 0,
                "ZERO_POWER",
                "zero with nonpositive exponent",
            )?;
            // Explicit multiplication order, without pow/libm or fusion.
            let mut magnitude = exponent.unsigned_abs();
            let mut base = x;
            let mut out = 1.0;
            while magnitude > 0 {
                if magnitude & 1 == 1 {
                    out = nonzero_result(out * base, out != 0.0 && base != 0.0)?;
                }
                magnitude >>= 1;
                if magnitude > 0 {
                    base = nonzero_result(base * base, base != 0.0)?;
                }
            }
            if exponent < 0 {
                require(
                    out != 0.0,
                    "ZERO_DIVISOR",
                    "power underflow cannot supply reciprocal",
                )?;
                nonzero_result(1.0 / out, true)?
            } else {
                out
            }
        }
        _ => {
            return Err(RealizationError::new(
                "REALIZATION_OPERATION_PROFILE",
                "unsupported arithmetic",
            ));
        }
    };
    scalar(value)
}
fn eval_native_fit(node: &Json, env: &BTreeMap<String, Result<Value>>) -> Result<Value> {
    let call = FitCall::parse(node).ok_or_else(|| {
        RealizationError::new(
            "FIT_MODEL_PROFILE",
            "exact registered native formula and row arguments required",
        )
    })?;
    let operand = |formal: &str| {
        env.get(formal).cloned().ok_or_else(|| {
            RealizationError::new(
                "FIT_OBSERVATION_SCOPE",
                "authenticated model or observed operand is missing",
            )
        })?
    };
    let Value::Exact(family) = operand(call.family_formal)? else {
        return Err(RealizationError::new(
            "FIT_MODEL_PROFILE",
            "exact model family required",
        ));
    };
    let family = family
        .to_u64()
        .and_then(registered_fit::family)
        .ok_or_else(|| {
            RealizationError::new("FIT_MODEL_PROFILE", "unsupported regression family")
        })?;
    let (Value::Vector(x), Value::Vector(y)) = (
        operand(call.predictor_formal)?,
        operand(call.response_formal)?,
    ) else {
        return Err(RealizationError::new(
            "FIT_OBSERVATION_SCOPE",
            "two admitted ordered row vectors required",
        ));
    };
    Ok(Value::RegressionFit(FitValue::compute(
        family, call.model, &x, &y,
    )))
}

fn eval_fit_projection(
    node: &Json,
    op: Projection,
    env: &BTreeMap<String, Result<Value>>,
) -> Result<Value> {
    let (name, axis) = registered_fit::parse_projection(node, op).ok_or_else(|| {
        RealizationError::new("FIT_PROJECTION", "registered fit coordinate required")
    })?;
    let fit = env
        .get(name)
        .cloned()
        .ok_or_else(|| RealizationError::new("FIT_PROJECTION", "fit producer is missing"))??;
    let Value::RegressionFit(fit) = fit else {
        return Err(RealizationError::new(
            "FIT_PROJECTION",
            "authorized fit carrier required",
        ));
    };
    let terms = fit.result.map_err(|reason| {
        RealizationError::new(
            registered_fit::refusal_code(reason),
            "registered fitted estimates are unavailable",
        )
    })?;
    if op == Projection::ResidualDf {
        return Ok(Value::Exact(Exact::integer(
            fit.residual_df().expect("available fit") as i128,
        )?));
    }
    if op == Projection::Coefficients {
        return Ok(Value::Vector(
            terms
                .into_iter()
                .map(|term| match term {
                    Coefficient::Estimated { value, .. } => value,
                    Coefficient::StructurallyFixedZero => 0.0,
                })
                .collect(),
        ));
    }
    if op == Projection::ModelStandardErrors {
        return Ok(Value::RegressionStandardErrors(
            registered_fit::CoefficientStandardErrors::from_coefficients(terms),
        ));
    }
    match (op, terms[axis]) {
        (Projection::Estimate, Coefficient::Estimated { value, .. }) => scalar(value),
        (Projection::Estimate, Coefficient::StructurallyFixedZero) => {
            Ok(Value::Exact(Exact::integer(0)?))
        }
        (
            Projection::StandardError,
            Coefficient::Estimated {
                standard_error: Some(se),
                ..
            },
        ) => scalar(se),
        (
            Projection::StandardError,
            Coefficient::Estimated {
                standard_error: None,
                ..
            },
        ) => Err(RealizationError::new(
            "FIT_STANDARD_ERROR_UNAVAILABLE",
            "estimated coordinate has no eligible SE",
        )),
        (Projection::StandardError, Coefficient::StructurallyFixedZero) => {
            Err(RealizationError::new(
                "FIT_STRUCTURALLY_FIXED_COORDINATE",
                "fixed coordinate has no estimated SE",
            ))
        }
        (
            Projection::ResidualDf | Projection::Coefficients | Projection::ModelStandardErrors,
            _,
        ) => {
            unreachable!("whole-fit projections return before coordinate selection")
        }
    }
}

fn fit_interval_procedure(node: &Json) -> Result<IntervalProcedure> {
    match text(node, "procedure")? {
        "student" => Ok(IntervalProcedure::Student95),
        "wald" => Ok(IntervalProcedure::Wald95),
        _ => Err(RealizationError::new(
            "FIT_INFERENCE_PROFILE",
            "registered slope interval required",
        )),
    }
}

fn eval_fit_interval(node: &Json, env: &BTreeMap<String, Result<Value>>) -> Result<Value> {
    let procedure = fit_interval_procedure(node)?;
    let value = env.get(text(node, "fit")?).cloned().ok_or_else(|| {
        RealizationError::new("FIT_INFERENCE_PROFILE", "same committed fit required")
    })??;
    let Value::RegressionFit(fit) = value else {
        return Err(RealizationError::new(
            "FIT_INFERENCE_PROFILE",
            "typed fit required",
        ));
    };
    let coefficients = fit.result.map_err(|reason| {
        RealizationError::new(
            registered_fit::refusal_code(reason),
            "registered fitted estimates are unavailable",
        )
    })?;
    let unavailable = |_| {
        RealizationError::new(
            "FIT_INTERVAL_UNAVAILABLE",
            "registered fitted slope interval is unavailable",
        )
    };
    let (slope, se) =
        slope_with_se(fit.family, fit.model, coefficients[1], procedure).map_err(unavailable)?;
    let [lo, hi] = slope95_endpoints(
        slope,
        se,
        fit.residual_df().expect("available fit"),
        procedure,
    )
    .map_err(unavailable)?;
    Ok(Value::Interval(lo, hi))
}

fn fitted_value<'a>(
    node: &Json,
    key: &str,
    env: &'a BTreeMap<String, Result<Value>>,
) -> Result<&'a registered_fit::FitValue> {
    let error = || RealizationError::new("FIT_INFERENCE_PROFILE", "exact committed fit required");
    match env.get(text(node, key)?).ok_or_else(error)? {
        Ok(Value::RegressionFit(fit)) => {
            fit.result.as_ref().map_err(|reason| {
                RealizationError::new(
                    registered_fit::refusal_code(*reason),
                    "registered fitted estimates are unavailable",
                )
            })?;
            Ok(fit)
        }
        Ok(_) => Err(error()),
        Err(error) => Err(error.clone()),
    }
}

fn registered_likelihood_totals(
    node: &Json,
    env: &BTreeMap<String, Result<Value>>,
) -> Result<[u64; 2]> {
    use crate::regression::{Family, Model};
    let full = fitted_value(node, "full", env)?;
    let restricted = fitted_value(node, "restricted", env)?;
    let invalid = || {
        RealizationError::new(
            "FIT_LIKELIHOOD_ASSOCIATION",
            "distinct matched Poisson commitments and their original observed rows required",
        )
    };
    if full.family != Family::PoissonLog
        || restricted.family != Family::PoissonLog
        || full.model != Model::Full
        || restricted.model != Model::InterceptOnly
        || full.rows != restricted.rows
    {
        return Err(invalid());
    }
    let response = match env.get(text(node, "response")?).ok_or_else(invalid)? {
        Ok(Value::Vector(values)) if values.len() == full.rows => values,
        Ok(_) => return Err(invalid()),
        Err(error) => return Err(error.clone()),
    };
    if response
        .iter()
        .any(|v| !v.is_finite() || *v < 0.0 || *v > 4096.0 || v.fract() != 0.0)
    {
        return Err(invalid());
    }
    let (left, right) = response.split_at(response.len() / 2);
    let sum = |v: &[f64]| v.iter().map(|y| *y as u64).sum::<u64>();
    let totals = [sum(left), sum(right)];
    if totals.contains(&0) {
        return Err(invalid());
    }
    Ok(totals)
}

fn committed_scalar(node: &Json, key: &str, env: &BTreeMap<String, Result<Value>>) -> Result<f64> {
    let binding = text(node, key)?;
    env.get(binding)
        .ok_or_else(|| {
            RealizationError::new(
                "FIT_INFERENCE_PROFILE",
                "committed inferential dependency missing",
            )
        })?
        .as_ref()
        .map_err(Clone::clone)?
        .scalar()
}

fn eval_fit_probability(node: &Json, env: &BTreeMap<String, Result<Value>>) -> Result<Value> {
    use crate::regression::{Family, Model};
    let fit = fitted_value(node, "fit", env)?;
    let statistic = committed_scalar(node, "statistic", env)?;
    let probability = match text(node, "procedure")? {
        "wald" if fit.model == Model::Full => numerics::normal_two_sided(statistic)?,
        "student" if fit.model == Model::Full && fit.family == Family::GaussianIdentity => {
            numerics::student_two_sided(
                statistic,
                fit.residual_df().expect("available fit") as f64,
            )?
        }
        "poisson_likelihood_ratio"
            if fit.model == Model::Full && fit.family == Family::PoissonLog =>
        {
            if statistic == 0.0 {
                return Ok(Value::Exact(Exact::integer(1)?));
            }
            numerics::normal_two_sided(statistic.sqrt())?
        }
        _ => {
            return Err(RealizationError::new(
                "FIT_INFERENCE_PROFILE",
                "wrong supplying fit for procedure",
            ));
        }
    };
    scalar(probability)
}

fn eval_fit_decision(node: &Json, env: &BTreeMap<String, Result<Value>>) -> Result<Value> {
    let probability = committed_scalar(node, "probability", env)?;
    let represented = probability < 0.05;
    match text(node, "procedure")? {
        "wald" | "student" => Ok(Value::Boolean(represented)),
        "poisson_likelihood_ratio" => {
            let [left, right] = registered_likelihood_totals(node, env)?;
            let bounds = crate::likelihood_order::deviance_bounds(left, right);
            bounds
                .decision()
                .filter(|decision| *decision == represented)
                .map(Value::Boolean)
                .ok_or_else(|| {
                    RealizationError::new(
                        "FIT_LIKELIHOOD_ORDER_UNRESOLVED",
                        "certified likelihood order and represented probability must agree",
                    )
                })
        }
        _ => Err(RealizationError::new(
            "FIT_INFERENCE_PROFILE",
            "unregistered decision procedure",
        )),
    }
}

fn family_case(node: &Json) -> Result<(u64, bool)> {
    let required = count(node, "required_model")? as u64;
    let selected = match field(node, "selected")? {
        Json::Bool(value) => *value,
        _ => {
            return Err(RealizationError::new(
                "CONDITIONAL_PLAN",
                "missing checked family selection",
            ));
        }
    };
    require(
        crate::registered_fit::family(required).is_some()
            && !text(node, "selector")?.is_empty()
            && selected != matches!(field(node, "selected_expression")?, Json::Null),
        "CONDITIONAL_PLAN",
        "invalid checked family branch",
    )?;
    Ok((required, selected))
}

pub(crate) fn eval(node: &Json, env: &BTreeMap<String, Result<Value>>) -> Result<Value> {
    let node = ungroup(node)?;
    match text(node, "tag")? {
        "registered_fit_interval" => eval_fit_interval(node, env),
        "registered_wald_critical" => {
            inspect_inference_operation(node)?;
            scalar(crate::regression::WALD95_CRITICAL)
        }
        "registered_slope_probability" => eval_fit_probability(node, env),
        "registered_slope_decision" => eval_fit_decision(node, env),
        "registered_likelihood_ratio" => {
            let totals = registered_likelihood_totals(node, env)?;
            match crate::regression::poisson_likelihood_from_totals(totals).map_err(|_| {
                RealizationError::new(
                    "FIT_LIKELIHOOD_NUMERICS",
                    "registered deviance is unresolved",
                )
            })? {
                crate::regression::PoissonLikelihoodRatio::StructuralZero => {
                    Ok(Value::Exact(Exact::integer(0)?))
                }
                crate::regression::PoissonLikelihoodRatio::Positive(value) => scalar(value),
            }
        }
        "registered_family_case" => {
            let (required, selected) = family_case(node)?;
            let selector = env
                .get(text(node, "selector")?)
                .and_then(|value| value.as_ref().ok());
            require(
                selected
                    && matches!(selector, Some(Value::Exact(value)) if value.to_u64() == Some(required)),
                "CONDITIONAL_DISPATCH",
                "only the authorized selected family expression can dispatch",
            )?;
            eval(field(node, "selected_expression")?, env)
        }
        "number" => Ok(Value::Exact(Exact::parse(text(node, "value")?)?)),
        "boolean" => match field(node, "value")? {
            Json::Bool(b) => Ok(Value::Boolean(*b)),
            Json::String(s) if s == "true" || s == "false" => Ok(Value::Boolean(s == "true")),
            _ => Err(RealizationError::new(
                "REALIZATION_CARRIER",
                "Boolean payload differs",
            )),
        },
        "name" => env
            .get(text(node, "name")?)
            .cloned()
            .ok_or_else(|| RealizationError::new("REALIZATION_BINDING", "unbound method name"))?,
        "unary" => {
            let value = eval(field(node, "operand")?, env)?;
            match text(node, "operator")? {
                "+" => Ok(value),
                "-" => numeric_binary("-", Value::Exact(Exact::integer(0)?), value),
                _ => Err(RealizationError::new(
                    "REALIZATION_OPERATION_PROFILE",
                    "unsupported sign",
                )),
            }
        }
        "binary" => {
            let left = eval(field(node, "left")?, env)?;
            let right = eval(field(node, "right")?, env)?;
            numeric_binary(text(node, "operator")?, left, right)
        }
        "superscript_power" => {
            let left = eval(field(node, "base")?, env)?;
            numeric_binary(
                "^",
                left,
                Value::Exact(Exact::parse(text(node, "exponent")?)?),
            )
        }
        "call" => {
            if registered_fit::is_fit(node) {
                return eval_native_fit(node, env);
            }
            let name = text(ungroup(field(node, "callee")?)?, "name")?;
            if let Some(operation) = registered_fit::projection_name(name) {
                return eval_fit_projection(node, operation, env);
            }
            match name {
                "mean" | "sd" | "variance" => {
                    let args = arguments(node, &["x"])?;
                    let value = eval(args[0], env)?;
                    if let Value::ScalarLaw(law) = &value
                        && matches!(name, "mean" | "variance")
                    {
                        return scalar(if name == "mean" {
                            law.mean()
                        } else {
                            law.variance()
                        });
                    }
                    if name == "variance" {
                        return Err(RealizationError::new(
                            "LAW_QUERY_PROFILE",
                            "variance requires a registered scalar law descriptor",
                        ));
                    }
                    let Value::Vector(x) = value else {
                        return Err(RealizationError::new(
                            "REALIZATION_CARRIER",
                            "vector reduction required",
                        ));
                    };
                    if name == "mean" {
                        scalar(numerics::ordered_mean(&x)?)
                    } else {
                        scalar(numerics::sample_sd(&x, true)?)
                    }
                }
                "sqrt" => {
                    let args = arguments(node, &["x"])?;
                    let x = eval(args[0], env)?.scalar()?;
                    require(
                        x >= 0.0,
                        "SQRT_DOMAIN",
                        "square root requires nonnegative represented input",
                    )?;
                    scalar(x.sqrt())
                }
                "PointMass" | "Bernoulli" | "Binomial" | "Poisson" => {
                    let family =
                        crate::probability::Family::named(name).expect("registered scalar law");
                    let args = arguments(node, family.parameters())?;
                    let values = args
                        .into_iter()
                        .map(|arg| {
                            let Value::Exact(parameter) = eval(arg, env)? else {
                                return Err(RealizationError::new(
                                    "LAW_PARAMETER_TYPE",
                                    "an exact numeric scalar law parameter is required",
                                ));
                            };
                            Ok(parameter)
                        })
                        .collect::<Result<Vec<_>>>()?;
                    crate::probability::ScalarLaw::new(family, values).map(Value::ScalarLaw).map_err(|code| {
                        RealizationError::new(code, "parameter lies outside the registered exact or represented law domain")
                    })
                }
                "mass" | "cdf" => {
                    let args = arguments(node, &["D", "x"])?;
                    let (Value::ScalarLaw(law), Value::Exact(threshold)) =
                        (eval(args[0], env)?, eval(args[1], env)?)
                    else {
                        return Err(RealizationError::new(
                            "LAW_QUERY_PROFILE",
                            "a registered scalar law and an exact scalar threshold are required",
                        ));
                    };
                    scalar(
                        law.mass_or_cdf(&threshold, name == "mass")
                            .map_err(|code| {
                                RealizationError::new(
                                    code,
                                    "represented law probability is unresolved",
                                )
                            })?,
                    )
                }
                "StudentT" => {
                    let args = arguments(node, &["df"])?;
                    let df_value = eval(args[0], env)?;
                    if let Value::Exact(df) = &df_value {
                        require(
                            exact_positive_range(
                                df,
                                &Exact::parse("1/4")?,
                                &Exact::integer(10_000)?,
                            ),
                            "STUDENT_DF_PROFILE",
                            "exact StudentT df is outside [0.25,10000]",
                        )?;
                    }
                    let df = df_value.scalar()?;
                    require(
                        (0.25..=10_000.0).contains(&df),
                        "STUDENT_DF_PROFILE",
                        "StudentT df outside [0.25,10000]",
                    )?;
                    Ok(Value::StudentT(df))
                }
                "quantile" => {
                    let args = arguments(node, &["D", "p"])?;
                    let distribution = eval(args[0], env)?;
                    let p_value = eval(args[1], env)?;
                    if let Value::ScalarLaw(law) = &distribution {
                        let Value::Exact(p) = p_value else {
                            return Err(RealizationError::new(
                                "LAW_QUERY_PROFILE",
                                "an atom quantile requires an exact scalar probability",
                            ));
                        };
                        return scalar(law.quantile(&p).map_err(|code| {
                            RealizationError::new(
                                code,
                                "atom quantile requires a represented interior probability",
                            )
                        })?);
                    }
                    if let Value::Exact(p) = &p_value {
                        require(
                            exact_positive_range(
                                p,
                                &Exact::new(1, 1_i128 << 32)?,
                                &Exact::new((1_i128 << 32) - 1, 1_i128 << 32)?,
                            ),
                            "STUDENT_P_PROFILE",
                            "exact StudentT probability is outside the bounded numerical profile",
                        )?;
                    }
                    let p = p_value.scalar()?;
                    let Value::StudentT(df) = distribution else {
                        return Err(RealizationError::new(
                            "REALIZATION_OPERATION_PROFILE",
                            "StudentT quantile required",
                        ));
                    };
                    scalar(numerics::student_t_quantile(df, p)?)
                }
                "interval" => {
                    let args = arguments(node, &["a", "b"])?;
                    let a = eval(args[0], env)?.scalar()?;
                    let b = eval(args[1], env)?.scalar()?;
                    require(
                        a <= b,
                        "INTERVAL_ORDER",
                        "closed interval endpoints reversed",
                    )?;
                    Ok(Value::Interval(a, b))
                }
                _ => Err(RealizationError::new(
                    "REALIZATION_OPERATION_PROFILE",
                    format!("unsupported operation {name}"),
                )),
            }
        }
        _ => Err(RealizationError::new(
            "REALIZATION_OPERATION_PROFILE",
            "unsupported checked expression",
        )),
    }
}

fn inspect_inference_operation(node: &Json) -> Result<()> {
    let fail = || {
        RealizationError::new(
            "FIT_INFERENCE_PROFILE",
            "unregistered lowered inference operands",
        )
    };
    let named = |bindings: &[&str]| {
        bindings.iter().all(|key| {
            node.get(key)
                .and_then(Json::as_str)
                .is_some_and(|name| !name.is_empty())
        })
    };
    let matched_likelihood =
        || named(&["full", "restricted", "response"]) && node.get("full") != node.get("restricted");
    let supported = |keys: &[&str]| text(node, "procedure").is_ok_and(|name| keys.contains(&name));
    let valid = match text(node, "tag")? {
        "registered_wald_critical" => text(node, "probability")? == "39/40",
        "registered_likelihood_ratio" => matched_likelihood(),
        "registered_slope_probability" => {
            supported(&["wald", "student", "poisson_likelihood_ratio"])
                && named(&["fit", "statistic"])
        }
        "registered_slope_decision" => {
            named(&["probability"])
                && text(node, "alpha")? == "1/20"
                && (supported(&["wald", "student"])
                    || (supported(&["poisson_likelihood_ratio"]) && matched_likelihood()))
        }
        _ => false,
    };
    if valid { Ok(()) } else { Err(fail()) }
}

fn inspect_expression(node: &Json, budget: &mut usize) -> Result<()> {
    *budget = budget.checked_add(1).ok_or_else(|| {
        RealizationError::new("REALIZATION_RESOURCE_LIMIT", "expression budget overflow")
    })?;
    require(
        *budget <= MAX_QUALIFICATION_EXPRESSIONS,
        "REALIZATION_RESOURCE_LIMIT",
        "expression count exceeds candidate profile",
    )?;
    let node = ungroup(node)?;
    match text(node, "tag")? {
        "registered_family_case" => {
            if family_case(node)?.1 {
                inspect_expression(field(node, "selected_expression")?, budget)?;
            }
        }
        "registered_wald_critical"
        | "registered_slope_probability"
        | "registered_slope_decision"
        | "registered_likelihood_ratio" => inspect_inference_operation(node)?,
        "registered_fit_interval" => {
            fit_interval_procedure(node)?;
            require(
                !text(node, "fit")?.is_empty(),
                "FIT_INFERENCE_PROFILE",
                "lowered confidence set requires the exact fit binding",
            )?;
        }
        "number" => {
            Exact::parse(text(node, "value")?)?;
        }
        "boolean" | "name" => {}
        "unary" => inspect_expression(field(node, "operand")?, budget)?,
        "binary" => {
            inspect_expression(field(node, "left")?, budget)?;
            inspect_expression(field(node, "right")?, budget)?;
        }
        "superscript_power" => inspect_expression(field(node, "base")?, budget)?,
        "call" => {
            if registered_fit::is_fit(node) {
                return require(
                    FitCall::parse(node).is_some(),
                    "FIT_MODEL_PROFILE",
                    "unregistered native fit expression",
                );
            }
            let operation = text(ungroup(field(node, "callee")?)?, "name")?;
            if let Some(projection) = registered_fit::projection_name(operation) {
                return require(
                    registered_fit::parse_projection(node, projection).is_some(),
                    "FIT_PROJECTION",
                    "unregistered fit coordinate expression",
                );
            }
            require(
                matches!(
                    operation,
                    "mean"
                        | "sd"
                        | "sqrt"
                        | "StudentT"
                        | "quantile"
                        | "interval"
                        | "PointMass"
                        | "Bernoulli"
                        | "Binomial"
                        | "Poisson"
                        | "mass"
                        | "cdf"
                        | "variance"
                ),
                "REALIZATION_OPERATION_PROFILE",
                "operation is outside this candidate numerical profile",
            )?;
            for arg in list(node, "arguments")? {
                inspect_expression(field(arg, "expression")?, budget)?;
            }
        }
        _ => {
            return Err(RealizationError::new(
                "REALIZATION_OPERATION_PROFILE",
                "expression is outside this candidate numerical profile",
            ));
        }
    }
    Ok(())
}
pub(crate) fn validate_value(value: Value, ty: &Json) -> Result<Value> {
    let domain = text(ty, "domain")?;
    match &value {
        Value::Exact(x) => {
            let valid = match domain {
                "PositiveInteger" => x.is_integer() && x.is_positive(),
                "Natural" => x.is_integer() && x.is_nonnegative(),
                "Integer" => x.is_integer(),
                "PositiveReal" => x.is_positive(),
                "NonnegativeReal" => x.is_nonnegative(),
                "Probability" => exact_positive_range(x, &Exact::integer(0)?, &Exact::integer(1)?),
                "Real" | "Rational" => true,
                _ => false,
            };
            require(
                valid,
                "REALIZATION_DOMAIN",
                "exact result violates checked carrier domain",
            )?;
        }
        Value::Rounded(_) => {
            let x = value.scalar()?;
            numerics::checked_finite(x)?;
            let valid = match domain {
                "PositiveInteger" => x > 0.0 && x.fract() == 0.0,
                "Natural" => x >= 0.0 && x.fract() == 0.0,
                "Integer" => x.fract() == 0.0,
                "PositiveReal" => x > 0.0,
                "NonnegativeReal" => x >= 0.0,
                "Probability" => (0.0..=1.0).contains(&x),
                "Real" | "Rational" => true,
                _ => false,
            };
            require(
                valid,
                "REALIZATION_DOMAIN",
                "represented result violates checked carrier domain",
            )?;
        }
        Value::Boolean(_) => require(
            domain == "Boolean",
            "REALIZATION_CARRIER",
            "Boolean has wrong carrier",
        )?,
        Value::Interval(_, _) => require(
            domain == "Interval",
            "REALIZATION_CARRIER",
            "interval has wrong carrier",
        )?,
        Value::Vector(x) => {
            let shape = list(ty, "shape")?;
            require(
                shape.len() == 1 && shape[0].as_number() == Some(x.len()),
                "REALIZATION_SHAPE",
                "observed vector shape differs",
            )?;
            for v in x {
                numerics::checked_finite(*v)?;
            }
        }
        Value::RegressionStandardErrors(_) => require(
            domain == registered_fit::STANDARD_ERRORS_DOMAIN
                && list(ty, "shape")? == [Json::number(2)],
            "FIT_STANDARD_ERROR_CARRIER",
            "ordered regression standard errors require exactly two coordinate positions",
        )?,
        Value::RegressionFit(_) => require(
            domain == registered_fit::DOMAIN,
            "FIT_CARRIER",
            "registered fit has the wrong carrier",
        )?,
        Value::ScalarLaw(law) => require(
            domain == law.family.name() && list(ty, "shape")?.is_empty(),
            "REALIZATION_CARRIER",
            "atom law has the wrong carrier",
        )?,
        Value::StudentT(_) => require(
            domain == "StudentT",
            "REALIZATION_CARRIER",
            "law has wrong carrier",
        )?,
    }
    Ok(value)
}
fn disposition(value: &Result<Value>) -> (Json, Json, Json) {
    match value {
        Ok(value) => (Json::string("Available"), Json::Null, value.json()),
        Err(error) => (
            Json::string("Unavailable"),
            Json::string(error.code),
            Json::Null,
        ),
    }
}

struct Lowered<'a> {
    descriptor: &'a Json,
    scenarios: Vec<&'a Json>,
    nodes: BTreeMap<String, &'a Json>,
    replicates: usize,
    seed: u32,
    units: usize,
    scalars: usize,
    methods: usize,
    ports: usize,
    operation_ids: BTreeMap<String, String>,
}
#[derive(Clone, Copy, PartialEq, Eq)]
enum LoweringPurpose {
    QualificationReceipt,
    GovernedOccurrence,
}

fn lower(document: &VerifiedDocument, purpose: LoweringPurpose) -> Result<Lowered<'_>> {
    let descriptor = field(document.scientific_descriptor(), "descriptor")?;
    let replication = field(descriptor, "replication")?;
    let replicates = Exact::parse(text(replication, "replicates")?)?
        .to_u64()
        .ok_or_else(|| {
            RealizationError::new(
                "REALIZATION_REPLICATION",
                "positive exact replication count required",
            )
        })? as usize;
    let seed = Exact::parse(text(replication, "seed")?)?
        .to_u64()
        .ok_or_else(|| RealizationError::new("REALIZATION_SEED", "bounded exact seed required"))?;
    require(
        seed <= u64::from(rng::MAX_SEED),
        "REALIZATION_SEED",
        "seed outside reference profile",
    )?;
    let mut scenarios: Vec<_> = list(descriptor, "scenarios")?.iter().collect();
    scenarios.sort_by(|a, b| {
        a.get("identity")
            .and_then(Json::as_str)
            .cmp(&b.get("identity").and_then(Json::as_str))
    });
    let units = scenarios.len().checked_mul(replicates).ok_or_else(|| {
        RealizationError::new("REALIZATION_RESOURCE_LIMIT", "unit count overflow")
    })?;
    require(
        units > 0 && units <= MAX_QUALIFICATION_UNITS,
        "REALIZATION_RESOURCE_LIMIT",
        "qualification unit count exceeds 64; no partial roster is selected",
    )?;
    let nodes = list(field(descriptor, "graph")?, "nodes")?
        .iter()
        .map(|n| Ok((text(n, "id")?.to_owned(), n)))
        .collect::<Result<BTreeMap<_, _>>>()?;
    let mut scalars = 0usize;
    let mut methods = 0usize;
    let mut ports = 0usize;
    let mut expressions = 0usize;
    let mut operation_ids = BTreeMap::new();
    for scenario in &scenarios {
        let generator = field(scenario, "generator")?;
        let law = text(generator, "law")?;
        let ordered = law == crate::ordered_rows::LAW;
        let scalar = crate::probability::ScalarLaw::decode(generator);
        require(
            law == "Normal"
                || crate::ordered_rows::RowLaw::decode(generator).is_some()
                || (purpose == LoweringPurpose::GovernedOccurrence && scalar.is_some()),
            "REALIZATION_LAW_PROFILE",
            "generator must bind an eligible scalar Normal or ordered row law",
        )?;
        let n = count(generator, "count")?;
        require(
            (1..=4096).contains(&n),
            "REALIZATION_RESOURCE_LIMIT",
            "Normal extent exceeds profile",
        )?;
        scalars = scalars.checked_add(n * replicates).ok_or_else(|| {
            RealizationError::new("REALIZATION_RESOURCE_LIMIT", "sample count overflow")
        })?;
        require(
            scalars <= MAX_QUALIFICATION_SCALARS,
            "REALIZATION_RESOURCE_LIMIT",
            "qualification sample count exceeds 8192",
        )?;
        if law == "Normal" {
            let mu = Exact::parse(text(generator, "mean")?)?;
            let variance = Exact::parse(text(generator, "variance")?)?;
            let absolute_mu = Exact::new(mu.numerator().abs(), mu.denominator())?;
            require(
                exact_positive_range(
                    &absolute_mu,
                    &Exact::integer(0)?,
                    &Exact::integer(1_000_000)?,
                ) && exact_positive_range(
                    &variance,
                    &Exact::new(1, 1_i128 << 30)?,
                    &Exact::integer(1_000_000)?,
                ),
                "REALIZATION_NORMAL_PROFILE",
                "Normal parameters outside bounded candidate profile",
            )?;
        }
        require(
            list(scenario, "observed")?.len() == if ordered { 2 } else { 1 },
            "REALIZATION_OBSERVATION_PROFILE",
            "the generator requires its full registered observation projection",
        )?;
        if let Some(shared) = scenario.get("shared_operations") {
            require(
                purpose == LoweringPurpose::GovernedOccurrence,
                "REALIZATION_SHARED_PROFILE",
                "shared operations require the governed producer and commitment path",
            )?;
            let outputs = shared.as_array().ok_or_else(|| {
                RealizationError::new(
                    "REALIZATION_SHARED_PROFILE",
                    "invalid shared operation roster",
                )
            })?;
            for output in outputs {
                inspect_expression(field(output, "expression")?, &mut expressions)?;
            }
        }
        for method in list(scenario, "methods")? {
            methods += replicates;
            ports += list(method, "ports")?.len() * replicates;
            require(
                methods <= MAX_QUALIFICATION_METHODS && ports <= MAX_QUALIFICATION_PORTS,
                "REALIZATION_RESOURCE_LIMIT",
                "method or port population exceeds bounded candidate profile",
            )?;
            let owner = text(method, "owner")?;
            operation_ids.insert(
                owner.to_owned(),
                identify("simlang/qualification/method-operation/v1", method)?,
            );
            for input in list(method, "inputs")? {
                let source = field(input, "source")?;
                let form = text(source, "form")?;
                require(
                    matches!(form, "context" | "literal" | "observed")
                        || (form == "shared" && purpose == LoweringPurpose::GovernedOccurrence),
                    "REALIZATION_INPUT_PROFILE",
                    "input source form outside profile",
                )?;
                if matches!(form, "context" | "literal") {
                    match field(input, "actual_value")? {
                        Json::String(v) => {
                            Exact::parse(v)?;
                        }
                        Json::Bool(_) => {}
                        _ => {
                            return Err(RealizationError::new(
                                "REALIZATION_INPUT_PROFILE",
                                "exact scalar or Boolean input required",
                            ));
                        }
                    }
                }
                let consumer = key("input", &[owner, text(input, "name")?]);
                let node = nodes.get(&consumer).ok_or_else(|| {
                    RealizationError::new("REALIZATION_BINDING", "checked input node missing")
                })?;
                let dependencies = list(node, "inputs")?;
                require(
                    dependencies.len() == 1,
                    "REALIZATION_BINDING",
                    "one source projection must supply an input",
                )?;
                require(
                    field(input, "source_identity")?.get("producer")
                        == dependencies[0].get("producer")
                        && field(input, "source_identity")?.get("port")
                            == dependencies[0].get("port"),
                    "REALIZATION_BINDING",
                    "exact source edge mismatch",
                )?;
            }
            for local in list(method, "locals")? {
                inspect_expression(field(local, "expression")?, &mut expressions)?;
            }
            for port in list(method, "ports")? {
                inspect_expression(field(port, "expression")?, &mut expressions)?;
            }
        }
    }
    require(
        expressions
            .checked_mul(replicates)
            .is_some_and(|n| n <= MAX_QUALIFICATION_EXPRESSIONS),
        "REALIZATION_RESOURCE_LIMIT",
        "replicated expression count exceeds qualification profile",
    )?;
    // Conservative envelope: the complete checked document is retained once;
    // each unit repeats a bounded subset of scenario/graph metadata plus finite
    // payload strings. This is checked before packet allocation or arithmetic.
    // The expanded governed roster writes separately bounded original records.
    // It retains the per-unit guard and uses occurrence and serial preflight
    // for aggregate reservation because it never constructs this receipt.
    let mut receipt_bound = Json::string(document.to_json())
        .render()
        .len()
        .checked_add(65_536)
        .ok_or_else(|| {
            RealizationError::new("REALIZATION_RECEIPT_LIMIT", "receipt bound overflow")
        })?;
    for scenario in &scenarios {
        let sid = text(scenario, "identity")?;
        // Report-only reductions are retained in the verified document and
        // bounded once by evaluation metadata admission. The governed unit
        // custody records carry their physical evaluation edges, not the
        // complete report reduction declarations. The qualification receipt
        // keeps the original conservative full-document envelope.
        let mut scenario_bytes = scenario.render().len();
        if purpose == LoweringPurpose::GovernedOccurrence
            && let Some(reductions) = scenario.get("inference_reports")
        {
            scenario_bytes -= reductions.render().len();
        }
        let metadata = nodes
            .values()
            .filter(|node| {
                node.get("id")
                    .and_then(Json::as_str)
                    .is_some_and(|id| id.contains(sid))
            })
            .try_fold(scenario_bytes, |sum, node| {
                sum.checked_add(node.render().len())
            })
            .ok_or_else(|| {
                RealizationError::new("REALIZATION_RECEIPT_LIMIT", "metadata bound overflow")
            })?;
        let n = count(field(scenario, "generator")?, "count")?;
        let unit_bound = metadata
            .checked_mul(8)
            .and_then(|v| v.checked_add(n * 160 + 65_536))
            .ok_or_else(|| {
                RealizationError::new("REALIZATION_RECEIPT_LIMIT", "unit bound overflow")
            })?;
        require(
            unit_bound <= identity::MAX_CANONICAL_BYTES / 4,
            "REALIZATION_RECEIPT_LIMIT",
            "unit metadata exceeds the conservative candidate identity envelope",
        )?;
        receipt_bound = unit_bound
            .checked_mul(replicates)
            .and_then(|v| receipt_bound.checked_add(v))
            .ok_or_else(|| {
                RealizationError::new("REALIZATION_RECEIPT_LIMIT", "receipt bound overflow")
            })?;
    }
    require(
        receipt_bound <= MAX_RECEIPT_BYTES
            || (purpose == LoweringPurpose::GovernedOccurrence
                && (crate::ordered_rows::complete_roster(document)
                    || crate::ordered_rows::compact_inference_roster(document))),
        "REALIZATION_RECEIPT_LIMIT",
        "complete qualification receipt exceeds the preflight serialization envelope",
    )?;
    Ok(Lowered {
        descriptor,
        scenarios,
        nodes,
        replicates,
        seed: seed as u32,
        units,
        scalars,
        methods,
        ports,
        operation_ids,
    })
}

/// Immutable evidence of candidate computations, never an admission credential.
#[derive(Clone, Debug)]
pub struct QualificationReceipt {
    json: String,
    identity: String,
    units: usize,
    words: usize,
    methods: usize,
    ports: usize,
}
impl QualificationReceipt {
    pub fn to_json(&self) -> &str {
        &self.json
    }
    pub fn identity(&self) -> &str {
        &self.identity
    }
    pub fn qualification_units(&self) -> usize {
        self.units
    }
    pub fn primitive_words(&self) -> usize {
        self.words
    }
    pub fn method_invocations(&self) -> usize {
        self.methods
    }
    pub fn role_candidates(&self) -> usize {
        self.ports
    }
}

fn method_receipt(
    document: &VerifiedDocument,
    lower: &Lowered<'_>,
    scenario: &Json,
    replicate: usize,
    method: &Json,
    observation: &Json,
    sample: &Result<Vec<f64>>,
) -> Result<Json> {
    let owner = text(method, "owner")?;
    let observation_id = text(observation, "identity")?;
    let invocation = identified(
        "simlang/qualification/invocation/v1",
        vec![
            ("purpose", Json::string("numerical_qualification")),
            (
                "scientific_plan",
                Json::string(document.plan().scientific_identity()),
            ),
            ("source_binding", Json::string(document.binding_identity())),
            ("scenario", Json::string(text(scenario, "identity")?)),
            ("replicate", Json::number(replicate)),
            ("logical_node", Json::string(owner)),
            (
                "operation_identity",
                Json::string(&lower.operation_ids[owner]),
            ),
            ("observation_identity", Json::string(observation_id)),
            ("profile", Json::string(PROFILE_ID)),
        ],
    )?;
    let invocation_id = text(&invocation, "identity")?;
    let mut env = BTreeMap::new();
    let mut input_receipts = Vec::new();
    let mut local_receipts = Vec::new();
    let mut outputs = Vec::new();
    for input in list(method, "inputs")? {
        let name = text(input, "name")?;
        let form = text(field(input, "source")?, "form")?;
        let value = if form == "observed" {
            require(
                text(field(input, "source")?, "name")? == text(observation, "name")?,
                "REALIZATION_BINDING",
                "observation name mismatch",
            )?;
            require(
                text(field(input, "source_identity")?, "producer")?
                    == text(observation, "projection")?,
                "REALIZATION_BINDING",
                "observation producer projection mismatch",
            )?;
            sample.clone().map(Value::Vector)
        } else {
            match field(input, "actual_value")? {
                Json::String(s) => Ok(Value::Exact(Exact::parse(s)?)),
                Json::Bool(b) => Ok(Value::Boolean(*b)),
                _ => Err(RealizationError::new(
                    "REALIZATION_INPUT_PROFILE",
                    "unsupported input carrier",
                )),
            }
        }
        .and_then(|v| validate_value(v, field(input, "expected")?));
        let node = &lower.nodes[&key("input", &[owner, name])];
        let edge = &list(node, "inputs")?[0];
        let source_receipt = if form == "observed" {
            observation_id.to_owned()
        } else {
            identify(
                "simlang/qualification/exact-input/v1",
                &Json::object(vec![
                    ("binding", Json::string(document.binding_identity())),
                    ("scenario", Json::string(text(scenario, "identity")?)),
                    ("source_identity", field(input, "source_identity")?.clone()),
                    ("value", field(input, "actual_value")?.clone()),
                ]),
            )?
        };
        let (status, code, payload) = disposition(&value);
        input_receipts.push(identified(
            "simlang/qualification/input/v1",
            vec![
                ("name", Json::string(name)),
                ("source_identity", field(input, "source_identity")?.clone()),
                ("consumer", Json::string(text(node, "id")?)),
                ("grant", field(edge, "grant")?.clone()),
                ("required_grant", field(edge, "required_grant")?.clone()),
                ("source_receipt", Json::string(source_receipt)),
                ("invocation_identity", Json::string(invocation_id)),
                ("status", status),
                ("code", code),
                (
                    "value",
                    if form == "observed" {
                        Json::Null
                    } else {
                        payload
                    },
                ),
                ("type", field(input, "expected")?.clone()),
            ],
        )?);
        env.insert(name.to_owned(), value);
    }
    for local in list(method, "locals")? {
        let name = text(local, "name")?;
        let value = eval(field(local, "expression")?, &env)
            .and_then(|v| validate_value(v, field(local, "type")?));
        let (status, code, payload) = disposition(&value);
        local_receipts.push(identified(
            "simlang/qualification/local/v1",
            vec![
                ("name", Json::string(name)),
                ("producer", Json::string(key("local", &[owner, name]))),
                ("invocation_identity", Json::string(invocation_id)),
                ("expression", field(local, "expression")?.clone()),
                ("type", field(local, "type")?.clone()),
                ("status", status),
                ("code", code),
                ("value", payload),
            ],
        )?);
        env.insert(name.to_owned(), value);
    }
    // Realize the raw expressions first, then apply graph-required scientific
    // port dependencies. Availability cannot depend on receipt iteration order.
    let raw_outputs: BTreeMap<String, Result<Value>> = list(method, "ports")?
        .iter()
        .map(|port| {
            Ok((
                text(port, "name")?.to_owned(),
                eval(field(port, "expression")?, &env)
                    .and_then(|v| validate_value(v, field(port, "type")?)),
            ))
        })
        .collect::<Result<_>>()?;
    for port in list(method, "ports")? {
        let name = text(port, "name")?;
        let mut value = raw_outputs[name].clone();
        let mut unavailable_dependency = Json::Null;
        let association = field(port, "standard_error_for")?;
        if !matches!(association, Json::Null) {
            let estimated_name = text(association, "port")?;
            require(
                text(association, "producer")? == key("output", &[owner, estimated_name]),
                "REALIZATION_BINDING",
                "standard-error association has a foreign producer",
            )?;
            let estimated = raw_outputs.get(estimated_name).ok_or_else(|| {
                RealizationError::new("REALIZATION_BINDING", "associated estimate is missing")
            })?;
            if let Err(error) = estimated {
                unavailable_dependency = Json::object(vec![
                    ("producer", field(association, "producer")?.clone()),
                    ("port", Json::string(estimated_name)),
                    ("code", Json::string(error.code)),
                ]);
                // Keep an earlier direct expression failure; otherwise retain
                // the precise upstream failure and its required graph edge.
                if value.is_ok() {
                    value = Err(error.clone());
                }
            }
        }
        let (status, code, payload) = disposition(&value);
        let producer = key("output", &[owner, name]);
        let node = lower.nodes.get(&producer).ok_or_else(|| {
            RealizationError::new("REALIZATION_BINDING", "checked output producer missing")
        })?;
        outputs.push(identified(
            "simlang/qualification/role-candidate/v1",
            vec![
                ("name", Json::string(name)),
                ("producer", Json::string(producer)),
                ("role", field(port, "role")?.clone()),
                ("target", field(port, "target")?.clone()),
                ("target_name", field(port, "target_name")?.clone()),
                (
                    "standard_error_for",
                    field(port, "standard_error_for")?.clone(),
                ),
                ("type", field(port, "type")?.clone()),
                ("checked_dependencies", field(node, "inputs")?.clone()),
                ("unavailable_dependency", unavailable_dependency),
                ("invocation_identity", Json::string(invocation_id)),
                ("observation_identity", Json::string(observation_id)),
                ("status", status),
                ("code", code),
                ("value", payload),
                ("scientific_admission", Json::Bool(false)),
                ("committed", Json::Bool(false)),
                ("nominal_level", Json::Null),
                (
                    "role_validation",
                    Json::string("pending_scientific_qualification_and_admission"),
                ),
            ],
        )?);
    }
    identified(
        "simlang/qualification/method-candidates/v1",
        vec![
            ("name", field(method, "name")?.clone()),
            ("definition", field(method, "definition")?.clone()),
            ("owner", Json::string(owner)),
            ("invocation_identity", Json::string(invocation_id)),
            ("invocation", invocation.clone()),
            ("observation_identity", Json::string(observation_id)),
            ("targets", field(method, "targets")?.clone()),
            ("inputs", Json::Array(input_receipts)),
            ("locals", Json::Array(local_receipts)),
            ("outputs", Json::Array(outputs)),
            ("dispatch_authorized", Json::Bool(false)),
            ("scientific_admission", Json::Bool(false)),
        ],
    )
}

/// Reuse the complete numerical capability/resource/source-edge preflight
/// without creating a registry, generating words, or evaluating candidates.
pub(crate) fn preflight_candidate_profile(document: &VerifiedDocument) -> Result<()> {
    lower(document, LoweringPurpose::GovernedOccurrence).map(|_| ())
}

/// Realize the complete bounded roster as qualification candidates. The complete
/// capability/resource/source-edge preflight occurs before creating a registry.
/// All packets are generated internally; caller-constructed packets are unused.
pub fn qualification_realize(document: &VerifiedDocument) -> Result<QualificationReceipt> {
    let lower = lower(document, LoweringPurpose::QualificationReceipt)?;
    for scenario in &lower.scenarios {
        require(
            text(field(scenario, "generator")?, "law")? == "Normal",
            "QUALIFICATION_ENTRY_PROFILE",
            "ordered row effects require the governed serial occurrence interface",
        )?;
    }
    let namespace = text(lower.descriptor, "namespace")?;
    let mut requests = Vec::with_capacity(lower.units);
    for scenario in &lower.scenarios {
        let generator = field(scenario, "generator")?;
        let component = key(
            "local",
            &[text(generator, "producer")?, text(generator, "name")?],
        );
        for replicate in 1..=lower.replicates {
            let address = rng::Address::new(
                namespace,
                text(scenario, "name")?,
                replicate as u32,
                "data",
                &component,
                vec![],
            )?;
            requests.push(rng::Request::new(
                address,
                "normal-cosine-two-word-candidate-v1",
                (2 * count(generator, "count")?) as u32,
            )?);
        }
    }
    let registry =
        rng::Registry::new(rng::Config::new(namespace, lower.seed, lower.units as u32)?)?
            .register(&requests)?
            .registry;
    let mut units = Vec::with_capacity(lower.units);
    let mut available_ports = 0usize;
    let mut unavailable_ports = 0usize;
    let mut slot = 0usize;
    for scenario in &lower.scenarios {
        let generator = field(scenario, "generator")?;
        let observed = &list(scenario, "observed")?[0];
        let n = count(generator, "count")?;
        let mean = Exact::parse(text(generator, "mean")?)?;
        let variance = Exact::parse(text(generator, "variance")?)?;
        for replicate in 1..=lower.replicates {
            let request = &requests[slot];
            let cursor = rng::open(&registry, &request.address, &request.contract)?;
            // Whole primitive packet consumption precedes every transform.
            let batch = rng::draw(&registry, &cursor, request.budget)?;
            let sample: Result<Vec<f64>> = batch
                .uniforms
                .as_chunks::<2>()
                .0
                .iter()
                .map(|pair| {
                    Ok(numerics::normal(
                        exact_to_binary64(&mean),
                        exact_to_binary64(&variance),
                        pair[0],
                        pair[1],
                    )?)
                })
                .collect();
            let primitive = identified(
                "simlang/qualification/primitive-packet/v1",
                vec![
                    ("seed", Json::number(lower.seed as usize)),
                    ("start", word_array(&cursor.state.words)),
                    ("end", word_array(&batch.cursor.state.words)),
                    ("numerators", word_array(&batch.numerators)),
                    (
                        "uniform_bits",
                        string_array(batch.uniforms.iter().map(|v| bits(*v))),
                    ),
                    ("steps", Json::number(batch.primitive_steps as usize)),
                    ("offset_start", Json::number(cursor.used as usize)),
                    ("offset_end", Json::number(batch.cursor.used as usize)),
                    ("address_token", Json::string(request.address.token()?)),
                    ("slot", Json::number(slot)),
                    ("budget", Json::number(request.budget as usize)),
                    ("backend", Json::string(rng::REFERENCE_BACKEND)),
                ],
            )?;
            let assignment = identified(
                "simlang/qualification/assignment/v1",
                vec![
                    ("namespace", Json::string(&request.address.namespace)),
                    ("scenario", Json::string(&request.address.scenario)),
                    ("replicate", Json::number(replicate)),
                    ("role", Json::string("data")),
                    ("component", Json::string(&request.address.component)),
                    ("path", Json::Array(vec![])),
                    ("token", Json::string(request.address.token()?)),
                    ("contract", Json::string(&request.contract)),
                    ("budget", Json::number(request.budget as usize)),
                    ("slot", Json::number(slot)),
                    ("allocator", Json::string(rng::REFERENCE_ALLOCATOR)),
                    ("production_ownership", Json::Bool(false)),
                    (
                        "scientific_plan",
                        Json::string(document.plan().scientific_identity()),
                    ),
                    ("binding", Json::string(document.binding_identity())),
                ],
            )?;
            let observation = identified(
                "simlang/qualification/observation/v1",
                vec![
                    (
                        "scientific_plan",
                        Json::string(document.plan().scientific_identity()),
                    ),
                    ("source_binding", Json::string(document.binding_identity())),
                    ("scenario", Json::string(text(scenario, "identity")?)),
                    ("replicate", Json::number(replicate)),
                    ("producer", field(generator, "producer")?.clone()),
                    ("projection", field(observed, "projection")?.clone()),
                    ("name", field(generator, "name")?.clone()),
                    (
                        "assignment_identity",
                        field(&assignment, "identity")?.clone(),
                    ),
                    ("primitive_identity", field(&primitive, "identity")?.clone()),
                    ("count", Json::number(n)),
                    ("type", field(generator, "type")?.clone()),
                    ("rounded", Json::Bool(true)),
                    ("mean", Value::Exact(mean.clone()).json()),
                    ("variance", Value::Exact(variance.clone()).json()),
                    (
                        "status",
                        Json::string(if sample.is_ok() {
                            "Available"
                        } else {
                            "Unavailable"
                        }),
                    ),
                    (
                        "code",
                        sample
                            .as_ref()
                            .err()
                            .map_or(Json::Null, |e| Json::string(e.code)),
                    ),
                    (
                        "value_bits",
                        sample
                            .as_ref()
                            .map_or(Json::Null, |x| string_array(x.iter().map(|v| bits(*v)))),
                    ),
                    (
                        "transformation_profile",
                        Json::string("normal-cosine-two-word-candidate-v1"),
                    ),
                ],
            )?;
            let methods = list(scenario, "methods")?
                .iter()
                .map(|method| {
                    method_receipt(
                        document,
                        &lower,
                        scenario,
                        replicate,
                        method,
                        &observation,
                        &sample,
                    )
                })
                .collect::<Result<Vec<_>>>()?;
            for method in &methods {
                for output in list(method, "outputs")? {
                    if text(output, "status")? == "Available" {
                        available_ports += 1;
                    } else {
                        unavailable_ports += 1;
                    }
                }
            }
            units.push(identified(
                "simlang/qualification/unit/v1",
                vec![
                    ("scenario", field(scenario, "name")?.clone()),
                    ("scenario_identity", field(scenario, "identity")?.clone()),
                    ("factors", field(scenario, "factors")?.clone()),
                    ("replicate", Json::number(replicate)),
                    ("slot", Json::number(slot)),
                    ("assignment", assignment),
                    ("primitive", primitive),
                    ("observation", observation),
                    ("methods", Json::Array(methods)),
                    ("scientific_admission", Json::Bool(false)),
                    ("committed", Json::Bool(false)),
                ],
            )?);
            slot += 1;
        }
    }
    let unit_ids = Json::Array(
        units
            .iter()
            .map(|u| field(u, "identity").cloned())
            .collect::<Result<_>>()?,
    );
    let identities = Json::object(vec![
        ("source", Json::string(document.source_identity())),
        (
            "scientific",
            Json::string(document.plan().scientific_identity()),
        ),
        ("binding", Json::string(document.binding_identity())),
        (
            "execution_request",
            Json::string(document.execution_request_identity()),
        ),
    ]);
    let receipt_id = identify(
        "simlang/qualification/realization/v1",
        &Json::object(vec![
            ("identities", identities.clone()),
            ("profile", Json::string(PROFILE_ID)),
            ("numerical_profile", Json::string(numerics::PROFILE_ID)),
            ("units", unit_ids),
        ]),
    )?;
    let json = Json::object(vec![
        (
            "schema",
            Json::string("SimLang-Native-QualificationRealization-v0.1"),
        ),
        ("status", Json::string("CandidatesRealized")),
        ("purpose", Json::string("bounded_numerical_qualification")),
        ("identity", Json::string(&receipt_id)),
        ("identities", identities),
        ("study", field(lower.descriptor, "study")?.clone()),
        ("checked_document_json", Json::string(document.to_json())),
        (
            "profiles",
            Json::object(vec![
                ("realization", Json::string(PROFILE_ID)),
                ("numerical", Json::string(numerics::PROFILE_ID)),
                ("mean", Json::string(numerics::MEAN_PROFILE_ID)),
                ("sd", Json::string(numerics::SD_PROFILE_ID)),
                ("normal", Json::string(numerics::NORMAL_PROFILE_ID)),
                ("student", Json::string(numerics::STUDENT_PROFILE_ID)),
                ("conversion", Json::string(CONVERSION_PROFILE)),
                ("arithmetic", Json::string(ARITHMETIC_PROFILE)),
            ]),
        ),
        ("runtime_ready", Json::Bool(false)),
        ("dispatch_authorized", Json::Bool(false)),
        ("scientific_admission", Json::Bool(false)),
        ("production_scientific_execution", Json::Bool(false)),
        ("qualification_computation_started", Json::Bool(true)),
        ("store_accessed", Json::Bool(false)),
        ("committed", Json::Bool(false)),
        (
            "counts",
            Json::object(vec![
                ("qualification_units", Json::number(lower.units)),
                ("observation_batches", Json::number(lower.units)),
                ("sampled_scalars", Json::number(lower.scalars)),
                ("primitive_words", Json::number(2 * lower.scalars)),
                ("stream_assignments", Json::number(lower.units)),
                ("method_invocations", Json::number(lower.methods)),
                ("role_candidates", Json::number(lower.ports)),
                ("available_role_candidates", Json::number(available_ports)),
                (
                    "unavailable_role_candidates",
                    Json::number(unavailable_ports),
                ),
                ("admitted_scientific_units", Json::number(0)),
                ("committed_scientific_units", Json::number(0)),
                ("durable_events", Json::number(0)),
                ("stores", Json::number(0)),
            ]),
        ),
        ("units", Json::Array(units)),
    ])
    .render();
    require(
        json.len() <= MAX_RECEIPT_BYTES,
        "REALIZATION_RECEIPT_LIMIT",
        "candidate receipt exceeds bounded serialization profile",
    )?;
    Ok(QualificationReceipt {
        json,
        identity: receipt_id,
        units: lower.units,
        words: 2 * lower.scalars,
        methods: lower.methods,
        ports: lower.ports,
    })
}

#[cfg(test)]
mod governed_roster_bounds {
    use super::{LoweringPurpose, lower, preflight_candidate_profile};

    #[test]
    fn registered_governed_roster_uses_separate_record_resources() {
        let source = include_bytes!("../../../../qualification/p6-m1-s3d2/RosterProjection.sl");
        let checked = crate::checked::check_and_plan(source, "roster.sl", None).unwrap();

        assert_eq!(checked.plan().unit_count(), 32);
        assert!(preflight_candidate_profile(&checked).is_ok());
        let refusal = lower(&checked, LoweringPurpose::QualificationReceipt)
            .err()
            .expect("the monolithic receipt remains outside its bounded profile");
        assert_eq!(refusal.code, "REALIZATION_RECEIPT_LIMIT");
    }
}

#[cfg(test)]
mod family_case_dispatch {
    use super::{Exact, Json, Value, eval};
    use std::collections::BTreeMap;

    #[test]
    fn guard_checks_the_committed_selector_before_evaluating_the_selected_operand() {
        let expression = Json::object(vec![
            ("tag", Json::string("registered_family_case")),
            ("selector", Json::string("model")),
            ("required_model", Json::number(2)),
            ("selected", Json::Bool(true)),
            (
                "selected_expression",
                Json::object(vec![
                    ("tag", Json::string("name")),
                    ("name", Json::string("selected_operand")),
                ]),
            ),
        ]);
        assert_eq!(
            eval(&expression, &BTreeMap::new()).unwrap_err().code,
            "CONDITIONAL_DISPATCH"
        );
        let wrong = BTreeMap::from([(
            "model".to_owned(),
            Ok(Value::Exact(Exact::integer(1).unwrap())),
        )]);
        assert_eq!(
            eval(&expression, &wrong).unwrap_err().code,
            "CONDITIONAL_DISPATCH"
        );
        let selected = BTreeMap::from([(
            "model".to_owned(),
            Ok(Value::Exact(Exact::integer(2).unwrap())),
        )]);
        assert_eq!(
            eval(&expression, &selected).unwrap_err().code,
            "REALIZATION_BINDING"
        );
    }
}

#[cfg(test)]
mod source_authorized_likelihood_controls {
    use super::*;
    use crate::regression::{Family, Model};

    fn supplied(response: [f64; 2], probability: f64) -> BTreeMap<String, Result<Value>> {
        let term = Coefficient::Estimated {
            value: 0.0,
            standard_error: Some(1.0),
        };
        let fit = |model| {
            Value::RegressionFit(registered_fit::FitValue {
                family: Family::PoissonLog,
                model,
                rows: 20,
                result: Ok([term, term]),
            })
        };
        BTreeMap::from([
            ("full".into(), Ok(fit(Model::Full))),
            ("restricted".into(), Ok(fit(Model::InterceptOnly))),
            (
                "y".into(),
                Ok(Value::Vector(
                    [vec![response[0]; 10], vec![response[1]; 10]].concat(),
                )),
            ),
            ("p".into(), Ok(Value::Rounded(probability))),
        ])
    }

    fn decision_node() -> Json {
        Json::object(vec![
            ("procedure", Json::string("poisson_likelihood_ratio")),
            ("probability", Json::string("p")),
            ("full", Json::string("full")),
            ("restricted", Json::string("restricted")),
            ("response", Json::string("y")),
        ])
    }

    #[test]
    fn certified_likelihood_agrees_with_represented_tail_and_keeps_structural_zero() {
        let node = decision_node();
        assert!(matches!(
            eval_fit_decision(&node, &supplied([1.0, 5.0], 0.01)),
            Ok(Value::Boolean(true))
        ));
        assert_eq!(
            eval_fit_decision(&node, &supplied([1.0, 5.0], 0.5))
                .unwrap_err()
                .code,
            "FIT_LIKELIHOOD_ORDER_UNRESOLVED"
        );
        assert!(matches!(
            eval_fit_decision(&node, &supplied([2.0, 2.0], 1.0)),
            Ok(Value::Boolean(false))
        ));
    }

    #[test]
    fn checked_a4_inference_method_passes_native_expression_preflight() {
        let original = include_str!("../../../../qualification/a4/A4_StatisticalInference.siml");
        let start = original.find("    evaluate {").unwrap();
        let end = original.find("    replication {").unwrap();
        let fixture = format!(
            "{}    evaluate {{ WaldCoverage = coverage(Inference.wald_interval, uncertainty = none) }}\n{}",
            &original[..start],
            &original[end..],
        );
        let table = fixture.find("    table(").unwrap();
        let fixture = format!("{}    table(WaldCoverage)\n}}", &fixture[..table]);
        let document = crate::source::check_and_plan(
            fixture.as_bytes(),
            "a4-inference-method-preflight.sl",
            None,
        )
        .unwrap();
        preflight_candidate_profile(&document).unwrap();
        let smaller = fixture.replace("replicates = 4", "replicates = 1");
        let smaller = crate::source::check_and_plan(
            smaller.as_bytes(),
            "a4-bounded-inference-preflight.sl",
            None,
        )
        .unwrap();
        assert!(crate::ordered_rows::compact_inference_roster(&smaller));
        preflight_candidate_profile(&smaller).unwrap();
    }

    #[test]
    fn equal_rounded_tails_do_not_authorize_wrong_fit_role() {
        let mut env = supplied([1.0, 5.0], 0.01);
        env.insert("restricted".into(), env["full"].clone());
        assert_eq!(
            eval_fit_decision(&decision_node(), &env).unwrap_err().code,
            "FIT_LIKELIHOOD_ASSOCIATION"
        );
    }
}
