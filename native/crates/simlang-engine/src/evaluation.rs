//! Source-bound scalar evaluation, immutable selections and scientific tables.
//!
//! The original live serial owner governs every new transition. Exported JSON
//! has no importer. This bounded profile starts after complete producer
//! reconciliation and admits partial evaluation-prefix snapshots. Recovery and
//! the public run command remain separate capabilities.
use crate::checked::VerifiedDocument;
use crate::consumers::EvaluationOperand;
use crate::exact::Exact;
use crate::frontend::Json;
use crate::identity::{self, CanonicalValue};
use crate::occurrence::{self, OccurrenceOptions};
use crate::realization::{self, Value};
use crate::serial::{self, PreparedSerial, SerialStudy};
use std::cell::{Cell, RefCell};
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

mod inference_metrics;
mod regression_metrics;

pub const PROFILE_ID: &str = "complete-cohort-scalar-evaluation-snapshots-reports-v1";
pub const NUMERICAL_PROFILE: &str = "exact-represented-mean-scaled-error-rmse-closed-membership-v1";
pub const MAX_EVALUATION_TASKS: usize = 128;
pub const MAX_SNAPSHOTS: usize = 16;
pub const MAX_REPORTS: usize = 16;
pub const MAX_REPORT_TABLES: usize = 16;
pub const MAX_REPORT_CELLS: usize = 128;
pub const PLAN_FILE: &str = "EVALUATION-PLAN.json";
pub const REGISTRATION_FILE: &str = "EVALUATION-REGISTRATION.json";
pub type Result<T> = std::result::Result<T, EvaluationError>;
type Numeric = std::result::Result<Value, (&'static str, String)>;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EvaluationError {
    pub code: &'static str,
    pub message: String,
    audit: Option<Json>,
    upstream: Option<String>,
    store_accessed: bool,
}
impl EvaluationError {
    fn new(code: &'static str, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
            audit: None,
            upstream: None,
            store_accessed: false,
        }
    }
    pub fn to_json(&self) -> String {
        Json::object(vec![
            ("schema", Json::string("SimLang-EvaluationDiagnostic-v1")),
            ("status", Json::string("Refused")),
            ("code", Json::string(self.code)),
            ("message", Json::string(&self.message)),
            ("store_accessed", Json::Bool(self.store_accessed)),
            (
                "upstream_diagnostic_json",
                self.upstream.as_ref().map_or(Json::Null, Json::string),
            ),
            ("audit", self.audit.clone().unwrap_or(Json::Null)),
            ("current_access_authorized", Json::Bool(false)),
            ("resume_authorized", Json::Bool(false)),
        ])
        .render()
    }
}
impl std::fmt::Display for EvaluationError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}
impl std::error::Error for EvaluationError {}
impl From<serial::SerialError> for EvaluationError {
    fn from(value: serial::SerialError) -> Self {
        let upstream = Some(value.to_json());
        let store_accessed = value.evaluation_store_accessed();
        Self {
            code: value.code,
            message: value.message,
            audit: None,
            upstream,
            store_accessed,
        }
    }
}
fn require(ok: bool, code: &'static str, message: &str) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(EvaluationError::new(code, message))
    }
}
fn field<'a>(j: &'a Json, name: &str) -> Result<&'a Json> {
    j.get(name)
        .ok_or_else(|| EvaluationError::new("EVALUATION_DESCRIPTOR", format!("missing {name}")))
}
fn text<'a>(j: &'a Json, name: &str) -> Result<&'a str> {
    field(j, name)?.as_str().ok_or_else(|| {
        EvaluationError::new("EVALUATION_DESCRIPTOR", format!("expected text {name}"))
    })
}
fn list<'a>(j: &'a Json, name: &str) -> Result<&'a [Json]> {
    field(j, name)?.as_array().ok_or_else(|| {
        EvaluationError::new("EVALUATION_DESCRIPTOR", format!("expected array {name}"))
    })
}
fn id(j: &Json) -> &str {
    j.get("identity")
        .and_then(Json::as_str)
        .expect("native envelope identity")
}
fn desc(j: &Json) -> &Json {
    j.get("descriptor").expect("native descriptor")
}
fn canonical(j: &Json) -> CanonicalValue {
    match j {
        Json::Null => CanonicalValue::Null,
        Json::Bool(x) => CanonicalValue::Boolean(*x),
        Json::Number(x) => CanonicalValue::Integer(*x as i128),
        Json::String(x) => CanonicalValue::Text(x.clone()),
        Json::Array(x) => CanonicalValue::List(x.iter().map(canonical).collect()),
        Json::Object(x) | Json::Node { fields: x, .. } => {
            CanonicalValue::Record(x.iter().map(|(k, v)| (k.clone(), canonical(v))).collect())
        }
    }
}
fn closure_reference(unit: usize, identity: &str, digest: &str) -> Json {
    Json::object(vec![
        ("unit_index", Json::number(unit)),
        ("identity", Json::string(identity)),
        ("sha256", Json::string(digest)),
    ])
}

fn bounded(j: &Json) -> Result<String> {
    let bytes = j.render();
    require(
        bytes.len() <= occurrence::MAX_REGISTRATION_BYTES,
        "EVALUATION_RECORD_LIMIT",
        &format!(
            "complete evaluation metadata requires {} bytes against its {}-byte record ceiling",
            bytes.len(),
            occurrence::MAX_REGISTRATION_BYTES
        ),
    )?;
    Ok(bytes)
}
fn envelope(domain: &str, descriptor: Json) -> Result<Json> {
    let identity = identity::identify(domain, &canonical(&descriptor))
        .map_err(|e| EvaluationError::new(e.code, e.message))?;
    let j = Json::object(vec![
        ("identity", Json::string(identity.sha256)),
        ("descriptor", descriptor),
    ]);
    bounded(&j)?;
    Ok(j)
}
fn key(tag: &str, parts: &[&str]) -> String {
    std::iter::once(tag)
        .chain(parts.iter().copied())
        .map(|s| format!("{}:{s}", s.len()))
        .collect::<Vec<_>>()
        .join("|")
}
fn strings(values: impl IntoIterator<Item = impl AsRef<str>>) -> Json {
    Json::Array(values.into_iter().map(Json::string).collect())
}
fn scalar(value: f64) -> Numeric {
    crate::numerics::checked_finite(value)
        .map(Value::Rounded)
        .map_err(|e| (e.code, e.message))
}
fn number(value: &Value) -> Numeric {
    match value {
        Value::Exact(x) => scalar(realization::exact_to_binary64(x)),
        Value::Rounded(x) => scalar(*x),
        _ => Err((
            "EVALUATION_CARRIER",
            "a finite scalar operand is required".to_owned(),
        )),
    }
}
fn as_scalar(value: &Value) -> f64 {
    match value {
        Value::Rounded(x) => *x,
        Value::Exact(x) => realization::exact_to_binary64(x),
        _ => unreachable!("validated scalar"),
    }
}
fn numeric_json(value: &Numeric) -> Json {
    match value {
        Ok(x) => Json::object(vec![
            ("status", Json::string("Available")),
            ("code", Json::Null),
            ("reason", Json::Null),
            ("value", x.json()),
        ]),
        Err((code, reason)) => Json::object(vec![
            ("status", Json::string("NumericalUnavailable")),
            ("code", Json::string(code)),
            ("reason", Json::string(reason)),
            ("value", Json::Null),
        ]),
    }
}
fn exact_reference(value: &str) -> Result<Numeric> {
    let x = Exact::parse(value).map_err(|e| EvaluationError::new(e.code, e.message))?;
    let n = x.numerator().unsigned_abs();
    let d = x.denominator() as u128;
    let exactly_representable =
        n == 0 || (d.is_power_of_two() && 128 - n.leading_zeros() - n.trailing_zeros() <= 53);
    Ok(if exactly_representable {
        Ok(Value::Exact(x))
    } else {
        Err((
            "EVALUATION_REFERENCE_NOT_EXACT",
            "source reference has no exact binary64 representation in this profile".to_owned(),
        ))
    })
}

fn reference(target: &Json) -> Result<Numeric> {
    if let Json::Bool(truth) = field(target, "definition_value")? {
        require(
            text(field(target, "type")?, "domain")? == "Hypothesis"
                && text(field(target, "statistical_contract")?, "role")? == "regression_slope_null",
            "EVALUATION_REFERENCE",
            "only the source-bound zero-slope truth carrier is applicable",
        )?;
        return Ok(Ok(Value::Boolean(*truth)));
    }
    if let Some(values) = field(target, "definition_value")?.as_array() {
        require(
            values.len() == 2
                && text(field(target, "statistical_contract")?, "role")?
                    == "regression_coefficients",
            "EVALUATION_REFERENCE",
            "only the registered ordered two-coordinate reference is supported",
        )?;
        let mut coordinates = Vec::new();
        for item in values {
            let exact = item.as_str().ok_or_else(|| {
                EvaluationError::new(
                    "EVALUATION_REFERENCE",
                    "exact registered target coordinate required",
                )
            })?;
            match exact_reference(exact)? {
                Ok(value) => coordinates.push(as_scalar(&value)),
                Err(error) => return Ok(Err(error)),
            }
        }
        Ok(Ok(Value::Vector(coordinates)))
    } else {
        exact_reference(text(target, "definition_value")?)
    }
}

// Exact summation of finite represented binary64 values at the common dyadic
// scale 2^-1074. 34 limbs cover every finite input and the bounded cohort sum.
// Integer division and guard/sticky bits give a nearest-even represented mean.
// This does not certify a mean of the unrounded mathematical observations.
const LIMBS: usize = 34;
fn add_word(words: &mut [u64; LIMBS], mut index: usize, mut value: u64) {
    while value != 0 {
        let (next, carry) = words[index].overflowing_add(value);
        words[index] = next;
        value = u64::from(carry);
        index += 1;
        assert!(index <= LIMBS, "bounded finite accumulator");
    }
}
fn bit(words: &[u64; LIMBS], index: usize) -> bool {
    words[index / 64] & (1u64 << (index % 64)) != 0
}
fn exact_mean(values: &[f64]) -> std::result::Result<f64, (&'static str, String)> {
    if values.is_empty()
        || values.len() > serial::MAX_UNITS
        || values.iter().any(|x| !x.is_finite())
    {
        return Err((
            "EVALUATION_REDUCTION_INPUT",
            "nonempty bounded finite cohort required".to_owned(),
        ));
    }
    let mut positive = [0u64; LIMBS];
    let mut negative = [0u64; LIMBS];
    for value in values {
        let bits = value.to_bits();
        let exp = ((bits >> 52) & 2047) as usize;
        let mantissa = (bits & ((1u64 << 52) - 1)) | if exp == 0 { 0 } else { 1u64 << 52 };
        let shift = exp.saturating_sub(1);
        let index = shift / 64;
        let offset = shift % 64;
        let words = if bits >> 63 == 0 {
            &mut positive
        } else {
            &mut negative
        };
        add_word(words, index, mantissa << offset);
        if offset > 0 {
            add_word(words, index + 1, mantissa >> (64 - offset));
        }
    }
    let negative_sum = positive.iter().rev().cmp(negative.iter().rev()).is_lt();
    let (large, small) = if negative_sum {
        (negative, positive)
    } else {
        (positive, negative)
    };
    let mut magnitude = [0u64; LIMBS];
    let mut borrow = false;
    for i in 0..LIMBS {
        let (first, b1) = large[i].overflowing_sub(small[i]);
        let (next, b2) = first.overflowing_sub(u64::from(borrow));
        magnitude[i] = next;
        borrow = b1 || b2;
    }
    assert!(!borrow, "ordered exact accumulator subtraction");
    let divisor = values.len() as u128;
    let mut remainder = 0u128;
    for word in magnitude.iter_mut().rev() {
        let dividend = (remainder << 64) | u128::from(*word);
        *word = (dividend / divisor) as u64;
        remainder = dividend % divisor;
    }
    let length = magnitude
        .iter()
        .rposition(|x| *x != 0)
        .map_or(0, |i| 64 * i + 64 - magnitude[i].leading_zeros() as usize);
    let encoding = if length <= 52 {
        let mut significand = magnitude[0];
        if 2 * remainder > divisor || (2 * remainder == divisor && significand & 1 == 1) {
            significand += 1;
        }
        significand
    } else {
        let mut shift = length - 53;
        let mut significand = 0u64;
        for i in 0..53 {
            if bit(&magnitude, shift + i) {
                significand |= 1u64 << i;
            }
        }
        let round_up = if shift == 0 {
            2 * remainder > divisor || (2 * remainder == divisor && significand & 1 == 1)
        } else {
            let guard = bit(&magnitude, shift - 1);
            let sticky = remainder != 0 || (0..shift - 1).any(|i| bit(&magnitude, i));
            guard && (sticky || significand & 1 == 1)
        };
        if round_up {
            significand += 1;
        }
        if significand == 1u64 << 53 {
            significand >>= 1;
            shift += 1;
        }
        if shift + 1 >= 2047 {
            return Err((
                "EVALUATION_REDUCTION_NONFINITE",
                "represented mean is nonfinite".to_owned(),
            ));
        }
        (((shift + 1) as u64) << 52) | (significand - (1u64 << 52))
    };
    Ok(if encoding == 0 {
        0.0
    } else {
        f64::from_bits(encoding | if negative_sum { 1u64 << 63 } else { 0 })
    })
}
fn reduce(operation: &str, values: &[f64]) -> Numeric {
    let answer = if operation == "rmse" {
        let scale = values.iter().fold(0f64, |a, x| a.max(x.abs()));
        if scale == 0.0 {
            Ok(0.0)
        } else {
            let normalized: Vec<_> = values
                .iter()
                .map(|x| {
                    let ratio = x / scale;
                    ratio * ratio
                })
                .collect();
            exact_mean(&normalized).map(|mean| scale * mean.sqrt())
        }
    } else if operation == "coverage" {
        if values.iter().any(|x| *x != 0.0 && *x != 1.0) {
            Err((
                "EVALUATION_BINARY_CONTRIBUTION",
                "coverage contributions must be binary".to_owned(),
            ))
        } else {
            exact_mean(values)
        }
    } else {
        exact_mean(values)
    };
    answer.and_then(scalar)
}
/// Deterministic numerical qualification only; no task, store or admission.
pub fn reduction_fixture(operation: &str, values: &[f64]) -> Result<String> {
    require(
        matches!(operation, "bias" | "rmse" | "coverage"),
        "EVALUATION_OPERATION",
        "unsupported metric reduction",
    )?;
    require(
        !values.is_empty()
            && values.len() <= serial::MAX_UNITS
            && values.iter().all(|x| x.is_finite()),
        "EVALUATION_REDUCTION_INPUT",
        "bounded finite supplied contributions required",
    )?;
    Ok(Json::object(vec![
        (
            "schema",
            Json::string("SimLang-EvaluationNumericalFixture-v1"),
        ),
        ("operation", Json::string(operation)),
        ("numerical_profile", Json::string(NUMERICAL_PROFILE)),
        (
            "input_bits",
            strings(values.iter().map(|x| format!("{:016x}", x.to_bits()))),
        ),
        ("result", numeric_json(&reduce(operation, values))),
        ("scientific_admission", Json::Bool(false)),
        ("store_accessed", Json::Bool(false)),
    ])
    .render())
}

#[derive(Debug, Clone)]
struct Task {
    registered: Json,
    definition: Json,
    unit: usize,
    scenario: String,
    replicate: usize,
    operand_task: String,
    operand_type: Json,
    operand_edge: Json,
    reference_edge: Json,
    reference_task: Json,
    operand_grant: Json,
    reference_grant: Json,
    target: Json,
    revision: Json,
    contribution_key: String,
}
impl Task {
    fn id(&self) -> &str {
        id(&self.registered)
    }
    fn name(&self) -> &str {
        self.definition
            .get("name")
            .and_then(Json::as_str)
            .expect("source metric")
    }
    fn operation(&self) -> &str {
        self.definition
            .get("operation")
            .and_then(Json::as_str)
            .expect("source operation")
    }
    fn json(&self) -> Json {
        Json::object(vec![
            ("task", self.registered.clone()),
            ("definition", self.definition.clone()),
            ("unit_index", Json::number(self.unit)),
            ("scenario", Json::string(&self.scenario)),
            ("replicate", Json::number(self.replicate)),
            ("operand_task", Json::string(&self.operand_task)),
            ("operand_type", self.operand_type.clone()),
            ("operand_edge", self.operand_edge.clone()),
            ("reference_edge", self.reference_edge.clone()),
            ("reference_task", self.reference_task.clone()),
            ("operand_grant", self.operand_grant.clone()),
            ("reference_grant", self.reference_grant.clone()),
            ("target", self.target.clone()),
            ("evaluation_revision", self.revision.clone()),
            ("contribution_key", Json::string(&self.contribution_key)),
        ])
    }
}
#[derive(Debug)]
struct ReductionRequest {
    scenario: String,
    definition: Json,
}
impl ReductionRequest {
    fn name(&self) -> &str {
        self.definition
            .get("name")
            .and_then(Json::as_str)
            .expect("checked request name")
    }
}

impl EvaluationStudy {
    fn coefficient_cells(&self) -> Result<Vec<Json>> {
        use regression_metrics::{Estimator, calculate, failure_rate};

        let mut cohorts: BTreeMap<(&str, &str), Vec<(usize, &Task)>> = BTreeMap::new();
        for (cursor, task) in self.plan.tasks.iter().enumerate() {
            cohorts
                .entry((&task.scenario, task.name()))
                .or_default()
                .push((cursor, task));
        }
        let mut cells = Vec::new();
        for request in &self.plan.coefficient_requests {
            let definition = &request.definition;
            let operation = text(definition, "operation")?;
            let target = text(definition, "target")?;
            let names = list(definition, "materializations")?;
            let selected = names
                .iter()
                .map(|name| {
                    let label = name.as_str().ok_or_else(|| {
                        EvaluationError::new(
                            "EVALUATION_DEPENDENCY",
                            "exact materialization label required",
                        )
                    })?;
                    cohorts
                        .get(&(request.scenario.as_str(), label))
                        .ok_or_else(|| {
                            EvaluationError::new(
                                "EVALUATION_DEPENDENCY",
                                "original coefficient cohort absent",
                            )
                        })
                })
                .collect::<Result<Vec<_>>>()?;
            let first = selected.first().ok_or_else(|| {
                EvaluationError::new(
                    "EVALUATION_DEPENDENCY",
                    "coefficient operand cohort required",
                )
            })?;
            let declared = first.len();
            let original = first[0].1;
            for group in &selected {
                require(
                    group.len() == declared
                        && group.iter().zip(*first).all(|((_, other), (_, primary))| {
                            other.unit == primary.unit
                                && other.replicate == primary.replicate
                                && other.target.get("identity").and_then(Json::as_str)
                                    == Some(target)
                        }),
                    "EVALUATION_PAIRED_COHORT",
                    "original coefficient cohorts differ in unit or target identity",
                )?;
            }
            let available_at = |index: usize, require_operand: bool| {
                selected.iter().all(|group| {
                    self.accepted
                        .get(group[index].0)
                        .is_some_and(|accept| !require_operand || accept.contribution.is_ok())
                })
            };
            let committed = (0..declared)
                .filter(|index| available_at(*index, false))
                .count();
            let available = (0..declared)
                .filter(|index| available_at(*index, true))
                .count();
            let complete = committed == declared;
            let gaussian =
                text(field(&original.target, "statistical_contract")?, "family")? == "Gaussian";
            let mut value = Json::Null;
            let mut uncertainty = Json::Null;
            let mut risk = Json::Null;
            let mut reason = "CompleteDeclaredEligibleCohort";
            let mut available_result = false;
            let mcse = operation == "mcse";
            if !complete {
                reason = "PendingEvaluation";
            } else if operation == "failure_rate" {
                let indicators = first
                    .iter()
                    .map(|(cursor, _)| match &self.accepted[*cursor].contribution {
                        Ok(_) => Some(0.0),
                        Err(("FIT_NO_FINITE_POISSON_MLE", _)) => Some(1.0),
                        Err(_) => None,
                    })
                    .collect::<Option<Vec<_>>>();
                match indicators.and_then(|values| failure_rate(&values).ok()) {
                    Some(rate) => {
                        available_result = true;
                        value = rate.json();
                    }
                    None => reason = "UnresolvedFailureClassification",
                }
            } else if !gaussian {
                reason = if mcse {
                    "no_registered_structured_uncertainty_model"
                } else {
                    "unconditional_finite_estimator_not_defined"
                };
            } else {
                let values = |group: &[(usize, &Task)]| {
                    group
                        .iter()
                        .map(|(cursor, _)| match &self.accepted[*cursor].contribution {
                            Ok(Value::Vector(v)) => <[f64; 2]>::try_from(v.as_slice()).ok(),
                            _ => None,
                        })
                        .collect::<Option<Vec<_>>>()
                };
                let groups = selected
                    .iter()
                    .map(|group| values(group))
                    .collect::<Option<Vec<_>>>();
                if let Some(groups) = groups {
                    let estimator = Estimator::parse(text(definition, "base_operation")?)
                        .ok_or_else(|| {
                            EvaluationError::new(
                                "EVALUATION_OPERATION",
                                "unregistered coefficient reduction",
                            )
                        })?;
                    match calculate(
                        estimator,
                        &groups[0],
                        groups.get(1).map(Vec::as_slice),
                        mcse,
                    ) {
                        Ok(result) => {
                            available_result = true;
                            value = result.value;
                            uncertainty = result.uncertainty;
                            risk = result.risk;
                        }
                        Err((code, _)) => reason = code,
                    }
                    let reductions = if self.validating_history {
                        &self.verified_snapshot_reductions
                    } else {
                        &self.snapshot_aggregate_reductions
                    };
                    reductions.set(reductions.get() + 1);
                } else {
                    reason = "UnavailableMandatoryContribution";
                }
            }
            let contributions = selected
                .iter()
                .map(|group| {
                    Json::Array(
                        group
                            .iter()
                            .map(|(cursor, task)| {
                                let commit =
                                    self.accepted.get(*cursor).map(|value| id(&value.commit));
                                Json::object(vec![
                                    ("unit_index", Json::number(task.unit)),
                                    ("task_identity", Json::string(task.id())),
                                    ("commit_identity", commit.map_or(Json::Null, Json::string)),
                                ])
                            })
                            .collect(),
                    )
                })
                .collect();
            let revision = identity::identify(
                "simlang/evaluation/coefficient-reduction/v1",
                &canonical(&Json::object(vec![
                    ("scenario", Json::string(&request.scenario)),
                    ("source", self.plan.report.clone()),
                    ("definition", definition.clone()),
                ])),
            )
            .map_err(|error| EvaluationError::new(error.code, error.message))?;
            cells.push(Json::object(vec![
                ("scenario", Json::string(&request.scenario)),
                ("evaluation_name", Json::string(request.name())),
                ("evaluation_revision", Json::string(revision.sha256)),
                ("operation", Json::string(operation)),
                ("population", Json::string("eligible")),
                (
                    "denominator_policy",
                    Json::string("complete_declared_eligible_cohort"),
                ),
                ("missing_operands", Json::string("withhold_point_estimate")),
                ("declared_units", Json::number(declared)),
                ("known_eligible", Json::number(declared)),
                ("known_ineligible", Json::number(0)),
                ("unknown_eligibility", Json::number(0)),
                ("available_operands", Json::number(available)),
                ("available_references", Json::number(declared)),
                ("committed_evaluations", Json::number(committed)),
                ("available_contributions", Json::number(available)),
                ("pending_evaluations", Json::number(declared - committed)),
                (
                    "unavailable_contributions",
                    Json::number(committed - available),
                ),
                (
                    "missing_mandatory_contributions",
                    Json::number(declared - available),
                ),
                (
                    "status",
                    Json::string(if available_result {
                        "Available"
                    } else {
                        "Withheld"
                    }),
                ),
                ("reason", Json::string(reason)),
                (
                    "denominator",
                    if available_result {
                        Json::number(declared)
                    } else {
                        Json::Null
                    },
                ),
                ("value", value.clone()),
                (
                    "uncertainty",
                    if mcse && available_result {
                        uncertainty
                    } else {
                        Json::string(if mcse { "Withheld" } else { "NotRequested" })
                    },
                ),
                ("mcse", if mcse { value } else { Json::Null }),
                ("nominal_calibration_qualified", Json::Bool(false)),
                ("target", Json::string(target)),
                (
                    "method_producers",
                    Json::Array(
                        selected
                            .iter()
                            .map(|group| {
                                child_identity(&group[0].1.definition, "producer_identity")
                            })
                            .collect(),
                    ),
                ),
                ("contribution_commits", Json::Array(contributions)),
                ("quadratic_risk", risk),
            ]));
        }
        Ok(cells)
    }
}

fn child_identity(descriptor: &Json, field: &str) -> Json {
    descriptor
        .get(field)
        .expect("checked producer identity")
        .clone()
}

#[derive(Debug)]
struct Plan {
    tasks: Vec<Task>,
    coefficient_requests: Vec<ReductionRequest>,
    inference_requests: Vec<ReductionRequest>,
    units: usize,
    report: Json,
    report_identity: String,
    snapshot_label: String,
    descriptor: Json,
    additional_records: usize,
    additional_history: usize,
}
fn derive(prepared: &PreparedSerial) -> Result<Plan> {
    let occurrence = prepared.evaluation_preparation();
    let document = occurrence.document();
    let scientific = field(document.scientific_descriptor(), "descriptor")?;
    let graph = field(scientific, "graph")?;
    let nodes: BTreeMap<_, _> = list(graph, "nodes")?
        .iter()
        .map(|n| Ok((text(n, "id")?, n)))
        .collect::<Result<_>>()?;
    let grants: BTreeMap<_, _> = list(graph, "grants")?
        .iter()
        .map(|g| Ok((text(g, "id")?, g)))
        .collect::<Result<_>>()?;
    let mut generators: Vec<_> = occurrence
        .tasks()
        .iter()
        .filter(|t| t.begin_eligible())
        .collect();
    generators.sort_by(|a, b| (a.scenario(), a.replicate()).cmp(&(b.scenario(), b.replicate())));
    let mut tasks = Vec::new();
    let mut coefficient_requests = Vec::new();
    let mut inference_requests = Vec::new();
    for scenario in list(scientific, "scenarios")? {
        for (key, requests) in [
            ("coefficient_reports", &mut coefficient_requests),
            ("inference_reports", &mut inference_requests),
        ] {
            if let Some(definitions) = scenario.get(key) {
                let definitions = definitions.as_array().ok_or_else(|| {
                    EvaluationError::new("EVALUATION_OPERATION", "source requests must form a list")
                })?;
                for definition in definitions {
                    requests.push(ReductionRequest {
                        scenario: text(scenario, "identity")?.to_owned(),
                        definition: definition.clone(),
                    });
                }
            }
        }
    }
    let mut seen = BTreeSet::new();
    for (unit, generator) in generators.iter().enumerate() {
        let scenario = list(scientific, "scenarios")?
            .iter()
            .find(|s| s.get("identity").and_then(Json::as_str) == Some(generator.scenario()))
            .ok_or_else(|| {
                EvaluationError::new("EVALUATION_SCENARIO", "registered scenario absent")
            })?;
        for definition in list(scenario, "evaluations")? {
            require(
                text(definition, "uncertainty")? == "none"
                    && text(definition, "population")? == "eligible"
                    && text(definition, "denominator_policy")?
                        == "complete_declared_eligible_cohort"
                    && text(definition, "missing_operands")? == "withhold_point_estimate",
                "EVALUATION_POLICY",
                "exact source complete-cohort metric profile required",
            )?;
            let operation = text(definition, "operation")?;
            require(
                matches!(
                    operation,
                    "bias"
                        | "rmse"
                        | "coverage"
                        | "coefficient_error"
                        | "inference_interval"
                        | "inference_decision"
                ),
                "EVALUATION_OPERATION",
                "only registered scalar metrics and ordered coefficient contributions are supported",
            )?;
            let logical = key(
                "evaluation",
                &[generator.scenario(), text(definition, "name")?],
            );
            let registered = occurrence
                .tasks()
                .iter()
                .find(|t| {
                    t.logical_node() == logical
                        && t.scenario() == generator.scenario()
                        && t.replicate() == generator.replicate()
                })
                .ok_or_else(|| {
                    EvaluationError::new("EVALUATION_TASK", "exact registered metric task absent")
                })?;
            require(
                seen.insert(registered.identity().to_owned()),
                "EVALUATION_DUPLICATE_TASK",
                "duplicate registered evaluation task",
            )?;
            let node = nodes.get(logical.as_str()).ok_or_else(|| {
                EvaluationError::new("EVALUATION_NODE", "exact metric node absent")
            })?;
            require(
                text(node, "operation")? == format!("metric.{operation}")
                    && list(node, "inputs")?.len() == 2,
                "EVALUATION_NODE",
                "metric operation and source graph differ",
            )?;
            let operand = list(node, "inputs")?
                .iter()
                .find(|e| e.get("name").and_then(Json::as_str) == Some("operand"))
                .ok_or_else(|| EvaluationError::new("EVALUATION_EDGE", "operand edge absent"))?;
            let reference = list(node, "inputs")?
                .iter()
                .find(|e| e.get("name").and_then(Json::as_str) == Some("reference"))
                .ok_or_else(|| EvaluationError::new("EVALUATION_EDGE", "reference edge absent"))?;
            let mut checked_grants = Vec::new();
            for (edge, purpose) in [(operand, "internal"), (reference, "reference")] {
                let grant = *grants.get(text(edge, "grant")?).ok_or_else(|| {
                    EvaluationError::new("EVALUATION_GRANT", "source grant absent")
                })?;
                require(
                    text(grant, "producer")? == text(edge, "producer")?
                        && text(grant, "port")? == text(edge, "port")?
                        && text(grant, "consumer")? == logical
                        && text(grant, "kind")? == purpose
                        && text(edge, "required_grant")? == purpose,
                    "EVALUATION_GRANT",
                    "exact producer/port/consumer/purpose grant required",
                )?;
                checked_grants.push(grant.clone());
            }
            let operand_node = *nodes.get(text(operand, "producer")?).ok_or_else(|| {
                EvaluationError::new("EVALUATION_OPERAND", "source operand node absent")
            })?;
            let outputs = list(operand_node, "outputs")?;
            require(
                outputs.len() == 1
                    && text(&outputs[0], "name")? == text(operand, "port")?
                    && field(&outputs[0], "type")? == field(operand, "type")?,
                "EVALUATION_TYPE",
                "source output port and edge type must agree",
            )?;
            let target = list(scenario, "targets")?
                .iter()
                .find(|t| t.get("identity") == definition.get("target"))
                .ok_or_else(|| {
                    EvaluationError::new("EVALUATION_TARGET", "nominal target absent")
                })?;
            let operand_type = field(operand, "type")?;
            require(
                field(operand_type, "target")? == field(target, "identity")?
                    && text(operand_type, "kind")?
                        == match operation {
                            "coverage" | "inference_interval" => "confidence_set",
                            "inference_decision" => "test_decision",
                            _ => "estimate",
                        },
                "EVALUATION_ROLE",
                "exact role and nominal target required",
            )?;
            if operation == "coefficient_error" {
                require(
                    text(operand_type, "domain")? == "Real"
                        && list(operand_type, "shape")? == [Json::number(2)]
                        && text(field(target, "statistical_contract")?, "role")?
                            == "regression_coefficients",
                    "EVALUATION_COEFFICIENT_CARRIER",
                    "exact ordered coefficient target and estimate carrier required",
                )?;
            }
            require(
                text(reference, "producer")?
                    == key("target", &[generator.scenario(), text(target, "name")?])
                    && text(reference, "port")? == "identity"
                    && field(field(reference, "type")?, "target")? == field(target, "identity")?,
                "EVALUATION_REFERENCE",
                "source reference association differs",
            )?;
            let original_operand = occurrence
                .tasks()
                .iter()
                .find(|t| {
                    t.logical_node() == text(operand, "producer").unwrap_or("")
                        && t.scenario() == generator.scenario()
                        && t.replicate() == generator.replicate()
                })
                .ok_or_else(|| {
                    EvaluationError::new(
                        "EVALUATION_OPERAND",
                        "same-unit original producer task absent",
                    )
                })?;
            let original_reference = occurrence
                .tasks()
                .iter()
                .find(|t| {
                    t.logical_node() == text(reference, "producer").unwrap_or("")
                        && t.scenario() == generator.scenario()
                        && t.replicate() == generator.replicate()
                })
                .ok_or_else(|| {
                    EvaluationError::new(
                        "EVALUATION_REFERENCE",
                        "same-unit original reference declaration task absent",
                    )
                })?;
            let revision = envelope(
                "simlang/evaluation/revision/v1",
                Json::object(vec![
                    (
                        "scientific_plan",
                        Json::string(document.plan().scientific_identity()),
                    ),
                    ("scenario", Json::string(generator.scenario())),
                    ("definition", definition.clone()),
                    ("node", (*node).clone()),
                    ("numerical_profile", Json::string(NUMERICAL_PROFILE)),
                ]),
            )?;
            let contribution_key = key(
                "contribution",
                &[
                    id(&revision),
                    generator.identity(),
                    if matches!(operation, "inference_interval" | "inference_decision") {
                        "registered_inference_contribution"
                    } else if operation == "coefficient_error" {
                        "ordered_coefficient_error"
                    } else {
                        "scalar_metric"
                    },
                ],
            );
            tasks.push(Task {
                registered: registered.evidence().clone(),
                definition: definition.clone(),
                unit: unit + 1,
                scenario: generator.scenario().to_owned(),
                replicate: generator.replicate() as usize,
                operand_task: original_operand.identity().to_owned(),
                operand_type: operand_type.clone(),
                operand_edge: operand.clone(),
                reference_edge: reference.clone(),
                reference_task: original_reference.evidence().clone(),
                operand_grant: checked_grants[0].clone(),
                reference_grant: checked_grants[1].clone(),
                target: target.clone(),
                revision,
                contribution_key,
            });
        }
    }
    require(
        !tasks.is_empty() && tasks.len() <= MAX_EVALUATION_TASKS,
        "EVALUATION_TASK_LIMIT",
        "complete evaluation roster must fit128 tasks",
    )?;
    require(
        occurrence
            .tasks()
            .iter()
            .filter(|t| t.operation().starts_with("metric."))
            .count()
            == tasks.len(),
        "EVALUATION_ROSTER",
        "every original metric task must be represented",
    )?;
    let report = document.report_descriptor().clone();
    let request = field(&report, "request")?;
    require(
        !matches!(request, Json::Null),
        "EVALUATION_REPORT_REQUIRED",
        "the selected study requires an exact source report request",
    )?;
    require(
        text(request, "store")? == occurrence.source_store(),
        "EVALUATION_REPORT_STORE",
        "source execution and report store must coincide",
    )?;
    let snapshot_label = text(request, "snapshot")?.to_owned();
    require(
        !snapshot_label.is_empty() && snapshot_label.len() <= crate::checked::MAX_ID_BYTES,
        "EVALUATION_SNAPSHOT_LABEL",
        "bounded source snapshot label required",
    )?;
    let additional_records = 2 + 3 * tasks.len() + generators.len() + MAX_SNAPSHOTS + MAX_REPORTS;
    let additional_history = additional_records * occurrence::MAX_REGISTRATION_BYTES;
    let descriptor = envelope(
        "simlang/evaluation/plan/v1",
        Json::object(vec![
            ("schema", Json::string("SimLang-EvaluationPlan-v1")),
            ("profile", Json::string(PROFILE_ID)),
            ("numerical_profile", Json::string(NUMERICAL_PROFILE)),
            ("preparation_identity", Json::string(occurrence.identity())),
            ("source_identity", Json::string(document.source_identity())),
            (
                "scientific_plan_identity",
                Json::string(document.plan().scientific_identity()),
            ),
            (
                "binding_identity",
                Json::string(document.binding_identity()),
            ),
            (
                "report_request_identity",
                Json::string(document.report_request_identity()),
            ),
            ("report_request", report.clone()),
            ("snapshot_label", Json::string(&snapshot_label)),
            ("unit_count", Json::number(generators.len())),
            ("evaluation_task_count", Json::number(tasks.len())),
            ("evaluation_order", strings(tasks.iter().map(Task::id))),
            ("tasks", Json::Array(tasks.iter().map(Task::json).collect())),
            ("uncertainty", Json::string("none")),
            (
                "numerical_limits",
                Json::object(vec![
                    (
                        "maximum_contribution_count",
                        Json::number(serial::MAX_UNITS),
                    ),
                    ("accumulator_limbs", Json::number(LIMBS)),
                    ("limb_bits", Json::number(64)),
                    ("accumulator_capacity_bits", Json::number(64 * LIMBS)),
                    ("maximum_finite_cohort_sum_bits", Json::number(2102)),
                    ("common_dyadic_scale", Json::string("2^-1074")),
                    (
                        "mean_rounding",
                        Json::string(
                            "nearest_even_of_exact_sum_of_represented_inputs_divided_by_count",
                        ),
                    ),
                    ("zero_policy", Json::string("canonical_positive_zero")),
                    (
                        "error_factor_policy",
                        Json::string(
                            "binary64_subtraction_of_represented_estimate_and_exact_represented_reference",
                        ),
                    ),
                    (
                        "rmse_policy",
                        Json::string(
                            "max_abs_error_times_sqrt_exact_mean_of_represented_normalized_squares",
                        ),
                    ),
                ]),
            ),
            ("max_snapshots", Json::number(MAX_SNAPSHOTS)),
            ("max_reports", Json::number(MAX_REPORTS)),
            (
                "additional_retained_records",
                Json::number(additional_records),
            ),
            ("additional_history_bytes", Json::number(additional_history)),
            (
                "partial_snapshot_profile",
                Json::string("complete_producers_then_acknowledged_evaluation_prefix"),
            ),
            ("resume_authorized", Json::Bool(false)),
        ]),
    )?;
    Ok(Plan {
        tasks,
        coefficient_requests,
        inference_requests,
        units: generators.len(),
        report,
        report_identity: document.report_request_identity().to_owned(),
        snapshot_label,
        descriptor,
        additional_records,
        additional_history,
    })
}

#[derive(Debug)]
pub struct PreparedEvaluation {
    producer: PreparedSerial,
    plan: Plan,
    metadata_admission: Json,
}
pub fn prepare(
    document: &VerifiedDocument,
    options: OccurrenceOptions,
) -> Result<PreparedEvaluation> {
    let producer = serial::prepare(document, options)?;
    let plan = derive(&producer).map_err(|error| {
        if error.code == "EVALUATION_RECORD_LIMIT" {
            EvaluationError::new(error.code, format!("evaluation plan: {}", error.message))
        } else {
            error
        }
    })?;
    producer.evaluation_resource_admission(plan.additional_records, plan.additional_history)?;
    let metadata_admission = metadata_preflight(&producer, &plan)?;
    Ok(PreparedEvaluation {
        producer,
        plan,
        metadata_admission,
    })
}
#[derive(Clone, Copy)]
enum RecoveryScope {
    Auto,
    Unstarted,
    ProducerPrefix,
    EvaluationHistory,
}

impl PreparedEvaluation {
    pub fn to_json(&self) -> String {
        self.plan.descriptor.render()
    }
    pub fn evaluation_task_count(&self) -> usize {
        self.plan.tasks.len()
    }
    pub fn resource_json(&self) -> Result<String> {
        Ok(self
            .producer
            .evaluation_resource_admission(
                self.plan.additional_records,
                self.plan.additional_history,
            )?
            .render())
    }
    pub fn create_under_root(self, root: &Path) -> Result<EvaluationStudy> {
        self.create_under_root_at_fault(root, 0)
    }
    fn create_under_root_at_fault(self, root: &Path, fault: u8) -> Result<EvaluationStudy> {
        let resources = self.producer.evaluation_resource_admission(
            self.plan.additional_records,
            self.plan.additional_history,
        )?;
        let plan_json = self.bound_plan_record(&resources)?;
        let mut producer = self.producer.create_under_root(root)?;
        producer.evaluation_publish(PLAN_FILE, plan_json.render(), fault)?;
        Ok(EvaluationStudy::with_plan(
            producer, self.plan, plan_json, resources,
        ))
    }

    fn bound_plan_record(&self, resources: &Json) -> Result<Json> {
        envelope(
            "simlang/evaluation/bound-plan/v1",
            Json::object(vec![
                ("schema", Json::string("SimLang-BoundEvaluationPlan-v1")),
                ("plan", self.plan.descriptor.clone()),
                ("resource_admission", resources.clone()),
                ("metadata_admission", self.metadata_admission.clone()),
            ]),
        )
    }

    fn recover_original_producers(
        self,
        source: &Path,
        root: &Path,
        selected_study: Option<&str>,
        scope: RecoveryScope,
    ) -> Result<EvaluationStudy> {
        let mut original = self.producer.open_original_registration(root)?;
        let scope = match scope {
            RecoveryScope::Auto => {
                if original
                    .contains_original_name(REGISTRATION_FILE)
                    .map_err(serial::SerialError::from)?
                {
                    RecoveryScope::EvaluationHistory
                } else if original
                    .contains_original_name("UNIT-000001-RECONCILIATION.json")
                    .map_err(serial::SerialError::from)?
                {
                    RecoveryScope::ProducerPrefix
                } else {
                    RecoveryScope::Unstarted
                }
            }
            explicit => explicit,
        };
        let restore_evaluation = matches!(scope, RecoveryScope::EvaluationHistory);
        let has_reconciled_units = !matches!(scope, RecoveryScope::Unstarted);
        let original_plan = original
            .retain_metadata(PLAN_FILE)
            .map_err(serial::SerialError::from)?;
        let historical_resources =
            field(field(&original_plan, "descriptor")?, "resource_admission")?;
        let historical_witness = field(historical_resources, "descriptor_admission")?;
        let resources = self.producer.evaluation_resources(
            self.plan.additional_records,
            self.plan.additional_history,
            Some(historical_witness),
        )?;
        require(
            original_plan.render() == self.bound_plan_record(&resources)?.render(),
            "RECOVERY_EVALUATION_PLAN",
            "original evaluation plan differs from the independently checked source and resource contract",
        )?;
        let history = if restore_evaluation {
            Some(OriginalEvaluationHistory::read(&mut original, &self.plan)?)
        } else {
            None
        };
        let recovery_records = if has_reconciled_units {
            2 * (self.producer.unit_count() + 2)
                + history
                    .as_ref()
                    .map_or(0, |history| history.recovery_records)
        } else {
            2
        };
        self.producer.evaluation_resource_admission(
            self.plan.additional_records + recovery_records,
            self.plan.additional_history + recovery_records * 16_384,
        )?;
        let mut producer = self.producer.reconstruct_unstarted(original)?;
        if has_reconciled_units {
            producer.restore_reconciled_prefix(source, selected_study, history.is_some())?;
        } else {
            producer.activate_unstarted_recovery(source, selected_study)?;
        }
        let mut recovered =
            EvaluationStudy::with_plan(producer, self.plan, original_plan, resources);
        if let Some(history) = history {
            recovered.restore_evaluation_history(source, selected_study, history)?;
        }
        Ok(recovered)
    }
}

/// Select and verify the original native scientific frontier under exclusive
/// custody. Inventory may select a verifier, but only its native checks can
/// return an owner that can continue an unstarted task.
pub fn recover_original(
    source: &Path,
    root: &Path,
    selected_study: Option<&str>,
    options: OccurrenceOptions,
) -> Result<EvaluationStudy> {
    let document = crate::occurrence::checked_recovery_source(source, selected_study)
        .map_err(serial::SerialError::from)?;
    prepare(&document, options)?.recover_original_producers(
        source,
        root,
        selected_study,
        RecoveryScope::Auto,
    )
}

/// Restore the exact original schedule and assessment plan before any
/// scientific task has begun. The returned native owner dispatches through the
/// same serial and evaluation services as a fresh controller.
pub fn recover_unstarted_original(
    source: &Path,
    root: &Path,
    selected_study: Option<&str>,
    options: OccurrenceOptions,
) -> Result<EvaluationStudy> {
    let document = crate::occurrence::checked_recovery_source(source, selected_study)
        .map_err(serial::SerialError::from)?;
    prepare(&document, options)?.recover_original_producers(
        source,
        root,
        selected_study,
        RecoveryScope::Unstarted,
    )
}

/// Recover an original producer prefix that has durable, source-verified unit
/// reconciliation records. The next genuinely unstarted task is dispatched
/// through the existing serial controller. Evaluation must be unstarted.
pub fn recover_reconciled_original(
    source: &Path,
    root: &Path,
    selected_study: Option<&str>,
    options: OccurrenceOptions,
) -> Result<EvaluationStudy> {
    let document = crate::occurrence::checked_recovery_source(source, selected_study)
        .map_err(serial::SerialError::from)?;
    prepare(&document, options)?.recover_original_producers(
        source,
        root,
        selected_study,
        RecoveryScope::ProducerPrefix,
    )
}

/// Restore original producer and evaluation custody, including immutable
/// snapshots and reports. A final bare scientific COMMIT without a proven
/// successor is held under the native process-loss policy.
pub fn recover_original_evaluation(
    source: &Path,
    root: &Path,
    selected_study: Option<&str>,
    options: OccurrenceOptions,
) -> Result<EvaluationStudy> {
    let document = crate::occurrence::checked_recovery_source(source, selected_study)
        .map_err(serial::SerialError::from)?;
    prepare(&document, options)?.recover_original_producers(
        source,
        root,
        selected_study,
        RecoveryScope::EvaluationHistory,
    )
}

enum OriginalEvaluationEvent {
    Registration,
    Task(usize),
    UnitClosure(usize),
    Snapshot,
    Report(String),
}

struct OriginalEvaluationHistory {
    events: Vec<(usize, usize, OriginalEvaluationEvent)>,
    last_ordinal: usize,
    recovery_records: usize,
}

impl OriginalEvaluationHistory {
    fn read(original: &mut crate::occurrence::OriginalRegistration, plan: &Plan) -> Result<Self> {
        fn occupied(
            original: &crate::occurrence::OriginalRegistration,
            name: &str,
        ) -> Result<bool> {
            Ok(original
                .contains_original_name(name)
                .map_err(serial::SerialError::from)?)
        }
        fn read(
            original: &mut crate::occurrence::OriginalRegistration,
            name: &str,
        ) -> Result<Json> {
            Ok(original
                .retain_metadata(name)
                .map_err(serial::SerialError::from)?)
        }
        let ordinal = |record: &Json| -> Result<usize> {
            // At most one two-event recovery transition can follow each
            // original event. Bounds include initial and producer metadata.
            let (producer_tasks, units) = if plan.units == serial::REGRESSION_UNITS {
                (
                    serial::REGRESSION_EXECUTABLE_TASKS,
                    serial::REGRESSION_UNITS,
                )
            } else {
                (serial::MAX_EXECUTABLE_TASKS, serial::MAX_UNITS)
            };
            let original_events = 2 * (producer_tasks + MAX_EVALUATION_TASKS)
                + 2 * units
                + MAX_SNAPSHOTS
                + MAX_REPORTS
                + 2;
            field(field(record, "descriptor")?, "event_ordinal")?
                .as_number()
                .filter(|ordinal| (1..=3 * original_events + 2).contains(ordinal))
                .ok_or_else(|| {
                    EvaluationError::new(
                        "RECOVERY_EVALUATION_ORDINAL",
                        "original evaluation event ordinal is outside the bounded native profile",
                    )
                })
        };
        fn retain_pair(
            original: &mut crate::occurrence::OriginalRegistration,
            predecessor: usize,
            required: bool,
        ) -> Result<()> {
            for name in [
                format!("RECOVERY-{:06}-INTENT.json", predecessor + 1),
                format!("RECOVERY-{:06}-COMMIT.json", predecessor + 2),
            ] {
                if required || occupied(original, &name)? {
                    read(original, &name)?;
                }
            }
            Ok(())
        }

        let registered = ordinal(&read(original, REGISTRATION_FILE)?)?;
        let mut events = vec![(
            registered,
            registered,
            OriginalEvaluationEvent::Registration,
        )];
        for index in 1..=plan.tasks.len() {
            let prefix = format!("EVALUATION-{index:06}-");
            let commit_name = format!("{prefix}COMMIT.json");
            if !occupied(original, &commit_name)? {
                break;
            }
            let begin = ordinal(&read(original, &format!("{prefix}BEGIN.json"))?)?;
            let commit = ordinal(&read(original, &commit_name)?)?;
            read(original, &format!("{prefix}CANDIDATE.json"))?;
            require(
                commit == begin + 1,
                "RECOVERY_EVALUATION_ORDINAL",
                "an original evaluation commit must immediately follow its own BEGIN",
            )?;
            events.push((begin, commit, OriginalEvaluationEvent::Task(index)));
        }
        for unit in 1..=plan.units {
            let name = format!("UNIT-{unit:06}-EVALUATION-CLOSURE.json");
            if occupied(original, &name)? {
                let ordinal = ordinal(&read(original, &name)?)?;
                events.push((ordinal, ordinal, OriginalEvaluationEvent::UnitClosure(unit)));
            }
        }
        for version in 1..=MAX_SNAPSHOTS {
            let name = format!("SNAPSHOT-{version:06}.json");
            if occupied(original, &name)? {
                let ordinal = ordinal(&read(original, &name)?)?;
                events.push((ordinal, ordinal, OriginalEvaluationEvent::Snapshot));
            }
        }
        for version in 1..=MAX_REPORTS {
            let name = format!("REPORT-{version:06}.json");
            if occupied(original, &name)? {
                let record = read(original, &name)?;
                let ordinal = ordinal(&record)?;
                let snapshot = text(field(&record, "descriptor")?, "snapshot_identity")?.to_owned();
                events.push((ordinal, ordinal, OriginalEvaluationEvent::Report(snapshot)));
            }
        }
        events.sort_by_key(|event| event.0);
        require(
            matches!(
                events.first(),
                Some((_, _, OriginalEvaluationEvent::Registration))
            ),
            "RECOVERY_EVALUATION_ORDER",
            "original evaluation registration must precede all retained evaluation evidence",
        )?;
        let mut previous = registered;
        let mut recovery_records = 2;
        for (begin, end, _) in events.iter().skip(1) {
            if *begin == previous + 3 {
                retain_pair(original, previous, true)?;
                recovery_records += 2;
            } else {
                require(
                    *begin == previous + 1,
                    "RECOVERY_EVALUATION_ORDER",
                    "original evaluation events contain an unexplained gap or duplicate ordinal",
                )?;
            }
            previous = *end;
        }
        require(
            !matches!(
                events.last(),
                Some((_, _, OriginalEvaluationEvent::Task(_)))
            ),
            "RECOVERY_EVALUATION_DURABILITY",
            "a final evaluation COMMIT requires independently verified successor evidence",
        )?;
        retain_pair(original, previous, false)?;
        Ok(Self {
            events,
            last_ordinal: previous,
            recovery_records,
        })
    }
}

impl EvaluationStudy {
    fn with_plan(producer: SerialStudy, plan: Plan, plan_record: Json, resources: Json) -> Self {
        let owner_identity = producer.evaluation_owner_identity().to_owned();
        Self {
            owner_identity,
            producer,
            plan,
            plan_record,
            resources,
            registration: None,
            accepted: Vec::new(),
            active: None,
            closures: Vec::new(),
            snapshots: Vec::new(),
            reports: Vec::new(),
            ordinal: 0,
            tip: String::new(),
            materialization_revision: 0,
            held: RefCell::new(None),
            begins: 0,
            invocations: 0,
            snapshot_aggregate_reductions: Cell::new(0),
            validating_history: false,
            verified_original_evaluations: 0,
            verified_snapshot_reductions: Cell::new(0),
            candidates: 0,
            commits: 0,
            replays: 0,
            seal_replays: 0,
            report_replays: 0,
            closure_replays: 0,
            publication_unconfirmed: false,
            pending_record: None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EvaluationRequest {
    owner: String,
    plan: String,
    cursor: usize,
    task: String,
}
impl EvaluationRequest {
    pub fn cursor(&self) -> usize {
        self.cursor
    }
    pub fn task_identity(&self) -> &str {
        &self.task
    }
    pub fn to_json(&self) -> String {
        self.json().render()
    }
    fn json(&self) -> Json {
        Json::object(vec![
            ("owner", Json::string(&self.owner)),
            ("evaluation_plan", Json::string(&self.plan)),
            ("cursor", Json::number(self.cursor)),
            ("task_identity", Json::string(&self.task)),
        ])
    }
}
#[derive(Debug, Clone)]
struct Accepted {
    request: EvaluationRequest,
    begin: Json,
    candidate: Json,
    commit: Json,
    contribution: Numeric,
}
impl Accepted {
    fn json(&self) -> Json {
        Json::object(vec![
            ("request", self.request.json()),
            ("begin", self.begin.clone()),
            ("candidate", self.candidate.clone()),
            ("commit", self.commit.clone()),
        ])
    }
}
#[derive(Debug)]
struct Active {
    request: EvaluationRequest,
    begin: Json,
    candidate: Option<Json>,
    phase: &'static str,
}
impl Active {
    fn json(&self) -> Json {
        Json::object(vec![
            ("request", self.request.json()),
            ("begin", self.begin.clone()),
            ("candidate", self.candidate.clone().unwrap_or(Json::Null)),
            ("phase", Json::string(self.phase)),
        ])
    }
}
/// An original, immutable selection. Inspection bytes never construct this type.
#[derive(Debug, Clone)]
pub struct Snapshot {
    owner: String,
    revision: usize,
    version: usize,
    record: Json,
}
impl Snapshot {
    pub fn to_json(&self) -> String {
        self.record.render()
    }
    pub fn identity(&self) -> &str {
        id(&self.record)
    }
    pub fn version(&self) -> usize {
        self.version
    }
}
/// A source-requested aggregate projection of one original immutable snapshot.
#[derive(Debug, Clone)]
pub struct Report {
    owner: String,
    snapshot: String,
    revision: usize,
    version: usize,
    record: Json,
}
impl Report {
    pub fn to_json(&self) -> String {
        self.record.render()
    }
    pub fn identity(&self) -> &str {
        id(&self.record)
    }
    pub fn snapshot_identity(&self) -> &str {
        &self.snapshot
    }
}
#[derive(Debug)]
pub struct EvaluationStudy {
    owner_identity: String,
    producer: SerialStudy,
    plan: Plan,
    plan_record: Json,
    resources: Json,
    registration: Option<Json>,
    accepted: Vec<Accepted>,
    active: Option<Active>,
    closures: Vec<Json>,
    snapshots: Vec<Snapshot>,
    reports: Vec<Report>,
    ordinal: usize,
    tip: String,
    materialization_revision: usize,
    held: RefCell<Option<String>>,
    begins: usize,
    invocations: usize,
    snapshot_aggregate_reductions: Cell<usize>,
    validating_history: bool,
    verified_original_evaluations: usize,
    verified_snapshot_reductions: Cell<usize>,
    candidates: usize,
    commits: usize,
    replays: usize,
    seal_replays: usize,
    report_replays: usize,
    closure_replays: usize,
    publication_unconfirmed: bool,
    pending_record: Option<Json>,
}
impl EvaluationStudy {
    fn restore_evaluation_history(
        &mut self,
        source: &Path,
        selected_study: Option<&str>,
        history: OriginalEvaluationHistory,
    ) -> Result<()> {
        self.validating_history = true;
        for (begin, end, event) in history.events {
            if self.registration.is_some() && begin == self.ordinal + 3 {
                self.tip = self
                    .producer
                    .verify_evaluation_recovery_predecessor(self.ordinal, &self.tip)?;
                self.ordinal += 2;
            }
            match event {
                OriginalEvaluationEvent::Registration => self.register()?,
                OriginalEvaluationEvent::Task(index) => {
                    let request = self
                        .next_request()?
                        .filter(|request| request.cursor == index)
                        .ok_or_else(|| {
                            EvaluationError::new(
                                "RECOVERY_EVALUATION_ORDER",
                                "retained task is not in the original evaluation prefix",
                            )
                        })?;
                    self.evaluate(&request)?;
                }
                OriginalEvaluationEvent::UnitClosure(unit) => {
                    self.close_unit(unit)?;
                }
                OriginalEvaluationEvent::Snapshot => {
                    self.seal()?;
                }
                OriginalEvaluationEvent::Report(identity) => {
                    let snapshot = self
                        .snapshots
                        .iter()
                        .find(|snapshot| snapshot.identity() == identity)
                        .ok_or_else(|| {
                            EvaluationError::new(
                                "RECOVERY_REPORT_SNAPSHOT",
                                "original report has no verified native snapshot",
                            )
                        })?
                        .clone();
                    let report = self.report(&snapshot)?;
                    self.verify_report(&report)?;
                }
            }
            require(
                self.ordinal == end,
                "RECOVERY_EVALUATION_ORDINAL",
                "verified evaluation did not end at its original event ordinal",
            )?;
        }
        require(
            self.ordinal == history.last_ordinal,
            "RECOVERY_EVALUATION_ORDINAL",
            "retained evaluation frontier differs from its verified event chain",
        )?;
        let (ordinal, receipt) = self.producer.activate_recovered_evaluation(
            source,
            selected_study,
            self.ordinal,
            &self.tip,
        )?;
        self.ordinal = ordinal;
        self.tip = receipt.identity().to_owned();
        self.validating_history = false;
        Ok(())
    }

    pub fn path(&self) -> &Path {
        self.producer.path()
    }
    pub fn producer(&self) -> &SerialStudy {
        &self.producer
    }
    pub fn producer_mut(&mut self) -> Result<ProducerPhase<'_>> {
        self.checked()?;
        if self.registration.is_some() {
            return Err(self.bind(EvaluationError::new(
                "EVALUATION_PRODUCER_PHASE_CLOSED",
                "producer mutation is closed after evaluation registration",
            )));
        }
        Ok(ProducerPhase {
            producer: &mut self.producer,
        })
    }
    pub fn prepared_json(&self) -> String {
        self.plan_record.render()
    }
    pub fn evaluation_tasks(&self) -> Vec<&str> {
        self.plan.tasks.iter().map(Task::id).collect()
    }
    pub fn evaluation_task_count(&self) -> usize {
        self.plan.tasks.len()
    }
    pub fn completed_evaluations(&self) -> usize {
        self.accepted.len()
    }
    pub fn completed_units(&self) -> usize {
        self.closures.len()
    }
    fn owner(&self) -> String {
        self.owner_identity.clone()
    }
    fn bind(&self, mut error: EvaluationError) -> EvaluationError {
        error.store_accessed = true;
        error.audit = Some(self.audit(false));
        error
    }
    fn hold(&self, reason: &str) {
        if self.held.borrow().is_none() {
            *self.held.borrow_mut() = Some(reason.to_owned());
        }
        self.producer.evaluation_hold(reason);
    }
    fn checked(&self) -> Result<()> {
        if self.producer.evaluation_owner_identity() != self.owner_identity {
            return Err(self.bind(EvaluationError::new(
                "EVALUATION_OWNER_MISMATCH",
                "the producer controller is not the original evaluation owner",
            )));
        }
        if let Some(reason) = self.held.borrow().clone() {
            return Err(self.bind(EvaluationError::new(
                "EVALUATION_OWNER_HELD",
                format!("original owner remains held: {reason}"),
            )));
        }
        self.producer.evaluation_check().map_err(|e| {
            self.hold(e.code);
            self.bind(e.into())
        })
    }
    fn ready(&self) -> Result<(Json, usize, String)> {
        self.checked()?;
        self.producer
            .evaluation_base()
            .map_err(|e| self.bind(e.into()))
    }
    fn publish(&mut self, name: &str, record: &Json, fault: u8) -> Result<()> {
        let bytes = bounded(record).map_err(|e| self.bind(e))?;
        if self.validating_history {
            return Ok(self
                .producer
                .verify_retained_evaluation_record(name, &bytes)?);
        }
        self.pending_record = Some(Json::object(vec![
            ("file", Json::string(name)),
            ("record", record.clone()),
        ]));
        match self.producer.evaluation_publish(name, bytes, fault) {
            Ok(()) => {
                self.pending_record = None;
                Ok(())
            }
            Err(e) => {
                self.publication_unconfirmed = true;
                self.hold(e.code);
                Err(self.bind(e.into()))
            }
        }
    }
    fn event(&self, schema: &str, mut fields: Vec<(&str, Json)>) -> Result<Json> {
        let mut core = vec![
            ("schema", Json::string(schema)),
            ("profile", Json::string(PROFILE_ID)),
            ("evaluation_plan", Json::string(id(&self.plan_record))),
            ("event_ordinal", Json::number(self.ordinal + 1)),
            ("predecessor", Json::string(&self.tip)),
        ];
        core.append(&mut fields);
        envelope(
            &format!("simlang/evaluation/{schema}/v1"),
            Json::object(core),
        )
    }
    fn advance_event(&mut self, record: &Json) {
        self.ordinal += 1;
        self.tip = id(record).to_owned();
    }
    fn register(&mut self) -> Result<()> {
        let (base, ordinal, tip) = self.ready()?;
        if self.registration.is_some() {
            return Ok(());
        }
        self.ordinal = ordinal;
        self.tip = tip;
        let record = self.event(
            "EvaluationRegistration",
            vec![
                ("producer_reconciliation", base),
                (
                    "binding_identity",
                    Json::string(self.producer.evaluation_document().binding_identity()),
                ),
                (
                    "evaluation_order",
                    strings(self.plan.tasks.iter().map(Task::id)),
                ),
                ("unit_count", Json::number(self.plan.units)),
                ("evaluation_task_count", Json::number(self.plan.tasks.len())),
                (
                    "partial_snapshot_profile",
                    Json::string("complete_producers_then_acknowledged_evaluation_prefix"),
                ),
            ],
        )?;
        self.publish(REGISTRATION_FILE, &record, 0)?;
        self.advance_event(&record);
        self.registration = Some(record);
        Ok(())
    }
    pub fn request_task(&self, task: &str) -> Result<EvaluationRequest> {
        self.ready()?;
        let cursor = self
            .plan
            .tasks
            .iter()
            .position(|t| t.id() == task)
            .ok_or_else(|| {
                self.bind(EvaluationError::new(
                    "EVALUATION_TASK_SCOPE",
                    "task must belong to the exact original metric roster",
                ))
            })?;
        Ok(EvaluationRequest {
            owner: self.owner(),
            plan: id(&self.plan_record).to_owned(),
            cursor: cursor + 1,
            task: task.to_owned(),
        })
    }
    pub fn next_request(&self) -> Result<Option<EvaluationRequest>> {
        self.ready()?;
        self.plan
            .tasks
            .get(self.accepted.len())
            .map(|t| self.request_task(t.id()))
            .transpose()
    }
    pub fn evaluate(&mut self, request: &EvaluationRequest) -> Result<String> {
        self.evaluate_at_fault(request, 0)
    }
    fn evaluate_at_fault(&mut self, request: &EvaluationRequest, fault: u8) -> Result<String> {
        let result = self.evaluate_inner(request, fault);
        result.map_err(|e| {
            if self.active.is_some() {
                self.hold(e.code);
            }
            self.bind(e)
        })
    }
    fn evaluate_inner(&mut self, request: &EvaluationRequest, fault: u8) -> Result<String> {
        self.ready()?;
        require(
            request.owner == self.owner() && request.plan == id(&self.plan_record),
            "EVALUATION_FOREIGN_REQUEST",
            "request must come from this exact original live owner",
        )?;
        let task = self
            .plan
            .tasks
            .get(request.cursor.saturating_sub(1))
            .filter(|t| request.cursor > 0 && t.id() == request.task)
            .ok_or_else(|| {
                EvaluationError::new(
                    "EVALUATION_TASK_SCOPE",
                    "request is outside the exact original roster",
                )
            })?
            .clone();
        if let Some(accepted) = self.accepted.get(request.cursor - 1) {
            require(
                accepted.request == *request,
                "EVALUATION_REPLAY_CONFLICT",
                "replay must select the exact original evaluation request",
            )?;
            self.replays += 1;
            return Ok(accepted.commit.render());
        }
        require(
            self.active.is_none(),
            "EVALUATION_ATTEMPT_UNRESOLVED",
            "an unresolved evaluation prevents further dispatch",
        )?;
        require(
            request.cursor == self.accepted.len() + 1,
            "EVALUATION_TASK_ORDER",
            "evaluation dispatch must follow the exact registered order",
        )?;
        require(
            self.pending_unit_closure().is_none(),
            "EVALUATION_UNIT_CLOSURE_REQUIRED",
            "publish the completed original unit closure before the next dispatch",
        )?;
        self.register()?;
        let operand = self.producer.evaluation_operand(&task.operand_task)?;
        let reference = reference(&task.target)?;
        let selection = operand_selection(&task, &operand, &reference);
        let begin = self.event(
            "EvaluationBEGIN",
            vec![
                ("request", request.json()),
                ("task_identity", Json::string(task.id())),
                ("evaluation_revision", Json::string(id(&task.revision))),
                ("contribution_key", Json::string(&task.contribution_key)),
                ("attempt", Json::number(1)),
                ("selection", selection.clone()),
            ],
        )?;
        self.active = Some(Active {
            request: request.clone(),
            begin: begin.clone(),
            candidate: None,
            phase: "BeginPublicationPending",
        });
        self.publish(
            &format!("EVALUATION-{:06}-BEGIN.json", request.cursor),
            &begin,
            if fault <= 3 { fault } else { 0 },
        )?;
        self.advance_event(&begin);
        self.begins += 1;
        self.active.as_mut().expect("original attempt").phase = if self.validating_history {
            "VerifyingOriginal"
        } else {
            "Invoking"
        };
        self.checked()?;
        if self.validating_history {
            self.verified_original_evaluations += 1;
        } else {
            self.invocations += 1;
        }
        let contribution = contribute(&task, &operand, &reference);
        let candidate = envelope(
            "simlang/evaluation/candidate/v1",
            Json::object(vec![
                ("schema", Json::string("SimLang-EvaluationCandidate-v1")),
                ("profile", Json::string(PROFILE_ID)),
                ("numerical_profile", Json::string(NUMERICAL_PROFILE)),
                ("evaluation_plan", Json::string(id(&self.plan_record))),
                ("request", request.json()),
                ("begin_identity", Json::string(id(&begin))),
                ("task_identity", Json::string(task.id())),
                ("unit_index", Json::number(task.unit)),
                ("scenario", Json::string(&task.scenario)),
                ("replicate", Json::number(task.replicate)),
                ("evaluation_revision", Json::string(id(&task.revision))),
                ("contribution_key", Json::string(&task.contribution_key)),
                (
                    "contribution_role",
                    Json::string(match task.operation() {
                        "coverage" => "closed_interval_membership",
                        "coefficient_error" => "ordered_coefficient_error",
                        "inference_interval" | "inference_decision" => {
                            "registered_inference_contribution"
                        }
                        _ => "signed_error_factor",
                    }),
                ),
                ("selection", selection),
                ("eligibility", Json::string("Eligible")),
                ("result", numeric_json(&contribution)),
                ("primitive_words_consumed", Json::number(0)),
                ("method_invocations", Json::number(0)),
            ]),
        )?;
        self.candidates += 1;
        let active = self.active.as_mut().expect("original attempt");
        active.candidate = Some(candidate.clone());
        active.phase = "CandidatePublicationPending";
        self.publish(
            &format!("EVALUATION-{:06}-CANDIDATE.json", request.cursor),
            &candidate,
            if (4..=6).contains(&fault) {
                fault - 3
            } else {
                0
            },
        )?;
        self.checked()?;
        let commit = self.event(
            "EvaluationCOMMIT",
            vec![
                ("request", request.json()),
                ("task_identity", Json::string(task.id())),
                ("begin_identity", Json::string(id(&begin))),
                ("candidate_identity", Json::string(id(&candidate))),
                ("contribution_key", Json::string(&task.contribution_key)),
                ("evaluation_revision", Json::string(id(&task.revision))),
                ("result", numeric_json(&contribution)),
                ("eligibility", Json::string("Eligible")),
                (
                    "materialization_revision",
                    Json::number(self.materialization_revision + 1),
                ),
                ("acknowledged_original_version", Json::Bool(true)),
            ],
        )?;
        self.active.as_mut().expect("original attempt").phase = "CommitPublicationPending";
        self.publish(
            &format!("EVALUATION-{:06}-COMMIT.json", request.cursor),
            &commit,
            if (7..=9).contains(&fault) {
                fault - 6
            } else {
                0
            },
        )?;
        self.advance_event(&commit);
        self.commits += 1;
        self.materialization_revision += 1;
        let result = commit.render();
        self.accepted.push(Accepted {
            request: request.clone(),
            begin,
            candidate,
            commit,
            contribution,
        });
        self.active = None;
        Ok(result)
    }
    pub fn pending_unit_closure(&self) -> Option<usize> {
        let unit = self.closures.len() + 1;
        if self.active.is_none()
            && unit <= self.plan.units
            && self
                .plan
                .tasks
                .iter()
                .enumerate()
                .filter(|(_, t)| t.unit == unit)
                .all(|(i, _)| i < self.accepted.len())
        {
            Some(unit)
        } else {
            None
        }
    }
    pub fn close_unit(&mut self, unit: usize) -> Result<String> {
        self.close_unit_at_fault(unit, 0)
    }
    fn close_unit_at_fault(&mut self, unit: usize, fault: u8) -> Result<String> {
        let result = self.close_unit_inner(unit, fault);
        result.map_err(|e| self.bind(e))
    }
    fn close_unit_inner(&mut self, unit: usize, fault: u8) -> Result<String> {
        let (producer_cut, _, _) = self.ready()?;
        require(
            unit > 0 && unit <= self.plan.units,
            "EVALUATION_UNIT_SCOPE",
            "unit closure must select an original unit",
        )?;
        if let Some(record) = self.closures.get(unit - 1) {
            self.closure_replays += 1;
            return Ok(record.render());
        }
        require(
            self.pending_unit_closure() == Some(unit),
            "EVALUATION_UNIT_INCOMPLETE",
            "all original producer and evaluation dispositions must be acknowledged before unit closure",
        )?;
        let producer_tasks: Vec<_> = list(desc(&producer_cut), "tasks")?
            .iter()
            .filter(|t| {
                t.get("unit_index").and_then(Json::as_number) == Some(unit)
                    && t.get("role").and_then(Json::as_str) != Some("Evaluation")
            })
            .cloned()
            .collect();
        require(
            !producer_tasks.is_empty(),
            "EVALUATION_UNIT_ROSTER",
            "complete original unit producer and declaration rows required",
        )?;
        let unavailable_producers = producer_tasks
            .iter()
            .filter(|t| t.get("outcome").and_then(Json::as_str) == Some("NumericalUnavailable"))
            .count();
        let evaluations: Vec<_> = self
            .plan
            .tasks
            .iter()
            .enumerate()
            .filter(|(_, t)| t.unit == unit)
            .map(|(i, _)| self.accepted[i].commit.clone())
            .collect();
        let unavailable = self
            .plan
            .tasks
            .iter()
            .enumerate()
            .filter(|(_, t)| t.unit == unit)
            .filter(|(i, _)| self.accepted[*i].contribution.is_err())
            .count();
        let record = self.event(
            "UnitEvaluationClosure",
            vec![
                ("unit_index", Json::number(unit)),
                (
                    "producer_reconciliation_identity",
                    Json::string(id(&producer_cut)),
                ),
                (
                    "producer_and_declaration_tasks",
                    Json::Array(producer_tasks),
                ),
                ("evaluation_commits", Json::Array(evaluations)),
                (
                    "status",
                    Json::string(if unavailable == 0 && unavailable_producers == 0 {
                        "CompletedAvailable"
                    } else {
                        "CompletedWithUnavailable"
                    }),
                ),
                ("unavailable_evaluation_tasks", Json::number(unavailable)),
                (
                    "unavailable_producer_tasks",
                    Json::number(unavailable_producers),
                ),
                ("unresolved_attempts", Json::number(0)),
                (
                    "materialization_revision",
                    Json::number(self.materialization_revision + 1),
                ),
                ("scientific_units_completed", Json::number(unit)),
            ],
        )?;
        self.publish(
            &format!("UNIT-{unit:06}-EVALUATION-CLOSURE.json"),
            &record,
            fault,
        )?;
        self.advance_event(&record);
        self.materialization_revision += 1;
        let returned = record.render();
        self.closures.push(record);
        Ok(returned)
    }
    fn selection(&self) -> Result<Vec<Json>> {
        let mut rows = Vec::new();
        for (i, task) in self.plan.tasks.iter().enumerate() {
            let operand = self.producer.evaluation_operand(&task.operand_task)?;
            let reference = reference(&task.target)?;
            let accepted = self.accepted.get(i);
            rows.push(binding_row(
                task,
                &operand,
                &reference,
                accepted,
                !self.plan.inference_requests.is_empty(),
            )?);
        }
        Ok(rows)
    }
    fn cells(&self) -> Result<Vec<Json>> {
        if !self.plan.inference_requests.is_empty() {
            return inference_metrics::cells(self);
        }
        if !self.plan.coefficient_requests.is_empty() {
            return self.coefficient_cells();
        }
        let mut groups: BTreeMap<&str, Vec<usize>> = BTreeMap::new();
        for (i, t) in self.plan.tasks.iter().enumerate() {
            groups.entry(id(&t.revision)).or_default().push(i);
        }
        let mut cells = Vec::new();
        for (revision, indices) in groups {
            let task = &self.plan.tasks[indices[0]];
            let mut values = Vec::new();
            let mut dispositions = Vec::new();
            let mut committed = 0;
            let mut unavailable = 0;
            let mut operands = 0;
            let mut references = 0;
            for &i in &indices {
                let t = &self.plan.tasks[i];
                let operand = self.producer.evaluation_operand(&t.operand_task)?;
                let reference = reference(&t.target)?;
                operands += usize::from(operand.value.is_ok());
                references += usize::from(reference.is_ok());
                if let Some(a) = self.accepted.get(i) {
                    committed += 1;
                    if let Ok(value) = &a.contribution {
                        values.push(as_scalar(value));
                    } else {
                        unavailable += 1;
                    }
                }
                let outcome = self.accepted.get(i).map_or_else(
                    || {
                        Json::object(vec![
                            ("status", Json::string("PendingEvaluation")),
                            ("code", Json::string("EVALUATION_NOT_YET_MATERIALIZED")),
                            (
                                "reason",
                                Json::string("original registered task has not committed"),
                            ),
                            ("value", Json::Null),
                        ])
                    },
                    |a| numeric_json(&a.contribution),
                );
                dispositions.push(Json::object(vec![
                    ("unit_index", Json::number(t.unit)),
                    ("replicate", Json::number(t.replicate)),
                    ("task_identity", Json::string(t.id())),
                    ("contribution_key", Json::string(&t.contribution_key)),
                    ("outcome", outcome),
                ]));
            }
            let full = values.len() == indices.len();
            let result = if full {
                let reductions = if self.validating_history {
                    &self.verified_snapshot_reductions
                } else {
                    &self.snapshot_aggregate_reductions
                };
                reductions.set(reductions.get() + 1);
                Some(reduce(task.operation(), &values))
            } else {
                None
            };
            let available = result.as_ref().is_some_and(|r| r.is_ok());
            let reason = if committed < indices.len() {
                "PendingEvaluation"
            } else if !full {
                "UnavailableMandatoryContribution"
            } else if !available {
                "NumericalReductionUnavailable"
            } else {
                "CompleteDeclaredEligibleCohort"
            };
            cells.push(Json::object(vec![
                ("scenario", Json::string(&task.scenario)),
                ("evaluation_name", Json::string(task.name())),
                ("evaluation_revision", Json::string(revision)),
                ("operation", Json::string(task.operation())),
                ("population", Json::string("eligible")),
                (
                    "denominator_policy",
                    Json::string("complete_declared_eligible_cohort"),
                ),
                ("missing_operands", Json::string("withhold_point_estimate")),
                ("declared_units", Json::number(indices.len())),
                ("known_eligible", Json::number(indices.len())),
                ("known_ineligible", Json::number(0)),
                ("unknown_eligibility", Json::number(0)),
                ("available_operands", Json::number(operands)),
                ("available_references", Json::number(references)),
                ("committed_evaluations", Json::number(committed)),
                ("available_contributions", Json::number(values.len())),
                (
                    "pending_evaluations",
                    Json::number(indices.len() - committed),
                ),
                ("unavailable_contributions", Json::number(unavailable)),
                (
                    "missing_mandatory_contributions",
                    Json::number(indices.len() - values.len()),
                ),
                (
                    "status",
                    Json::string(if available { "Available" } else { "Withheld" }),
                ),
                ("reason", Json::string(reason)),
                (
                    "denominator",
                    if available {
                        Json::number(indices.len())
                    } else {
                        Json::Null
                    },
                ),
                (
                    "value",
                    result
                        .as_ref()
                        .and_then(|r| r.as_ref().ok())
                        .map_or(Json::Null, Value::json),
                ),
                (
                    "reduction_outcome",
                    result.as_ref().map_or(Json::Null, numeric_json),
                ),
                ("uncertainty", Json::string("NotRequested")),
                ("mcse", Json::Null),
                ("unit_dispositions", Json::Array(dispositions)),
                ("nominal_calibration_qualified", Json::Bool(false)),
            ]));
        }
        Ok(cells)
    }
    pub fn seal(&mut self) -> Result<Snapshot> {
        self.seal_at_fault(0)
    }
    fn seal_at_fault(&mut self, fault: u8) -> Result<Snapshot> {
        let result = self.seal_inner(fault);
        result.map_err(|e| self.bind(e))
    }
    fn seal_inner(&mut self, fault: u8) -> Result<Snapshot> {
        self.ready()?;
        require(
            self.active.is_none() && self.pending_unit_closure().is_none(),
            "EVALUATION_SNAPSHOT_UNRESOLVED",
            "a seal requires acknowledged attempts and completed pending unit closures",
        )?;
        self.register()?;
        if let Some(snapshot) = self
            .snapshots
            .iter()
            .find(|s| s.revision == self.materialization_revision)
        {
            self.seal_replays += 1;
            return Ok(snapshot.clone());
        }
        require(
            self.snapshots.len() < MAX_SNAPSHOTS,
            "EVALUATION_SNAPSHOT_LIMIT",
            "registered snapshot ceiling reached",
        )?;
        let version = self.snapshots.len() + 1;
        let closure_evidence = if self.plan.units == serial::REGRESSION_UNITS
            || !self.plan.inference_requests.is_empty()
        {
            (
                "unit_closure_references_v1",
                Json::Array(
                    self.closures
                        .iter()
                        .enumerate()
                        .map(|(index, closure)| {
                            closure_reference(
                                index + 1,
                                id(closure),
                                &identity::sha256_hex(closure.render().as_bytes()),
                            )
                        })
                        .collect(),
                ),
            )
        } else {
            ("unit_closures", Json::Array(self.closures.clone()))
        };
        let record = self.event(
            "ImmutableSnapshot",
            vec![
                ("label", Json::string(&self.plan.snapshot_label)),
                ("version", Json::number(version)),
                (
                    "materialization_revision",
                    Json::number(self.materialization_revision),
                ),
                (
                    "report_request_identity",
                    Json::string(&self.plan.report_identity),
                ),
                (
                    "source_identity",
                    Json::string(self.producer.evaluation_document().source_identity()),
                ),
                (
                    "scientific_plan_identity",
                    Json::string(
                        self.producer
                            .evaluation_document()
                            .plan()
                            .scientific_identity(),
                    ),
                ),
                (
                    "binding_identity",
                    Json::string(self.producer.evaluation_document().binding_identity()),
                ),
                ("operand_map", Json::Array(self.operand_map()?)),
                ("selection", Json::Array(self.selection()?)),
                ("cells", Json::Array(self.cells()?)),
                closure_evidence,
                ("registered_units", Json::number(self.plan.units)),
                (
                    "scientific_units_completed",
                    Json::number(self.closures.len()),
                ),
                (
                    "evaluation_tasks_completed",
                    Json::number(self.accepted.len()),
                ),
                (
                    "registered_evaluation_tasks",
                    Json::number(self.plan.tasks.len()),
                ),
                (
                    "completion",
                    Json::string(
                        if self.accepted.len() == self.plan.tasks.len()
                            && self.closures.len() == self.plan.units
                        {
                            "CompleteEvaluationRoster"
                        } else {
                            "PartialEvaluationPrefix"
                        },
                    ),
                ),
                (
                    "selection_policy",
                    Json::string("one_original_authenticated_operand_version_per_unit_role_port"),
                ),
                ("resume_authorized", Json::Bool(false)),
            ],
        )?;
        self.publish(&format!("SNAPSHOT-{version:06}.json"), &record, fault)?;
        self.advance_event(&record);
        let snapshot = Snapshot {
            owner: self.owner(),
            revision: self.materialization_revision,
            version,
            record,
        };
        self.snapshots.push(snapshot.clone());
        Ok(snapshot)
    }
    fn original_snapshot(&self, snapshot: &Snapshot) -> Result<()> {
        self.ready()?;
        require(
            snapshot.owner == self.owner()
                && self.snapshots.iter().any(|s| {
                    s.version == snapshot.version
                        && s.revision == snapshot.revision
                        && s.record == snapshot.record
                }),
            "EVALUATION_FOREIGN_SNAPSHOT",
            "only the original opaque snapshot under current custody is usable",
        )
    }
    pub fn report(&mut self, snapshot: &Snapshot) -> Result<Report> {
        self.report_at_fault(snapshot, 0)
    }
    fn report_at_fault(&mut self, snapshot: &Snapshot, fault: u8) -> Result<Report> {
        let result = self.report_inner(snapshot, fault);
        result.map_err(|e| self.bind(e))
    }
    fn report_inner(&mut self, snapshot: &Snapshot, fault: u8) -> Result<Report> {
        self.original_snapshot(snapshot)?;
        if let Some(report) = self
            .reports
            .iter()
            .find(|r| r.snapshot == snapshot.identity())
        {
            self.report_replays += 1;
            return Ok(report.clone());
        }
        require(
            self.reports.len() < MAX_REPORTS,
            "EVALUATION_REPORT_LIMIT",
            "registered report ceiling reached",
        )?;
        let request = field(&self.plan.report, "request")?;
        let cells = list(desc(&snapshot.record), "cells")?;
        let mut tables = Vec::new();
        for (i, columns) in list(request, "tables")?.iter().enumerate() {
            let columns = columns.as_array().ok_or_else(|| {
                EvaluationError::new(
                    "EVALUATION_REPORT_REQUEST",
                    "source table columns must be a list",
                )
            })?;
            let names: BTreeSet<_> = columns.iter().filter_map(Json::as_str).collect();
            require(
                names.len() == columns.len(),
                "EVALUATION_REPORT_REQUEST",
                "exact distinct source table columns required",
            )?;
            let mut rows = Vec::new();
            let scenarios: BTreeSet<_> = self
                .plan
                .tasks
                .iter()
                .map(|t| t.scenario.as_str())
                .collect();
            for scenario in scenarios {
                let mut projected = Vec::new();
                for column in columns {
                    let name = column.as_str().expect("source table column");
                    let cell = cells
                        .iter()
                        .find(|c| {
                            c.get("scenario").and_then(Json::as_str) == Some(scenario)
                                && c.get("evaluation_name").and_then(Json::as_str) == Some(name)
                        })
                        .ok_or_else(|| {
                            EvaluationError::new(
                                "EVALUATION_REPORT_PROJECTION",
                                "every requested cell must occur in the exact immutable selection",
                            )
                        })?;
                    projected.push(public_cell(cell));
                }
                rows.push(Json::object(vec![
                    ("scenario", Json::string(scenario)),
                    ("cells", Json::Array(projected)),
                ]));
            }
            tables.push(Json::object(vec![
                ("table_index", Json::number(i + 1)),
                ("columns", Json::Array(columns.to_vec())),
                ("rows", Json::Array(rows)),
            ]));
        }
        let version = self.reports.len() + 1;
        let record=self.event("ScientificReport",vec![
            ("report_version",Json::number(version)),("report_request_identity",Json::string(&self.plan.report_identity)),
            ("study",field(request,"study")?.clone()),("snapshot_identity",Json::string(snapshot.identity())),("snapshot_label",Json::string(&self.plan.snapshot_label)),
            ("snapshot_version",Json::number(snapshot.version)),("materialization_revision",Json::number(snapshot.revision)),
            ("source_identity",Json::string(self.producer.evaluation_document().source_identity())),("scientific_plan_identity",Json::string(self.producer.evaluation_document().plan().scientific_identity())),
            ("binding_identity",Json::string(self.producer.evaluation_document().binding_identity())),("numerical_profile",Json::string(NUMERICAL_PROFILE)),
            ("tables",Json::Array(tables)),("scientific_units_completed",field(desc(&snapshot.record),"scientific_units_completed")?.clone()),
            ("evaluation_tasks_completed",field(desc(&snapshot.record),"evaluation_tasks_completed")?.clone()),("completion",field(desc(&snapshot.record),"completion")?.clone()),
            ("disclosure",Json::string("requested_aggregate_cells_and_cohort_counts")),("authority",Json::string("immutable_historical_record_current_use_requires_original_owner_verification")),
            ("nominal_calibration_qualified",Json::Bool(false)),("resume_authorized",Json::Bool(false)),
        ])?;
        self.publish(&format!("REPORT-{version:06}.json"), &record, fault)?;
        self.advance_event(&record);
        let report = Report {
            owner: self.owner(),
            snapshot: snapshot.identity().to_owned(),
            revision: snapshot.revision,
            version,
            record,
        };
        self.reports.push(report.clone());
        Ok(report)
    }
    pub fn verify_report(&self, report: &Report) -> Result<String> {
        let result = (|| {
            self.ready()?;
            require(
                report.owner == self.owner()
                    && self.reports.iter().any(|r| {
                        r.version == report.version
                            && r.record == report.record
                            && r.snapshot == report.snapshot
                            && r.revision == report.revision
                    }),
                "EVALUATION_FOREIGN_REPORT",
                "only the original report under live owner custody can be verified",
            )?;
            Ok(Json::object(vec![
                ("schema", Json::string("SimLang-ReportApplicability-v1")),
                ("report_identity", Json::string(report.identity())),
                ("snapshot_identity", Json::string(&report.snapshot)),
                (
                    "status",
                    Json::string(if report.revision == self.materialization_revision {
                        "Current"
                    } else {
                        "Historical"
                    }),
                ),
                (
                    "snapshot_materialization_revision",
                    Json::number(report.revision),
                ),
                (
                    "current_materialization_revision",
                    Json::number(self.materialization_revision),
                ),
                ("current_custody_verified", Json::Bool(true)),
                ("resume_authorized", Json::Bool(false)),
            ])
            .render())
        })();
        result.map_err(|e| self.bind(e))
    }
    pub fn refuse_imported_report(&self, _bytes: &[u8]) -> Result<()> {
        self.checked()?;
        Err(self.bind(EvaluationError::new(
            "EVALUATION_REPORT_IMPORT_UNAVAILABLE",
            "exported report bytes cannot restore original authority",
        )))
    }
    pub fn audit_json(&self) -> Result<String> {
        self.checked()?;
        Ok(self.audit(true).render())
    }
    pub fn historical_audit_json(&self) -> String {
        self.audit(false).render()
    }
    fn audit(&self, verified: bool) -> Json {
        Json::object(vec![
            ("schema", Json::string("SimLang-EvaluationAudit-v1")),
            ("profile", Json::string(PROFILE_ID)),
            ("numerical_profile", Json::string(NUMERICAL_PROFILE)),
            ("current_access_verified", Json::Bool(verified)),
            ("plan", self.plan_record.clone()),
            ("resource_admission", self.resources.clone()),
            (
                "registration",
                self.registration.clone().unwrap_or(Json::Null),
            ),
            (
                "producer_audit_json",
                Json::string(self.producer.historical_audit_json()),
            ),
            (
                "evaluations",
                Json::Array(self.accepted.iter().map(Accepted::json).collect()),
            ),
            (
                "active_attempt",
                self.active.as_ref().map_or(Json::Null, Active::json),
            ),
            (
                "pending_publication",
                self.pending_record.clone().unwrap_or(Json::Null),
            ),
            ("unit_closures", Json::Array(self.closures.clone())),
            (
                "snapshots",
                Json::Array(self.snapshots.iter().map(|s| s.record.clone()).collect()),
            ),
            (
                "reports",
                Json::Array(self.reports.iter().map(|r| r.record.clone()).collect()),
            ),
            ("event_ordinal", Json::number(self.ordinal)),
            ("event_tip", Json::string(&self.tip)),
            (
                "materialization_revision",
                Json::number(self.materialization_revision),
            ),
            ("registered_units", Json::number(self.plan.units)),
            (
                "registered_evaluation_tasks",
                Json::number(self.plan.tasks.len()),
            ),
            ("evaluation_begins_acknowledged", Json::number(self.begins)),
            ("evaluation_invocations", Json::number(self.invocations)),
            (
                "verified_original_evaluations",
                Json::number(self.verified_original_evaluations),
            ),
            (
                "verified_snapshot_reductions",
                Json::number(self.verified_snapshot_reductions.get()),
            ),
            (
                "snapshot_aggregate_reductions",
                Json::number(self.snapshot_aggregate_reductions.get()),
            ),
            ("report_aggregate_reductions", Json::number(0)),
            (
                "evaluation_candidates_materialized",
                Json::number(self.candidates),
            ),
            ("evaluation_tasks_completed", Json::number(self.commits)),
            (
                "acknowledged_contributions",
                Json::number(self.accepted.len()),
            ),
            (
                "available_contributions",
                Json::number(
                    self.accepted
                        .iter()
                        .filter(|a| a.contribution.is_ok())
                        .count(),
                ),
            ),
            (
                "committed_evaluation_task_versions",
                if self.publication_unconfirmed {
                    Json::Null
                } else {
                    Json::number(self.commits)
                },
            ),
            (
                "additional_publication_unconfirmed",
                Json::Bool(self.publication_unconfirmed),
            ),
            (
                "scientific_units_completed",
                Json::number(self.closures.len()),
            ),
            ("snapshots_sealed", Json::number(self.snapshots.len())),
            ("reports_issued", Json::number(self.reports.len())),
            ("exact_evaluation_replays", Json::number(self.replays)),
            ("exact_snapshot_replays", Json::number(self.seal_replays)),
            ("exact_report_replays", Json::number(self.report_replays)),
            (
                "exact_unit_closure_replays",
                Json::number(self.closure_replays),
            ),
            ("evaluation_primitive_words_consumed", Json::number(0)),
            ("evaluation_method_invocations", Json::number(0)),
            (
                "retained_history_bytes",
                Json::number(self.producer.evaluation_history_bytes()),
            ),
            (
                "held_reason",
                self.held.borrow().as_ref().map_or(Json::Null, Json::string),
            ),
            ("resume_authorized", Json::Bool(false)),
            (
                "recovered_executions",
                Json::number(usize::from(self.producer.has_recovered_owner())),
            ),
        ])
    }
}
fn operand_selection(task: &Task, operand: &EvaluationOperand, reference: &Numeric) -> Json {
    let outcome = operand.value.clone().map_err(|e| (e.code, e.message));
    Json::object(vec![
        ("operand_task", operand.task.clone()),
        (
            "operand_candidate_identity",
            Json::string(id(&operand.candidate)),
        ),
        ("operand_commit_identity", Json::string(id(&operand.cut))),
        (
            "operand_port",
            task.operand_edge
                .get("port")
                .expect("checked operand port")
                .clone(),
        ),
        ("operand_type", task.operand_type.clone()),
        ("operand_outcome", numeric_json(&outcome)),
        ("operand_grant", task.operand_grant.clone()),
        ("reference_grant", task.reference_grant.clone()),
        ("reference_edge", task.reference_edge.clone()),
        ("reference_task", task.reference_task.clone()),
        ("reference_target", task.target.clone()),
        ("reference_outcome", numeric_json(reference)),
        (
            "applicability",
            Json::string("OriginalSameUnitAcknowledgedVersion"),
        ),
    ])
}
fn contribute(task: &Task, operand: &EvaluationOperand, reference: &Numeric) -> Numeric {
    let value = operand
        .value
        .as_ref()
        .map_err(|e| (e.code, e.message.clone()));
    contribution_value(task.operation(), value, reference)
}
fn contribution_value(
    operation: &str,
    value: std::result::Result<&Value, (&'static str, String)>,
    reference: &Numeric,
) -> Numeric {
    let value = value?;
    let truth = reference.as_ref().map_err(Clone::clone)?;
    if matches!(operation, "inference_interval" | "inference_decision") {
        return inference_metrics::contribution(operation, value, truth);
    }
    if operation == "coefficient_error" {
        if let (Value::Vector(point), Value::Vector(reference)) = (value, truth)
            && point.len() == 2
            && reference.len() == 2
        {
            let errors = point
                .iter()
                .zip(reference)
                .map(|(point, reference)| scalar(point - reference).map(|value| as_scalar(&value)))
                .collect::<std::result::Result<Vec<_>, _>>()?;
            return Ok(Value::Vector(errors));
        }
        return Err((
            "EVALUATION_COEFFICIENT_CARRIER",
            "exact ordered vector and target required".to_owned(),
        ));
    }
    let truth = as_scalar(truth);
    if operation == "coverage" {
        match value {
            Value::Interval(lower, upper)
                if lower.is_finite() && upper.is_finite() && lower <= upper =>
            {
                scalar(if *lower <= truth && truth <= *upper {
                    1.0
                } else {
                    0.0
                })
            }
            _ => Err((
                "EVALUATION_INTERVAL_CARRIER",
                "finite ordered represented closed interval required".to_owned(),
            )),
        }
    } else {
        number(value)
            .and_then(|v| scalar(as_scalar(&v) - truth))
            .map_err(|(_, message)| ("EVALUATION_ERROR_FACTOR_UNAVAILABLE", message))
    }
}
fn public_cell(cell: &Json) -> Json {
    let keys = [
        "scenario",
        "evaluation_name",
        "evaluation_revision",
        "operation",
        "population",
        "denominator_policy",
        "missing_operands",
        "declared_units",
        "known_eligible",
        "known_ineligible",
        "unknown_eligibility",
        "available_operands",
        "available_references",
        "committed_evaluations",
        "available_contributions",
        "pending_evaluations",
        "unavailable_contributions",
        "missing_mandatory_contributions",
        "status",
        "reason",
        "denominator",
        "value",
        "uncertainty",
        "mcse",
        "nominal_calibration_qualified",
    ];
    let mut fields: Vec<_> = keys
        .iter()
        .map(|k| (*k, cell.get(k).expect("sealed cell field").clone()))
        .collect();
    for key in [
        "target",
        "method_producers",
        "contribution_commits",
        "hypothesis_truth",
        "population_status",
        "inference_eligibility",
        "descriptive_complete_cohort_rate",
        "descriptive_denominator",
        "quadratic_risk",
    ] {
        if let Some(value) = cell.get(key) {
            fields.push((key, value.clone()));
        }
    }
    Json::object(fields)
}

/// Deterministic typed component controls. These do not admit or execute a unit.
#[derive(Debug, Clone)]
pub enum FixtureOperand {
    Scalar(f64),
    ClosedInterval(f64, f64),
    Unavailable,
}
pub fn qualification_fixture(
    operation: &str,
    truth: f64,
    operands: &[FixtureOperand],
    recorded: usize,
) -> Result<String> {
    require(
        matches!(operation, "bias" | "rmse" | "coverage"),
        "EVALUATION_OPERATION",
        "unsupported fixture operation",
    )?;
    require(
        !operands.is_empty()
            && operands.len() <= serial::MAX_UNITS
            && recorded <= operands.len()
            && truth.is_finite(),
        "EVALUATION_REDUCTION_INPUT",
        "bounded nonempty finite represented-reference fixture required",
    )?;
    let reference = scalar(truth);
    let mut outcomes = Vec::new();
    let mut values = Vec::new();
    let mut unavailable = 0;
    for (i, operand) in operands.iter().enumerate() {
        let value = match operand {
            FixtureOperand::Scalar(x) if x.is_finite() => Ok(Value::Rounded(*x)),
            FixtureOperand::ClosedInterval(a, b) if a.is_finite() && b.is_finite() => {
                Ok(Value::Interval(*a, *b))
            }
            FixtureOperand::Unavailable => Err((
                "FIXTURE_OPERAND_UNAVAILABLE",
                "explicit absent mandatory operand".to_owned(),
            )),
            _ => {
                return Err(EvaluationError::new(
                    "EVALUATION_REDUCTION_INPUT",
                    "fixture operands must have finite represented values",
                ));
            }
        };
        if i >= recorded {
            outcomes.push(Json::object(vec![
                ("status", Json::string("PendingEvaluation")),
                ("value", Json::Null),
            ]));
            continue;
        }
        let outcome =
            contribution_value(operation, value.as_ref().map_err(Clone::clone), &reference);
        if let Ok(value) = &outcome {
            values.push(as_scalar(value));
        } else {
            unavailable += 1;
        }
        outcomes.push(numeric_json(&outcome));
    }
    let complete = values.len() == operands.len();
    let result = if complete {
        Some(reduce(operation, &values))
    } else {
        None
    };
    let available = result.as_ref().is_some_and(|r| r.is_ok());
    let reason = if recorded < operands.len() {
        "PendingEvaluation"
    } else if !complete {
        "UnavailableMandatoryContribution"
    } else if !available {
        "NumericalReductionUnavailable"
    } else {
        "CompleteDeclaredEligibleCohort"
    };
    Ok(Json::object(vec![
        ("schema", Json::string("SimLang-EvaluationTypedFixture-v1")),
        ("operation", Json::string(operation)),
        ("numerical_profile", Json::string(NUMERICAL_PROFILE)),
        (
            "truth_bits",
            Json::string(format!("{:016x}", truth.to_bits())),
        ),
        ("declared_units", Json::number(operands.len())),
        ("known_eligible", Json::number(operands.len())),
        ("recorded", Json::number(recorded)),
        (
            "pending_evaluations",
            Json::number(operands.len() - recorded),
        ),
        ("available_contributions", Json::number(values.len())),
        ("unavailable_contributions", Json::number(unavailable)),
        ("contributions", Json::Array(outcomes)),
        (
            "status",
            Json::string(if available { "Available" } else { "Withheld" }),
        ),
        ("reason", Json::string(reason)),
        (
            "denominator",
            if available {
                Json::number(operands.len())
            } else {
                Json::Null
            },
        ),
        (
            "value_bits",
            result
                .as_ref()
                .and_then(|r| r.as_ref().ok())
                .map_or(Json::Null, |v| {
                    Json::string(format!("{:016x}", as_scalar(v).to_bits()))
                }),
        ),
        ("result", result.as_ref().map_or(Json::Null, numeric_json)),
        ("uncertainty", Json::string("NotRequested")),
        ("mcse", Json::Null),
        ("evaluation_invocations", Json::number(0)),
        ("scientific_units_completed", Json::number(0)),
        ("scientific_admission", Json::Bool(false)),
        ("store_accessed", Json::Bool(false)),
    ])
    .render())
}

/// A borrowed producer phase forwards operations without exposing a replaceable
/// owner or a mutable reference to the complete serial controller.
#[derive(Debug)]
pub struct ProducerPhase<'a> {
    producer: &'a mut SerialStudy,
}
impl ProducerPhase<'_> {
    #[cfg(test)]
    pub(crate) fn stage_candidate_for_recovery_control(&mut self, consumer: bool) {
        self.producer.stage_candidate_for_recovery_control(consumer);
    }

    pub fn next_request(&self) -> serial::Result<Option<serial::StepRequest>> {
        self.producer.next_request()
    }
    pub fn step(&mut self, request: &serial::StepRequest) -> serial::Result<String> {
        self.producer.step(request)
    }
    pub fn pending_unit_reconciliation(&self) -> Option<usize> {
        self.producer.pending_unit_reconciliation()
    }
    pub fn reconcile_unit(&mut self, unit: usize) -> serial::Result<String> {
        self.producer.reconcile_unit(unit)
    }
    pub fn reconcile(&mut self) -> serial::Result<String> {
        self.producer.reconcile()
    }
}
fn operand_key(task: &Task) -> String {
    key(
        "selection",
        &[
            &task.unit.to_string(),
            text(&task.operand_type, "kind").expect("source role"),
            text(&task.operand_edge, "producer").expect("source producer"),
            text(&task.operand_edge, "port").expect("source port"),
        ],
    )
}
fn reference_key(task: &Task) -> String {
    key(
        "selection",
        &[
            &task.unit.to_string(),
            "Reference",
            text(&task.reference_edge, "producer").expect("source reference"),
            text(&task.reference_edge, "port").expect("source port"),
        ],
    )
}
impl EvaluationStudy {
    fn operand_map(&self) -> Result<Vec<Json>> {
        let mut map = BTreeMap::new();
        for task in &self.plan.tasks {
            let operand = self.producer.evaluation_operand(&task.operand_task)?;
            for (key, row) in canonical_rows(task, &operand, &reference(&task.target)?)? {
                if let Some(original) = map.insert(key, row.clone()) {
                    require(
                        original == row,
                        "EVALUATION_SELECTION_CONFLICT",
                        "one original unit/role/port must select one exact authenticated disposition",
                    )?;
                }
            }
        }
        Ok(map.into_values().collect())
    }
}
fn reduction_cell_reservation(
    plan: &Plan,
    request: &ReductionRequest,
    inference: bool,
) -> Result<Json> {
    let mut inputs = Vec::new();
    for name in list(&request.definition, "materializations")? {
        for task in plan
            .tasks
            .iter()
            .filter(|task| task.scenario == request.scenario && Some(task.name()) == name.as_str())
        {
            inputs.push(Json::object(vec![
                (
                    "operand",
                    field(&task.definition, "producer_identity")?.clone(),
                ),
                ("task_identity", Json::string(task.id())),
                ("commit_identity", Json::string("0".repeat(64))),
                ("unit_index", Json::number(task.unit)),
            ]));
        }
    }
    require(
        !inputs.is_empty()
            || (inference && field(&request.definition, "eligible")? == &Json::Bool(false)),
        "EVALUATION_DEPENDENCY",
        "report has no original eligible contributions",
    )?;
    Ok(Json::object(vec![
        ("scenario", Json::string(&request.scenario)),
        ("source_request", request.definition.clone()),
        ("input_reservation", Json::Array(inputs)),
        // Bounded result, status, and covariance fields have at most nine
        // represented entries each, all using 16 hexadecimal digits.
        (
            "fixed_result_and_custody_fields",
            Json::string("x".repeat(if inference { 2300 } else { 4096 })),
        ),
    ]))
}

fn metadata_preflight(producer: &PreparedSerial, plan: &Plan) -> Result<Json> {
    let request = field(&plan.report, "request")?;
    let tables = list(request, "tables")?;
    require(
        tables.len() <= MAX_REPORT_TABLES,
        "EVALUATION_REPORT_TABLE_LIMIT",
        "complete source report table count exceeds the bounded profile",
    )?;
    let scenarios: BTreeSet<_> = plan.tasks.iter().map(|t| t.scenario.as_str()).collect();
    let mut projections = Vec::new();
    let mut projected_cells = 0usize;
    let inference = !plan.inference_requests.is_empty();
    let max_cells = if inference {
        inference_metrics::MAX_CELLS
    } else {
        MAX_REPORT_CELLS
    };
    let reductions = if inference {
        &plan.inference_requests
    } else {
        &plan.coefficient_requests
    };
    for (i, columns) in tables.iter().enumerate() {
        let columns = columns.as_array().ok_or_else(|| {
            EvaluationError::new("EVALUATION_REPORT_REQUEST", "source table columns required")
        })?;
        projected_cells = projected_cells
            .checked_add(columns.len() * scenarios.len())
            .ok_or_else(|| {
                EvaluationError::new("EVALUATION_REPORT_CELL_LIMIT", "report cell count overflow")
            })?;
        require(
            projected_cells <= max_cells,
            "EVALUATION_REPORT_CELL_LIMIT",
            "complete source report cell count exceeds the bounded profile",
        )?;
        let mut rows = Vec::new();
        for scenario in &scenarios {
            let mut cells = Vec::new();
            for column in columns {
                if !reductions.is_empty() {
                    let request = reductions
                        .iter()
                        .find(|request| {
                            request.scenario.as_str() == *scenario
                                && Some(request.name()) == column.as_str()
                        })
                        .ok_or_else(|| {
                            EvaluationError::new(
                                "EVALUATION_REPORT_PROJECTION",
                                "source requested coefficient report cell is absent",
                            )
                        })?;
                    cells.push(reduction_cell_reservation(plan, request, inference)?);
                    continue;
                }
                let task = plan
                    .tasks
                    .iter()
                    .find(|t| t.scenario == *scenario && Some(t.name()) == column.as_str())
                    .ok_or_else(|| {
                        EvaluationError::new(
                            "EVALUATION_REPORT_PROJECTION",
                            "source requested cell absent from complete original metric roster",
                        )
                    })?;
                let mut fields = vec![
                    ("scenario", Json::string(*scenario)),
                    ("evaluation_name", Json::string(task.name())),
                    ("evaluation_revision", Json::string(id(&task.revision))),
                    ("operation", Json::string(task.operation())),
                ];
                // Every other public field is a fixed policy/status, a bounded
                // count, or a scalar binary64 value. 1,024 bytes each dominates
                // its complete representation, including longest finite display.
                for name in [
                    "population",
                    "denominator_policy",
                    "missing_operands",
                    "declared_units",
                    "known_eligible",
                    "known_ineligible",
                    "unknown_eligibility",
                    "available_operands",
                    "available_references",
                    "committed_evaluations",
                    "available_contributions",
                    "pending_evaluations",
                    "unavailable_contributions",
                    "missing_mandatory_contributions",
                    "status",
                    "reason",
                    "denominator",
                    "value",
                    "uncertainty",
                    "mcse",
                    "nominal_calibration_qualified",
                ] {
                    fields.push((name, Json::string("x".repeat(1024))));
                }
                cells.push(Json::object(fields));
            }
            rows.push(Json::object(vec![
                ("scenario", Json::string(*scenario)),
                ("cells", Json::Array(cells)),
            ]));
        }
        projections.push(Json::object(vec![
            ("table_index", Json::number(i + 1)),
            ("columns", Json::Array(columns.to_vec())),
            ("rows", Json::Array(rows)),
        ]));
    }
    // Fixed report envelope and exact request strings are retained as padding;
    // source names are counted in each expanded cell and table, not once only.
    let report_reservation = Json::object(vec![
        ("tables", Json::Array(projections)),
        ("source_request", plan.report.clone()),
        ("envelope_reservation", Json::string("x".repeat(16384))),
    ]);
    let report_bytes = bounded(&report_reservation)
        .map_err(|error| {
            EvaluationError::new(
                error.code,
                format!("public report reservation: {}", error.message),
            )
        })?
        .len();
    let snapshot_bytes = snapshot_reservation(producer, plan).map_err(|error| {
        if error.code == "EVALUATION_RECORD_LIMIT" {
            EvaluationError::new(
                error.code,
                format!("immutable snapshot reservation: {}", error.message),
            )
        } else {
            error
        }
    })?;
    Ok(Json::object(vec![
        ("max_report_tables", Json::number(MAX_REPORT_TABLES)),
        ("max_report_cells", Json::number(max_cells)),
        ("source_report_tables", Json::number(tables.len())),
        ("source_report_cells", Json::number(projected_cells)),
        (
            "complete_report_projection_byte_upper_bound",
            Json::number(report_bytes),
        ),
        (
            "complete_snapshot_and_closure_byte_upper_bound",
            Json::number(snapshot_bytes),
        ),
        (
            "metadata_record_ceiling",
            Json::number(occurrence::MAX_REGISTRATION_BYTES),
        ),
        (
            "basis",
            Json::string(
                "expanded_exact_source_public_projection_and_complete_original_source_selection_closure_reservations",
            ),
        ),
    ]))
}

fn binding_row(
    task: &Task,
    operand: &EvaluationOperand,
    reference: &Numeric,
    accepted: Option<&Accepted>,
    compact: bool,
) -> Result<Json> {
    let selection = operand_selection(task, operand, reference);
    let selection = if compact {
        (
            "selection_identity",
            Json::string(
                identity::identify("simlang/evaluation/selection/v1", &canonical(&selection))
                    .map_err(|e| EvaluationError::new(e.code, e.message))?
                    .sha256,
            ),
        )
    } else {
        ("selection", selection)
    };
    Ok(Json::object(vec![
        (
            "selection_key",
            Json::string(key(
                "evaluation_binding",
                &[id(&task.revision), &task.unit.to_string()],
            )),
        ),
        ("operand_selection_key", Json::string(operand_key(task))),
        ("reference_selection_key", Json::string(reference_key(task))),
        ("contribution_key", Json::string(&task.contribution_key)),
        ("task_identity", Json::string(task.id())),
        ("unit_index", Json::number(task.unit)),
        ("scenario", Json::string(&task.scenario)),
        ("replicate", Json::number(task.replicate)),
        ("evaluation_revision", Json::string(id(&task.revision))),
        ("evaluation_name", Json::string(task.name())),
        ("operation", Json::string(task.operation())),
        ("eligibility", Json::string("Eligible")),
        selection,
        (
            "disposition",
            Json::string(if accepted.is_none() {
                "PendingEvaluation"
            } else if accepted.is_some_and(|a| a.contribution.is_ok()) {
                "CommittedAvailable"
            } else {
                "CommittedNumericalUnavailable"
            }),
        ),
        (
            "candidate_identity",
            accepted.map_or(Json::Null, |a| Json::string(id(&a.candidate))),
        ),
        (
            "commit_identity",
            accepted.map_or(Json::Null, |a| Json::string(id(&a.commit))),
        ),
        (
            "contribution",
            accepted.map_or(Json::Null, |a| numeric_json(&a.contribution)),
        ),
    ]))
}

fn canonical_rows(
    task: &Task,
    operand: &EvaluationOperand,
    reference: &Numeric,
) -> Result<Vec<(String, Json)>> {
    let outcome = operand.value.clone().map_err(|e| (e.code, e.message));
    let key = operand_key(task);
    let row = Json::object(vec![
        ("selection_key", Json::string(&key)),
        ("unit_index", Json::number(task.unit)),
        ("scenario", Json::string(&task.scenario)),
        ("replicate", Json::number(task.replicate)),
        ("role", field(&task.operand_type, "kind")?.clone()),
        ("producer", field(&task.operand_edge, "producer")?.clone()),
        ("port", field(&task.operand_edge, "port")?.clone()),
        ("task_identity", Json::string(&task.operand_task)),
        ("candidate_identity", Json::string(id(&operand.candidate))),
        ("commit_identity", Json::string(id(&operand.cut))),
        ("type", task.operand_type.clone()),
        ("outcome", numeric_json(&outcome)),
        (
            "applicability",
            Json::string("OriginalSameUnitAcknowledgedVersion"),
        ),
    ]);
    let operand_row = (key, row);
    let key = reference_key(task);
    let row = Json::object(vec![
        ("selection_key", Json::string(&key)),
        ("unit_index", Json::number(task.unit)),
        ("scenario", Json::string(&task.scenario)),
        ("replicate", Json::number(task.replicate)),
        ("role", Json::string("Reference")),
        ("producer", field(&task.reference_edge, "producer")?.clone()),
        ("port", field(&task.reference_edge, "port")?.clone()),
        ("task_identity", Json::string(id(&task.reference_task))),
        ("candidate_identity", Json::Null),
        ("commit_identity", Json::Null),
        ("target_identity", field(&task.target, "identity")?.clone()),
        ("outcome", numeric_json(reference)),
        (
            "applicability",
            Json::string("VerifiedSourceDeclarationReference"),
        ),
    ]);
    Ok(vec![operand_row, (key, row)])
}

fn reservation_event(schema: &str, mut fields: Vec<(&str, Json)>) -> Json {
    let mut core = vec![
        ("schema", Json::string(schema)),
        ("profile", Json::string(PROFILE_ID)),
        ("evaluation_plan", Json::string("0".repeat(64))),
        ("event_ordinal", Json::number(usize::MAX)),
        ("predecessor", Json::string("0".repeat(64))),
    ];
    core.append(&mut fields);
    Json::object(vec![
        ("identity", Json::string("0".repeat(64))),
        ("descriptor", Json::object(core)),
    ])
}
fn snapshot_reservation(producer: &PreparedSerial, plan: &Plan) -> Result<usize> {
    let occurrence = producer.evaluation_preparation();
    let mut consumer_descriptors = BTreeMap::new();
    for generator in occurrence.tasks().iter().filter(|t| t.begin_eligible()) {
        for task in crate::consumers::planned_tasks(occurrence, generator.identity())
            .map_err(|e| EvaluationError::new(e.code, e.message))?
        {
            consumer_descriptors.insert(task.identity().to_owned(), task.evaluation_descriptor());
        }
    }
    let stub = Json::object(vec![("identity", Json::string("0".repeat(64)))]);
    // The closed scalar/interval/reference profile has fixed numerical reason
    // messages. 1 KiB exceeds every finite scalar display, exact bounded scalar,
    // closed interval, or typed numerical status payload in this profile.
    let unavailable: Numeric = Err(("EVALUATION_NUMERICAL_OUTCOME_RESERVATION", "x".repeat(1024)));
    let mut selected = Vec::new();
    let mut canonical = BTreeMap::new();
    let mut commits = BTreeMap::new();
    let mut groups: BTreeMap<&str, Vec<usize>> = BTreeMap::new();
    let inference = !plan.inference_requests.is_empty();
    let closure_references = plan.units == serial::REGRESSION_UNITS || inference;
    for (i, task) in plan.tasks.iter().enumerate() {
        let operand = EvaluationOperand {
            value: Err(realization::RealizationError {
                code: "EVALUATION_NUMERICAL_OUTCOME_RESERVATION",
                message: "x".repeat(1024),
            }),
            task: consumer_descriptors
                .get(&task.operand_task)
                .expect("preflight original operand")
                .clone(),
            candidate: stub.clone(),
            cut: stub.clone(),
        };
        let request = EvaluationRequest {
            owner: "0".repeat(64),
            plan: "0".repeat(64),
            cursor: i + 1,
            task: task.id().to_owned(),
        };
        let accepted = Accepted {
            request: request.clone(),
            begin: stub.clone(),
            candidate: stub.clone(),
            commit: stub.clone(),
            contribution: unavailable.clone(),
        };
        selected.push(binding_row(
            task,
            &operand,
            &unavailable,
            Some(&accepted),
            inference,
        )?);
        for (key, row) in canonical_rows(task, &operand, &unavailable)? {
            canonical.insert(key, row);
        }
        let commit = reservation_event(
            "EvaluationCOMMIT",
            vec![
                ("request", request.json()),
                ("task_identity", Json::string(task.id())),
                ("begin_identity", Json::string("0".repeat(64))),
                ("candidate_identity", Json::string("0".repeat(64))),
                ("contribution_key", Json::string(&task.contribution_key)),
                ("evaluation_revision", Json::string(id(&task.revision))),
                ("result", numeric_json(&unavailable)),
                ("eligibility", Json::string("Eligible")),
                ("materialization_revision", Json::number(usize::MAX)),
                ("acknowledged_original_version", Json::Bool(true)),
            ],
        );
        commits.insert(i, commit);
        groups.entry(id(&task.revision)).or_default().push(i);
    }
    let roles = producer.evaluation_role_rows();
    let mut closures = Vec::new();
    for unit in 1..=plan.units {
        let mut rows = Vec::new();
        for role in roles.iter().filter(|r| {
            r.get("unit_index").and_then(Json::as_number) == Some(unit)
                && r.get("role").and_then(Json::as_str) != Some("Evaluation")
        }) {
            let mut row = role.clone();
            if let Json::Object(fields) = &mut row {
                for name in [
                    "state",
                    "outcome",
                    "current_usability",
                    "reason",
                    "commit_identity",
                ] {
                    fields.push((name.to_owned(), Json::string("x".repeat(1024))));
                }
            }
            rows.push(row);
        }
        let unit_commits = plan
            .tasks
            .iter()
            .enumerate()
            .filter(|(_, t)| t.unit == unit)
            .map(|(i, _)| commits.get(&i).expect("reserved commit").clone())
            .collect();
        let closure = reservation_event(
            "UnitEvaluationClosure",
            vec![
                ("unit_index", Json::number(unit)),
                (
                    "producer_reconciliation_identity",
                    Json::string("0".repeat(64)),
                ),
                ("producer_and_declaration_tasks", Json::Array(rows)),
                ("evaluation_commits", Json::Array(unit_commits)),
                ("status", Json::string("CompletedWithUnavailable")),
                ("unavailable_evaluation_tasks", Json::number(usize::MAX)),
                ("unavailable_producer_tasks", Json::number(usize::MAX)),
                ("unresolved_attempts", Json::number(usize::MAX)),
                ("materialization_revision", Json::number(usize::MAX)),
                ("scientific_units_completed", Json::number(unit)),
            ],
        );
        if closure_references {
            // Check the individual original record before reserving its fixed-size
            // reference in the snapshot. Recovery authenticates both records.
            bounded(&closure)?;
            closures.push(closure_reference(unit, &"0".repeat(64), &"0".repeat(64)));
        } else {
            closures.push(closure);
        }
    }
    let mut cells = Vec::new();
    for (revision, indices) in groups {
        let task = &plan.tasks[indices[0]];
        let mut fields = vec![
            ("scenario", Json::string(&task.scenario)),
            ("evaluation_name", Json::string(task.name())),
            ("evaluation_revision", Json::string(revision)),
            ("operation", Json::string(task.operation())),
        ];
        for name in [
            "population",
            "denominator_policy",
            "missing_operands",
            "declared_units",
            "known_eligible",
            "known_ineligible",
            "unknown_eligibility",
            "available_operands",
            "available_references",
            "committed_evaluations",
            "available_contributions",
            "pending_evaluations",
            "unavailable_contributions",
            "missing_mandatory_contributions",
            "status",
            "reason",
            "denominator",
            "value",
            "reduction_outcome",
            "uncertainty",
            "mcse",
            "nominal_calibration_qualified",
        ] {
            fields.push((name, Json::string("x".repeat(1024))));
        }
        let dispositions = indices
            .iter()
            .map(|&i| {
                let task = &plan.tasks[i];
                Json::object(vec![
                    ("unit_index", Json::number(task.unit)),
                    ("replicate", Json::number(task.replicate)),
                    ("task_identity", Json::string(task.id())),
                    ("contribution_key", Json::string(&task.contribution_key)),
                    ("outcome", numeric_json(&unavailable)),
                ])
            })
            .collect();
        fields.push(("unit_dispositions", Json::Array(dispositions)));
        cells.push(Json::object(fields));
    }
    let reductions = if inference {
        &plan.inference_requests
    } else {
        &plan.coefficient_requests
    };
    if !reductions.is_empty() {
        cells = reductions
            .iter()
            .map(|request| reduction_cell_reservation(plan, request, inference))
            .collect::<Result<_>>()?;
    }
    let record = Json::object(vec![
        (
            "operand_map",
            Json::Array(canonical.into_values().collect()),
        ),
        ("selection", Json::Array(selected)),
        ("cells", Json::Array(cells)),
        (
            if closure_references {
                "unit_closure_references_v1"
            } else {
                "unit_closures"
            },
            Json::Array(closures),
        ),
        ("source_request", plan.report.clone()),
        (
            "envelope_and_other_fixed_metadata_reservation",
            Json::string("x".repeat(65536)),
        ),
    ]);
    Ok(bounded(&record)?.len())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checked::check_and_plan;
    use std::fs;
    use std::os::unix::fs::{DirBuilderExt, MetadataExt};
    use std::path::PathBuf;
    use std::sync::atomic::{AtomicUsize, Ordering};
    const MEAN: &str = include_str!("../../../examples/SampleMeanDemo.sl");
    const BOTH: &str = include_str!("../../../examples/NormalLocationAndVariance.sl");
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    struct Root(PathBuf);
    impl Root {
        fn new() -> Self {
            let p = std::env::temp_dir().join(format!(
                "simlang-evaluation-{}-{}",
                std::process::id(),
                NEXT.fetch_add(1, Ordering::Relaxed)
            ));
            fs::DirBuilder::new().mode(0o700).create(&p).unwrap();
            Self(p)
        }
    }
    impl Drop for Root {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    fn prepared(source: &str) -> PreparedEvaluation {
        prepare(
            &check_and_plan(source.as_bytes(), "fixture.sl", None).unwrap(),
            OccurrenceOptions::new("evaluation-native-test"),
        )
        .unwrap()
    }
    fn fresh(source: &str) -> (Root, EvaluationStudy) {
        let root = Root::new();
        let study = prepared(source).create_under_root(&root.0).unwrap();
        (root, study)
    }
    fn producers(study: &mut EvaluationStudy) {
        let mut p = study.producer_mut().unwrap();
        while let Some(r) = p.next_request().unwrap() {
            p.step(&r).unwrap();
            if let Some(u) = p.pending_unit_reconciliation() {
                p.reconcile_unit(u).unwrap();
            }
        }
        p.reconcile().unwrap();
    }
    fn evaluations(study: &mut EvaluationStudy) {
        while let Some(r) = study.next_request().unwrap() {
            study.evaluate(&r).unwrap();
            if let Some(u) = study.pending_unit_closure() {
                study.close_unit(u).unwrap();
            }
        }
    }
    fn count(j: &Json, k: &str) -> usize {
        j.get(k).and_then(Json::as_number).unwrap()
    }
    fn files(study: &EvaluationStudy) -> BTreeMap<String, (u64, String)> {
        files_at(study.path())
    }

    fn files_at(path: &Path) -> BTreeMap<String, (u64, String)> {
        fs::read_dir(path)
            .unwrap()
            .map(|e| {
                let e = e.unwrap();
                let m = e.metadata().unwrap();
                (
                    e.file_name().to_str().unwrap().to_owned(),
                    (m.ino(), fs::read_to_string(e.path()).unwrap()),
                )
            })
            .collect()
    }
    fn recovery_fixture() -> (Root, Root, std::path::PathBuf, EvaluationStudy) {
        let source_root = Root::new();
        let source = source_root.0.join("original.sl");
        fs::write(&source, MEAN).unwrap();
        let root = Root::new();
        let document = check_and_plan(MEAN.as_bytes(), source.to_str().unwrap(), None).unwrap();
        let original = prepare(&document, OccurrenceOptions::new("same-binding-serial"))
            .unwrap()
            .create_under_root(&root.0)
            .unwrap();
        (source_root, root, source, original)
    }

    fn reopen_unstarted(source: &Path, root: &Path) -> Result<EvaluationStudy> {
        recover_unstarted_original(
            source,
            root,
            None,
            OccurrenceOptions::new("same-binding-serial"),
        )
    }

    #[test]
    fn original_unstarted_serial_recovery_produces_the_uninterrupted_scientific_report() {
        let (_source_root, original_root, source, original) = recovery_fixture();
        let original_schedule = original.producer.schedule_json().to_owned();
        let original_plan = original.prepared_json();
        let original_order = original.producer.executable_tasks().to_vec();
        let original_files = files(&original);
        assert!(reopen_unstarted(&source, &original_root.0).is_err());
        drop(original);
        let recovered = reopen_unstarted(&source, &original_root.0).unwrap();
        assert_eq!(recovered.producer.completed_steps(), 0);
        assert_eq!(recovered.completed_evaluations(), 0);
        assert_eq!(original_order, recovered.producer.executable_tasks());
        assert_eq!(original_schedule, recovered.producer.schedule_json());
        assert_eq!(original_plan, recovered.prepared_json());
        let activated = files(&recovered);
        assert_eq!(activated.len(), original_files.len() + 2);
        drop(recovered);

        let mut recovered = reopen_unstarted(&source, &original_root.0).unwrap();
        assert_eq!(files(&recovered), activated);
        producers(&mut recovered);
        evaluations(&mut recovered);
        let snapshot = recovered.seal().unwrap();
        let report = recovered.report(&snapshot).unwrap();
        recovered.verify_report(&report).unwrap();
        let recovered_files = files(&recovered);
        for (name, stamp_and_bytes) in activated {
            assert_eq!(recovered_files[&name], stamp_and_bytes);
        }
        assert_eq!(recovered_files["REPORT-000001.json"].1, report.to_json());
        assert_eq!(
            recovered.report(&snapshot).unwrap().to_json(),
            report.to_json()
        );

        let uninterrupted_root = Root::new();
        let document = check_and_plan(MEAN.as_bytes(), source.to_str().unwrap(), None).unwrap();
        let mut uninterrupted = prepare(&document, OccurrenceOptions::new("same-binding-serial"))
            .unwrap()
            .create_under_root(&uninterrupted_root.0)
            .unwrap();
        producers(&mut uninterrupted);
        evaluations(&mut uninterrupted);
        let uninterrupted_snapshot = uninterrupted.seal().unwrap();
        let uninterrupted_report = uninterrupted.report(&uninterrupted_snapshot).unwrap();
        assert_eq!(
            field(desc(&report.record), "tables").unwrap(),
            field(desc(&uninterrupted_report.record), "tables").unwrap(),
        );
        assert_eq!(
            recovered.producer.completed_steps(),
            uninterrupted.producer.completed_steps()
        );
        assert_eq!(recovered.completed_units(), uninterrupted.completed_units());
        assert_eq!(
            recovered.completed_evaluations(),
            uninterrupted.completed_evaluations()
        );
        let reference_files = files(&uninterrupted);
        for unit in 1..=recovered.completed_units() {
            let name = format!("UNIT-{unit:06}-CANDIDATE.json");
            let original = crate::recovery::decode_record(&reference_files[&name].1).unwrap();
            let resumed = crate::recovery::decode_record(&recovered_files[&name].1).unwrap();
            let original = desc(&original);
            let resumed = desc(&resumed);
            let original_packet = desc(field(original, "primitive_packet").unwrap());
            let resumed_packet = desc(field(resumed, "primitive_packet").unwrap());
            for key in [
                "slot",
                "address_token",
                "numerators",
                "start",
                "end",
                "steps",
            ] {
                assert_eq!(
                    field(original_packet, key).unwrap(),
                    field(resumed_packet, key).unwrap()
                );
            }
            let original_output = desc(&list(original, "outputs").unwrap()[0]);
            let resumed_output = desc(&list(resumed, "outputs").unwrap()[0]);
            assert_eq!(
                field(original_output, "value_bits").unwrap(),
                field(resumed_output, "value_bits").unwrap()
            );
        }
    }

    #[test]
    fn original_unstarted_serial_recovery_refuses_rehashed_plan_and_source_drift() {
        let (_source_root, root, source, original) = recovery_fixture();
        let plan = original.plan_record.clone();
        let plan_path = original.path().join(PLAN_FILE);
        drop(original);
        let mut descriptor = desc(&plan).clone();
        let Json::Object(fields) = &mut descriptor else {
            panic!("object descriptor required")
        };
        fields.iter_mut().find(|(key, _)| key == "plan").unwrap().1 = Json::Null;
        let changed = envelope("simlang/evaluation/bound-plan/v1", descriptor)
            .unwrap()
            .render();
        fs::write(&plan_path, &changed).unwrap();
        assert_eq!(
            reopen_unstarted(&source, &root.0).unwrap_err().code,
            "RECOVERY_EVALUATION_PLAN"
        );
        assert_eq!(fs::read_to_string(&plan_path).unwrap(), changed);
        fs::write(plan_path, plan.render()).unwrap();

        let mut recovered = reopen_unstarted(&source, &root.0).unwrap();
        let before = files(&recovered);
        fs::write(&source, format!("{MEAN}\n")).unwrap();
        assert!(recovered.producer_mut().is_err());
        assert_eq!(before, files(&recovered));
    }

    #[test]
    fn original_unstarted_serial_recovery_leaves_started_history_unchanged() {
        let (_source_root, root, source, mut original) = recovery_fixture();
        let mut producer = original.producer_mut().unwrap();
        let request = producer.next_request().unwrap().unwrap();
        producer.step(&request).unwrap();
        let before = files(&original);
        let path = original.path().to_path_buf();
        drop(original);
        assert!(reopen_unstarted(&source, &root.0).is_err());
        assert_eq!(fs::read_dir(&path).unwrap().count(), before.len());
        for (name, (inode, bytes)) in before {
            let path = path.join(name);
            assert_eq!(fs::metadata(&path).unwrap().ino(), inode);
            assert_eq!(fs::read_to_string(path).unwrap(), bytes);
        }
    }

    fn reopen_reconciled(source: &Path, root: &Path) -> Result<EvaluationStudy> {
        recover_reconciled_original(
            source,
            root,
            None,
            OccurrenceOptions::new("same-binding-serial"),
        )
    }

    #[test]
    fn original_reconciled_unit_recovery_continues_only_the_remaining_roster() {
        let (_source_root, root, source, mut original) = recovery_fixture();
        {
            let mut producer = original.producer_mut().unwrap();
            loop {
                let request = producer.next_request().unwrap().unwrap();
                producer.step(&request).unwrap();
                if let Some(unit) = producer.pending_unit_reconciliation() {
                    assert_eq!(unit, 1);
                    producer.reconcile_unit(unit).unwrap();
                    break;
                }
            }
        }
        let expected_next = original
            .producer
            .next_request()
            .unwrap()
            .unwrap()
            .task_identity()
            .to_owned();
        let original_steps = original.producer.completed_steps();
        let before = files(&original);
        drop(original);
        let mut recovered = reopen_reconciled(&source, &root.0).unwrap();
        assert_eq!(recovered.producer.completed_steps(), original_steps);
        assert_eq!(recovered.producer.completed_units(), 1);
        assert_eq!(
            recovered
                .producer
                .next_request()
                .unwrap()
                .unwrap()
                .task_identity(),
            expected_next
        );
        for (name, evidence) in before {
            assert_eq!(files(&recovered)[&name], evidence);
        }
        let activated = files(&recovered);
        drop(recovered);
        recovered = reopen_reconciled(&source, &root.0).unwrap();
        assert_eq!(files(&recovered), activated);
        producers(&mut recovered);
        evaluations(&mut recovered);
        let snapshot = recovered.seal().unwrap();
        let report = recovered.report(&snapshot).unwrap();
        recovered.verify_report(&report).unwrap();
        let after = files(&recovered);
        for (name, evidence) in activated {
            assert_eq!(after[&name], evidence);
        }
        let reference_root = Root::new();
        let document = check_and_plan(MEAN.as_bytes(), source.to_str().unwrap(), None).unwrap();
        let mut reference = prepare(&document, OccurrenceOptions::new("same-binding-serial"))
            .unwrap()
            .create_under_root(&reference_root.0)
            .unwrap();
        producers(&mut reference);
        evaluations(&mut reference);
        let reference_snapshot = reference.seal().unwrap();
        let reference_report = reference.report(&reference_snapshot).unwrap();
        assert_eq!(
            field(desc(&report.record), "tables").unwrap(),
            field(desc(&reference_report.record), "tables").unwrap()
        );
        assert_eq!(
            recovered.producer.completed_steps(),
            reference.producer.completed_steps()
        );
        assert_eq!(
            recovered.completed_evaluations(),
            reference.completed_evaluations()
        );
    }

    #[test]
    fn original_final_producer_reconciliation_can_be_reused_before_evaluation() {
        let (_source_root, root, source, mut original) = recovery_fixture();
        producers(&mut original);
        let before = files(&original);
        let original_steps = original.producer.completed_steps();
        drop(original);
        let mut recovered = reopen_reconciled(&source, &root.0).unwrap();
        assert_eq!(recovered.producer.completed_steps(), original_steps);
        assert!(recovered.producer.next_request().unwrap().is_none());
        evaluations(&mut recovered);
        let snapshot = recovered.seal().unwrap();
        let report = recovered.report(&snapshot).unwrap();
        recovered.verify_report(&report).unwrap();
        let after = files(&recovered);
        for (name, evidence) in before {
            assert_eq!(after[&name], evidence);
        }
    }

    fn reopen_evaluated(source: &Path, root: &Path) -> Result<EvaluationStudy> {
        recover_original(
            source,
            root,
            None,
            OccurrenceOptions::new("same-binding-serial"),
        )
    }

    #[test]
    fn original_completed_evaluation_recovery_reuses_the_exact_immutable_report() {
        let (_source_root, root, source, mut original) = recovery_fixture();
        producers(&mut original);
        evaluations(&mut original);
        let snapshot = original.seal().unwrap();
        let report = original.report(&snapshot).unwrap();
        let before = files(&original);
        let original_count = original.completed_evaluations();
        drop(original);
        let mut recovered = reopen_evaluated(&source, &root.0).unwrap();
        assert!(recovered.producer.next_request().unwrap().is_none());
        assert!(recovered.next_request().unwrap().is_none());
        assert_eq!(recovered.completed_evaluations(), original_count);
        assert_eq!(recovered.verified_original_evaluations, original_count);
        assert_eq!(recovered.invocations, 0);
        assert_eq!(recovered.snapshot_aggregate_reductions.get(), 0);
        let restored = recovered.seal().unwrap();
        let original_report = recovered.report(&restored).unwrap();
        assert_eq!(restored.to_json(), snapshot.to_json());
        assert_eq!(original_report.to_json(), report.to_json());
        assert!(
            recovered
                .verify_report(&original_report)
                .unwrap()
                .contains("\"status\":\"Current\"")
        );
        let after = files(&recovered);
        assert_eq!(after.len(), before.len() + 2);
        for (name, evidence) in before {
            assert_eq!(after[&name], evidence);
        }
        drop(recovered);
        let reopened = reopen_evaluated(&source, &root.0).unwrap();
        assert_eq!(files(&reopened), after);
    }

    fn evaluate_one_original_unit(study: &mut EvaluationStudy) {
        loop {
            let request = study.next_request().unwrap().unwrap();
            study.evaluate(&request).unwrap();
            if let Some(unit) = study.pending_unit_closure() {
                study.close_unit(unit).unwrap();
                break;
            }
        }
    }

    #[test]
    fn original_evaluation_prefix_continues_across_two_recovery_events_without_replay() {
        let (_source_root, root, source, mut original) = recovery_fixture();
        producers(&mut original);
        evaluate_one_original_unit(&mut original);
        let snapshot = original.seal().unwrap();
        let partial = original.report(&snapshot).unwrap();
        let original_count = original.completed_evaluations();
        let before = files(&original);
        drop(original);

        let mut resumed = reopen_evaluated(&source, &root.0).unwrap();
        assert_eq!(resumed.verified_original_evaluations, original_count);
        assert_eq!(resumed.invocations, 0);
        evaluate_one_original_unit(&mut resumed);
        let checkpoint = resumed.seal().unwrap();
        let checkpoint_report = resumed.report(&checkpoint).unwrap();
        let restored_count = resumed.completed_evaluations();
        assert_eq!(resumed.invocations, restored_count - original_count);
        let intermediate = files(&resumed);
        drop(resumed);

        let mut resumed = reopen_evaluated(&source, &root.0).unwrap();
        assert_eq!(resumed.verified_original_evaluations, restored_count);
        assert_eq!(resumed.invocations, 0);
        evaluations(&mut resumed);
        let final_snapshot = resumed.seal().unwrap();
        let final_report = resumed.report(&final_snapshot).unwrap();
        assert_eq!(
            resumed.invocations,
            resumed.completed_evaluations() - restored_count
        );
        assert!(
            resumed
                .verify_report(&partial)
                .unwrap()
                .contains("\"status\":\"Historical\"")
        );
        assert!(
            resumed
                .verify_report(&checkpoint_report)
                .unwrap()
                .contains("\"status\":\"Historical\"")
        );
        assert!(
            resumed
                .verify_report(&final_report)
                .unwrap()
                .contains("\"status\":\"Current\"")
        );
        let after = files(&resumed);
        for (name, evidence) in before.into_iter().chain(intermediate) {
            assert_eq!(after[&name], evidence);
        }
    }

    #[test]
    fn original_evaluation_recovery_refuses_a_rehashed_report_projection_and_bare_commit() {
        let (_source_root, root, source, mut original) = recovery_fixture();
        producers(&mut original);
        let request = original.next_request().unwrap().unwrap();
        original.evaluate(&request).unwrap();
        let bare = files(&original);
        let path = original.path().to_path_buf();
        drop(original);
        assert_eq!(
            reopen_evaluated(&source, &root.0).unwrap_err().code,
            "RECOVERY_EVALUATION_DURABILITY"
        );
        assert_eq!(fs::read_dir(&path).unwrap().count(), bare.len());
        for (name, (inode, bytes)) in bare {
            let path = path.join(name);
            assert_eq!(fs::metadata(&path).unwrap().ino(), inode);
            assert_eq!(fs::read_to_string(path).unwrap(), bytes);
        }

        let (_source_root, root, source, mut original) = recovery_fixture();
        producers(&mut original);
        evaluations(&mut original);
        let snapshot = original.seal().unwrap();
        let report = original.report(&snapshot).unwrap();
        let mut descriptor = desc(&report.record).clone();
        let Json::Object(fields) = &mut descriptor else {
            panic!("object descriptor required")
        };
        fields
            .iter_mut()
            .find(|(key, _)| key == "tables")
            .unwrap()
            .1 = Json::Array(Vec::new());
        let rehashed = envelope("simlang/evaluation/ScientificReport/v1", descriptor)
            .unwrap()
            .render();
        let report_path = original.path().join("REPORT-000001.json");
        drop(original);
        fs::write(&report_path, &rehashed).unwrap();
        assert_eq!(
            reopen_evaluated(&source, &root.0).unwrap_err().code,
            "RECOVERY_EVALUATION_RECORD"
        );
        assert_eq!(fs::read_to_string(report_path).unwrap(), rehashed);
    }

    #[test]
    fn recovery_after_sigkill_at_a_durable_unacknowledged_producer_cut() {
        use std::os::unix::process::ExitStatusExt;
        use std::process::{Command, Stdio};
        use std::time::{Duration, Instant};

        const CHILD_ROOT: &str = "SIMLANG_R2B_DURABLE_CUT_TEST_ROOT";
        if let Some(parent) = std::env::var_os(CHILD_ROOT).map(std::path::PathBuf::from) {
            let source = parent.join("original.sl");
            let document = check_and_plan(MEAN.as_bytes(), source.to_str().unwrap(), None).unwrap();
            let mut study = prepare(&document, OccurrenceOptions::new("same-binding-serial"))
                .unwrap()
                .create_under_root(&parent.join("original"))
                .unwrap();
            let producer = &mut study.producer;
            loop {
                let request = producer.next_request().unwrap().unwrap();
                producer.step(&request).unwrap();
                if producer.pending_unit_reconciliation() == Some(1) {
                    let error = producer.reconcile_unit_at_fault(1, 3).unwrap_err();
                    assert_eq!(error.code, "SERIAL_METADATA_TEST_FAULT");
                    assert_eq!(producer.completed_units(), 0);
                    let witness = parent.join("durable-cut-pending");
                    fs::write(&witness, producer.completed_steps().to_string()).unwrap();
                    fs::rename(witness, parent.join("durable-cut-unacknowledged")).unwrap();
                    std::thread::park_timeout(Duration::from_secs(60));
                    std::process::exit(1);
                }
            }
        }

        let parent = Root::new();
        let source = parent.0.join("original.sl");
        let root = parent.0.join("original");
        fs::write(&source, MEAN).unwrap();
        fs::DirBuilder::new().mode(0o700).create(&root).unwrap();
        let mut child = Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "evaluation::tests::recovery_after_sigkill_at_a_durable_unacknowledged_producer_cut"])
            .env(CHILD_ROOT, &parent.0)
            .stdout(Stdio::null())
            .spawn().unwrap();
        let ready = parent.0.join("durable-cut-unacknowledged");
        let deadline = Instant::now() + Duration::from_secs(30);
        while !ready.exists() && Instant::now() < deadline {
            assert!(child.try_wait().unwrap().is_none());
            std::thread::sleep(Duration::from_millis(10));
        }
        let recover = || {
            recover_original(
                &source,
                &root,
                None,
                OccurrenceOptions::new("same-binding-serial"),
            )
        };
        let live_owner = recover().unwrap_err().code;
        child.kill().unwrap();
        assert_eq!(child.wait().unwrap().signal(), Some(9));
        let original_steps = fs::read_to_string(ready).unwrap().parse::<usize>().unwrap();
        assert_eq!(live_owner, "RECOVERY_LIVE_OWNER");
        let store = root.join("results/sample-mean-demo");
        let before = files_at(&store);
        assert!(before.contains_key("UNIT-000001-RECONCILIATION.json"));

        let mut recovered = recover().unwrap();
        assert_eq!(recovered.producer.completed_units(), 1);
        assert_eq!(recovered.producer.completed_steps(), original_steps);
        assert_eq!(recovered.completed_evaluations(), 0);
        let producer_audit =
            crate::recovery::decode_record(&recovered.producer.audit_json().unwrap()).unwrap();
        let original_words = count(&producer_audit, "primitive_words_consumed");
        assert_eq!(original_words, 8);
        assert_eq!(count(&producer_audit, "recovered_executions"), 1);
        assert_eq!(
            count(&producer_audit, "verified_original_primitive_steps"),
            original_words
        );
        let authenticated = files(&recovered);
        for (name, evidence) in before {
            assert_eq!(authenticated[&name], evidence);
        }
        producers(&mut recovered);
        evaluations(&mut recovered);
        let snapshot = recovered.seal().unwrap();
        let report = recovered.report(&snapshot).unwrap();
        recovered.verify_report(&report).unwrap();
        let completed_files = files(&recovered);
        for (name, evidence) in authenticated {
            assert_eq!(completed_files[&name], evidence);
        }

        let producer_audit =
            crate::recovery::decode_record(&recovered.producer.audit_json().unwrap()).unwrap();
        let cumulative_words = count(&producer_audit, "primitive_words_consumed");
        assert_eq!(cumulative_words, 32);
        let new_words = cumulative_words - original_words;
        let completed = recovered.completed_units();
        let evaluated = recovered.completed_evaluations();
        assert_eq!(completed, 4);
        let process_evidence = format!(
            "SIGKILL signal 9 after directory sync and before reconciliation acknowledgement\noriginal preserved producer steps: {original_steps}\nretained original units: 1\nretained original primitive words: {original_words}\nnew primitive words: {new_words}\ncompleted registered units: {completed}\nevaluation invocations: {evaluated}\nreport identity: {}\n",
            report.identity(),
        );
        if let Some(path) = std::env::var_os("SIMLANG_R2B_PROCESS_EVIDENCE_DIR") {
            let path = std::path::PathBuf::from(path);
            fs::create_dir_all(&path).unwrap();
            fs::write(path.join("process-cut-accounting.txt"), &process_evidence).unwrap();
            fs::write(
                path.join("original-unit-reconciliation.json"),
                &files(&recovered)["UNIT-000001-RECONCILIATION.json"].1,
            )
            .unwrap();
            fs::write(path.join("recovered-public-report.json"), report.to_json()).unwrap();
        }
        print!("{process_evidence}");
    }

    #[test]
    fn original_evaluation_candidate_without_commit_is_not_recovered() {
        let (_source_root, root, source, mut original) = recovery_fixture();
        producers(&mut original);
        let request = original.next_request().unwrap().unwrap();
        original.evaluate_at_fault(&request, 6).unwrap_err();
        let before = files(&original);
        assert!(before.contains_key("EVALUATION-000001-CANDIDATE.json"));
        assert!(!before.contains_key("EVALUATION-000001-COMMIT.json"));
        let path = original.path().to_path_buf();
        drop(original);
        assert!(
            recover_original(
                &source,
                &root.0,
                None,
                OccurrenceOptions::new("same-binding-serial")
            )
            .is_err()
        );
        assert_eq!(files_at(&path), before);
    }

    #[test]
    fn exact_mean_cancellation_extremes_and_nearest_even_subnormal_boundaries() {
        assert_eq!(
            exact_mean(&[1e16, 1.0, -1e16]).unwrap().to_bits(),
            (1f64 / 3.0).to_bits()
        );
        assert_eq!(exact_mean(&[1e308, 1e308]).unwrap(), 1e308);
        assert_eq!(exact_mean(&[f64::MAX; 16]).unwrap(), f64::MAX);
        assert_eq!(exact_mean(&[-f64::MAX; 16]).unwrap(), -f64::MAX);
        assert_eq!(exact_mean(&[f64::MAX, -f64::MAX]).unwrap().to_bits(), 0);
        assert_eq!(exact_mean(&[-0.0, 0.0]).unwrap().to_bits(), 0);
        assert_eq!(exact_mean(&[f64::from_bits(1), 0.0]).unwrap().to_bits(), 0);
        assert_eq!(
            exact_mean(&[f64::from_bits(2), f64::from_bits(1)])
                .unwrap()
                .to_bits(),
            2
        );
        assert_eq!(
            exact_mean(&[1.0, f64::from_bits(1.0f64.to_bits() + 1)])
                .unwrap()
                .to_bits(),
            1.0f64.to_bits()
        );
        assert_eq!(
            exact_mean(&[
                f64::from_bits(1.0f64.to_bits() + 1),
                f64::from_bits(1.0f64.to_bits() + 2)
            ])
            .unwrap()
            .to_bits(),
            1.0f64.to_bits() + 2
        );
        assert!(exact_mean(&[]).is_err());
        assert!(exact_mean(&[0.0; 17]).is_err());
        assert!(exact_mean(&[f64::INFINITY]).is_err());
    }
    #[test]
    fn scaled_rmse_preserves_large_and_tiny_represented_error_factors() {
        for x in [1e308, 1e-308, f64::from_bits(1)] {
            let result = reduce("rmse", &[x, -x]).unwrap();
            assert_eq!(as_scalar(&result), x);
        }
        assert_eq!(as_scalar(&reduce("rmse", &[0.0, 0.0]).unwrap()), 0.0);
        assert!(
            contribution_value("bias", Ok(&Value::Rounded(f64::MAX)), &scalar(-f64::MAX)).is_err()
        );
    }
    #[test]
    fn exact_reference_and_closed_endpoint_membership_do_not_use_tolerance() {
        let exact = Json::object(vec![("definition_value", Json::string("1/2"))]);
        assert!(reference(&exact).unwrap().is_ok());
        let nonexact = Json::object(vec![("definition_value", Json::string("1/3"))]);
        assert_eq!(
            reference(&nonexact).unwrap().unwrap_err().0,
            "EVALUATION_REFERENCE_NOT_EXACT"
        );
        let truth = scalar(1.0);
        for interval in [
            Value::Interval(1.0, 2.0),
            Value::Interval(0.0, 1.0),
            Value::Interval(1.0, 1.0),
        ] {
            assert_eq!(
                as_scalar(&contribution_value("coverage", Ok(&interval), &truth).unwrap()),
                1.0
            );
        }
        let above = Value::Interval(f64::from_bits(1.0f64.to_bits() + 1), 2.0);
        assert_eq!(
            as_scalar(&contribution_value("coverage", Ok(&above), &truth).unwrap()),
            0.0
        );
        let below = Value::Interval(0.0, f64::from_bits(1.0f64.to_bits() - 1));
        assert_eq!(
            as_scalar(&contribution_value("coverage", Ok(&below), &truth).unwrap()),
            0.0
        );
    }
    #[test]
    fn complete_source_rosters_produce_immutable_reports_and_exact_unit_closures() {
        for (source, tasks, units) in [(MEAN, 8, 4), (BOTH, 24, 8)] {
            let (_root, mut study) = fresh(source);
            producers(&mut study);
            evaluations(&mut study);
            assert_eq!(study.completed_evaluations(), tasks);
            assert_eq!(study.completed_units(), units);
            let snapshot = study.seal().unwrap();
            let report = study.report(&snapshot).unwrap();
            assert_eq!(
                desc(&snapshot.record)
                    .get("completion")
                    .and_then(Json::as_str),
                Some("CompleteEvaluationRoster")
            );
            assert!(
                list(desc(&snapshot.record), "cells")
                    .unwrap()
                    .iter()
                    .all(|c| c.get("status").and_then(Json::as_str) == Some("Available"))
            );
            assert!(
                study
                    .verify_report(&report)
                    .unwrap()
                    .contains("\"status\":\"Current\"")
            );
            assert_eq!(
                count(&study.audit(true), "scientific_units_completed"),
                units
            );
            assert!(!report.to_json().contains("operand_outcome"));
            assert!(!report.to_json().contains("reference_target"));
            assert!(!report.to_json().contains("value_bits"));
            for closure in &study.closures {
                assert!(
                    list(desc(closure), "producer_and_declaration_tasks")
                        .unwrap()
                        .iter()
                        .all(|t| t.get("role").and_then(Json::as_str) != Some("Evaluation"))
                );
            }
        }
    }
    #[test]
    fn partial_snapshot_and_report_remain_unchanged_after_original_work_advances() {
        let (_root, mut study) = fresh(MEAN);
        producers(&mut study);
        let empty = study.seal().unwrap();
        let empty_report = study.report(&empty).unwrap();
        let first = study.next_request().unwrap().unwrap();
        study.evaluate(&first).unwrap();
        let partial = study.seal().unwrap();
        let report = study.report(&partial).unwrap();
        let bytes = (partial.to_json(), report.to_json());
        assert_eq!(
            count(desc(&partial.record), "scientific_units_completed"),
            0
        );
        assert!(
            list(desc(&partial.record), "cells")
                .unwrap()
                .iter()
                .all(|c| c.get("denominator") == Some(&Json::Null))
        );
        evaluations(&mut study);
        let final_snapshot = study.seal().unwrap();
        let final_report = study.report(&final_snapshot).unwrap();
        assert_eq!(bytes, (partial.to_json(), report.to_json()));
        assert_eq!(
            count(desc(&partial.record), "evaluation_tasks_completed"),
            1
        );
        assert!(
            study
                .verify_report(&report)
                .unwrap()
                .contains("\"status\":\"Historical\"")
        );
        assert!(
            study
                .verify_report(&empty_report)
                .unwrap()
                .contains("\"status\":\"Historical\"")
        );
        assert!(
            study
                .verify_report(&final_report)
                .unwrap()
                .contains("\"status\":\"Current\"")
        );
    }
    #[test]
    fn replay_and_same_cut_seals_reports_preserve_files_and_actual_work() {
        let (_root, mut study) = fresh(MEAN);
        producers(&mut study);
        let first = study.next_request().unwrap().unwrap();
        let original = study.evaluate(&first).unwrap();
        evaluations(&mut study);
        let snapshot = study.seal().unwrap();
        let report = study.report(&snapshot).unwrap();
        let before = files(&study);
        assert_eq!(study.evaluate(&first).unwrap(), original);
        study.close_unit(1).unwrap();
        assert_eq!(study.seal().unwrap().to_json(), snapshot.to_json());
        assert_eq!(study.report(&snapshot).unwrap().to_json(), report.to_json());
        assert_eq!(before, files(&study));
        assert_eq!(study.invocations, 8);
        assert_eq!(study.snapshot_aggregate_reductions.get(), 2);
        assert_eq!(study.commits, 8);
        assert_eq!(study.closures.len(), 4);
    }
    #[test]
    fn incomplete_producers_unknown_nonmetric_future_foreign_and_imports_refuse_without_work() {
        let (_root, mut study) = fresh(MEAN);
        assert_eq!(
            study.next_request().unwrap_err().code,
            "EVALUATION_PRODUCERS_INCOMPLETE"
        );
        assert_eq!(
            study.seal().unwrap_err().code,
            "EVALUATION_PRODUCERS_INCOMPLETE"
        );
        producers(&mut study);
        let before = files(&study);
        assert_eq!(
            study.request_task("unknown").unwrap_err().code,
            "EVALUATION_TASK_SCOPE"
        );
        assert_eq!(
            study
                .request_task(&study.producer.executable_tasks()[0])
                .unwrap_err()
                .code,
            "EVALUATION_TASK_SCOPE"
        );
        let last = study
            .request_task(study.plan.tasks.last().unwrap().id())
            .unwrap();
        assert_eq!(
            study.evaluate(&last).unwrap_err().code,
            "EVALUATION_TASK_ORDER"
        );
        let (_other_root, mut other) = fresh(MEAN);
        producers(&mut other);
        let request = other.next_request().unwrap().unwrap();
        assert_eq!(
            study.evaluate(&request).unwrap_err().code,
            "EVALUATION_FOREIGN_REQUEST"
        );
        assert_eq!(
            study.refuse_imported_report(b"{}").unwrap_err().code,
            "EVALUATION_REPORT_IMPORT_UNAVAILABLE"
        );
        assert_eq!(before, files(&study));
        assert_eq!(study.invocations, 0);
    }
    #[test]
    fn original_owner_rejects_foreign_opaque_snapshots_and_reports() {
        let (_root, mut study) = fresh(MEAN);
        producers(&mut study);
        let snapshot = study.seal().unwrap();
        let report = study.report(&snapshot).unwrap();
        let (_other_root, mut other) = fresh(MEAN);
        producers(&mut other);
        let before = files(&other);
        assert_eq!(
            other.report(&snapshot).unwrap_err().code,
            "EVALUATION_FOREIGN_SNAPSHOT"
        );
        assert_eq!(
            other.verify_report(&report).unwrap_err().code,
            "EVALUATION_FOREIGN_REPORT"
        );
        assert_eq!(before, files(&other));
    }
    #[test]
    fn unit_closure_is_required_before_next_unit_and_never_counts_pending_tasks() {
        let (_root, mut study) = fresh(MEAN);
        producers(&mut study);
        let first = study.next_request().unwrap().unwrap();
        study.evaluate(&first).unwrap();
        assert!(study.close_unit(1).is_err());
        assert_eq!(study.completed_units(), 0);
        let second = study.next_request().unwrap().unwrap();
        study.evaluate(&second).unwrap();
        let third = study.next_request().unwrap().unwrap();
        assert_eq!(
            study.evaluate(&third).unwrap_err().code,
            "EVALUATION_UNIT_CLOSURE_REQUIRED"
        );
        assert!(study.seal().is_err());
        study.close_unit(1).unwrap();
        assert_eq!(study.completed_units(), 1);
        study.evaluate(&third).unwrap();
    }
    #[test]
    fn evaluation_publication_faults_keep_positive_work_and_original_owner_held() {
        for fault in 1..=9 {
            let (_root, mut study) = fresh(MEAN);
            producers(&mut study);
            let request = study.next_request().unwrap().unwrap();
            let error = study.evaluate_at_fault(&request, fault).unwrap_err();
            assert_eq!(error.code, "SERIAL_METADATA_TEST_FAULT");
            assert_eq!(study.invocations, usize::from(fault >= 4));
            assert_eq!(study.candidates, usize::from(fault >= 4));
            assert_eq!(study.commits, 0);
            assert!(study.publication_unconfirmed);
            assert!(study.active.is_some());
            assert!(
                study.audit(false).get("committed_evaluation_task_versions") == Some(&Json::Null)
            );
            assert!(study.evaluate(&request).is_err());
            assert!(study.seal().is_err());
            assert!(study.producer_mut().is_err());
        }
    }
    #[test]
    fn closure_snapshot_and_report_publication_faults_preserve_prior_materializations() {
        for kind in ["closure", "snapshot", "report"] {
            for fault in 1..=3 {
                let (_root, mut study) = fresh(MEAN);
                producers(&mut study);
                if kind == "closure" {
                    for _ in 0..2 {
                        let request = study.next_request().unwrap().unwrap();
                        study.evaluate(&request).unwrap();
                    }
                    assert!(study.close_unit_at_fault(1, fault).is_err());
                    assert_eq!(study.commits, 2);
                    assert_eq!(study.closures.len(), 0);
                } else {
                    evaluations(&mut study);
                    if kind == "snapshot" {
                        assert!(study.seal_at_fault(fault).is_err());
                        assert!(study.snapshots.is_empty());
                    } else {
                        let snapshot = study.seal().unwrap();
                        assert!(study.report_at_fault(&snapshot, fault).is_err());
                        assert_eq!(study.snapshots.len(), 1);
                        assert!(study.reports.is_empty());
                    }
                    assert_eq!(study.commits, 8);
                    assert_eq!(study.closures.len(), 4);
                }
                assert_eq!(
                    study.snapshot_aggregate_reductions.get(),
                    if kind == "closure" { 0 } else { 2 }
                );
                assert_eq!(
                    count(&study.audit(false), "snapshot_aggregate_reductions"),
                    if kind == "closure" { 0 } else { 2 }
                );
                assert_eq!(count(&study.audit(false), "report_aggregate_reductions"), 0);
                assert!(study.held.borrow().is_some());
                assert!(study.publication_unconfirmed);
                assert!(study.seal().is_err());
            }
        }
    }
    #[test]
    fn byte_identical_archived_replacement_refuses_new_seals_and_historical_report_current_use() {
        let (_root, mut study) = fresh(MEAN);
        producers(&mut study);
        let first = study.next_request().unwrap().unwrap();
        study.evaluate(&first).unwrap();
        let snapshot = study.seal().unwrap();
        let report = study.report(&snapshot).unwrap();
        let bytes = report.to_json();
        let path = study.path().join("EVALUATION-000001-CANDIDATE.json");
        let old = fs::read(&path).unwrap();
        fs::remove_file(&path).unwrap();
        fs::write(&path, old).unwrap();
        assert!(study.verify_report(&report).is_err());
        assert!(study.seal().is_err());
        assert_eq!(bytes, report.to_json());
        assert_eq!(study.commits, 1);
        assert_eq!(study.invocations, 1);
        assert_eq!(study.reports.len(), 1);
    }
    #[test]
    fn numerical_unavailability_withholds_only_dependent_cells_and_closes_original_units() {
        let source = MEAN
            .replace("replicates = 4", "replicates = 1")
            .replace(
                "m = mean(X)",
                "m = mean(X)\n    d = m - m\n    broken = 1 / d",
            )
            .replace(
                "output estimate : Estimate(T) = m",
                "output estimate : Estimate(T) = broken",
            );
        assert_ne!(source, MEAN);
        let (_root, mut study) = fresh(&source);
        producers(&mut study);
        evaluations(&mut study);
        let snapshot = study.seal().unwrap();
        assert_eq!(study.closures.len(), 1);
        assert!(
            study
                .closures
                .iter()
                .all(|c| desc(c).get("status").and_then(Json::as_str)
                    == Some("CompletedWithUnavailable"))
        );
        assert!(list(desc(&snapshot.record), "cells").unwrap().iter().all(
            |c| c.get("denominator") == Some(&Json::Null)
                && c.get("reason").and_then(Json::as_str)
                    == Some("UnavailableMandatoryContribution")
        ));
    }
    #[test]
    fn unavailable_unused_output_closes_with_unavailability_without_withholding_independent_metrics()
     {
        let source=MEAN.replace("replicates = 4","replicates = 1").replace("m = mean(X)","m = mean(X)\n    d = m - m\n    se = sqrt(1 / (d^2))").replace("output estimate : Estimate(T) = m","output estimate : Estimate(T) = m\n    output standard_error : StandardError(T) = se");
        let (_root, mut study) = fresh(&source);
        producers(&mut study);
        evaluations(&mut study);
        let snapshot = study.seal().unwrap();
        assert_eq!(
            desc(&study.closures[0])
                .get("status")
                .and_then(Json::as_str),
            Some("CompletedWithUnavailable")
        );
        assert!(count(desc(&study.closures[0]), "unavailable_producer_tasks") > 0);
        assert_eq!(
            count(desc(&study.closures[0]), "unavailable_evaluation_tasks"),
            0
        );
        assert!(
            list(desc(&snapshot.record), "cells")
                .unwrap()
                .iter()
                .all(|c| c.get("status").and_then(Json::as_str) == Some("Available"))
        );
    }
    #[test]
    fn source_bound_mixed_metrics_preserve_available_cells_and_unavailable_reasons() {
        let source=MEAN.replace("replicates = 4","replicates = 1").replace("m = mean(X)","m = mean(X)\n    d = m - m\n    broken = 1 / d").replace("output estimate : Estimate(T) = m","output estimate : Estimate(T) = m\n    output broken_estimate : Estimate(T) = broken").replace("Bias = bias(Average.estimate, uncertainty = none)","Bias = bias(Average.estimate, uncertainty = none)\n        UnavailableBias = bias(Average.broken_estimate, uncertainty = none)");
        let (_root, mut study) = fresh(&source);
        producers(&mut study);
        evaluations(&mut study);
        let snapshot = study.seal().unwrap();
        let cells = list(desc(&snapshot.record), "cells").unwrap();
        assert_eq!(
            cells
                .iter()
                .filter(|c| c.get("status").and_then(Json::as_str) == Some("Available"))
                .count(),
            2
        );
        assert_eq!(
            cells
                .iter()
                .filter(|c| c.get("status").and_then(Json::as_str) == Some("Withheld"))
                .count(),
            1
        );
        assert_eq!(
            desc(&study.closures[0])
                .get("status")
                .and_then(Json::as_str),
            Some("CompletedWithUnavailable")
        );
    }
    #[test]
    fn repeated_report_tables_and_complete_expanded_shape_refuse_before_root() {
        let root = Root::new();
        let source = MEAN.replace("table(Bias, RMSE)", &"table(Bias, RMSE)\n    ".repeat(2000));
        let doc = check_and_plan(source.as_bytes(), "oversized.sl", None).unwrap();
        let error = prepare(&doc, OccurrenceOptions::new("shape-control")).unwrap_err();
        assert_eq!(error.code, "EVALUATION_REPORT_TABLE_LIMIT");
        assert!(!error.store_accessed);
        assert_eq!(fs::read_dir(&root.0).unwrap().count(), 0);
    }
    #[test]
    fn original_owner_is_latched_and_cannot_be_replaced_with_another_live_controller() {
        let (_root, mut study) = fresh(MEAN);
        let (_other_root, mut other) = fresh(MEAN);
        let a = files(&study);
        let b = files(&other);
        std::mem::swap(&mut study.producer, &mut other.producer);
        assert_eq!(
            study.producer_mut().unwrap_err().code,
            "EVALUATION_OWNER_MISMATCH"
        );
        assert_eq!(other.seal().unwrap_err().code, "EVALUATION_OWNER_MISMATCH");
        assert_eq!(a, files(&other));
        assert_eq!(b, files(&study));
        assert_eq!(study.invocations, 0);
        assert_eq!(other.invocations, 0);
    }
    #[test]
    fn post_root_plan_publication_failure_preserves_store_access_and_upstream_audit() {
        for fault in 1..=3 {
            let root = Root::new();
            let error = prepared(MEAN)
                .create_under_root_at_fault(&root.0, fault)
                .unwrap_err();
            assert!(error.store_accessed);
            assert_eq!(error.code, "SERIAL_METADATA_TEST_FAULT");
            assert!(
                error
                    .upstream
                    .as_ref()
                    .is_some_and(|s| s.contains("SimLang-Serial-Audit-v1"))
            );
            assert!(fs::read_dir(&root.0).unwrap().count() > 0);
        }
    }
    #[test]
    fn combined_resources_and_record_shape_are_admitted_before_root() {
        let mut prepared = prepared(MEAN);
        let root = Root::new();
        prepared.plan.additional_history = usize::MAX;
        let error = prepared.create_under_root(&root.0).unwrap_err();
        assert_eq!(error.code, "EVALUATION_RESOURCE_LIMIT");
        assert_eq!(fs::read_dir(&root.0).unwrap().count(), 0);
    }
}
