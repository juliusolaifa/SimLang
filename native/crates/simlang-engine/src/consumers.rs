//! Governed, sequential observation and method graph tasks for one committed unit.
//!
//! Every registered node has its own durable BEGIN and accepted cut. The source
//! checker and pure numerical evaluator are reused; exported records never create
//! execution authority. Only the original live owner may resolve its own request.
use crate::commitment::{self, CommitRequest, ConsumerParent};
use crate::exact::Exact;
use crate::frontend::Json;
use crate::identity::{self, CanonicalValue};
use crate::occurrence::OccurrenceStore;
use crate::realization::{self, RealizationError, Value};
use std::cell::{Cell, RefCell};
use std::collections::{BTreeMap, BTreeSet};
use std::fs::{self, File, Metadata, OpenOptions};
use std::io::{Read, Write};
use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
use std::path::Path;

pub const PROFILE_ID: &str = "source-bound-governed-consumers-v1";
pub const MAX_CONSUMER_TASKS: usize = 256;
pub const MAX_RECORD_BYTES: usize = 4 * 1024 * 1024;
pub const MAX_HISTORY_BYTES: usize = 128 * 1024 * 1024;
type Numeric = std::result::Result<Value, RealizationError>;
pub type Result<T> = std::result::Result<T, ConsumerError>;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ConsumerError {
    pub code: &'static str,
    pub message: String,
    progress: Json,
}
impl ConsumerError {
    fn new(code: &'static str, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
            progress: Json::Null,
        }
    }
    fn bind(mut self, store: &OccurrenceStore) -> Self {
        self.progress = store.consumers.json();
        self
    }
    pub fn to_json(&self) -> String {
        Json::object(vec![
            ("schema", Json::string("SimLang-ConsumerDiagnostic-v1")),
            ("status", Json::string("Refused")),
            ("code", Json::string(self.code)),
            ("message", Json::string(&self.message)),
            ("consumer_progress", self.progress.clone()),
            ("current_access_authorized", Json::Bool(false)),
            ("scientific_units_completed", Json::number(0)),
            ("reports", Json::number(0)),
            ("resume_authorized", Json::Bool(false)),
        ])
        .render()
    }
}
impl std::fmt::Display for ConsumerError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}
impl std::error::Error for ConsumerError {}
impl From<crate::occurrence::OccurrenceError> for ConsumerError {
    fn from(e: crate::occurrence::OccurrenceError) -> Self {
        Self::new(e.code, e.message)
    }
}
impl From<commitment::CommitmentError> for ConsumerError {
    fn from(e: commitment::CommitmentError) -> Self {
        Self::new(e.code, e.message)
    }
}
fn require(ok: bool, code: &'static str, message: &str) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(ConsumerError::new(code, message))
    }
}
fn io(e: std::io::Error) -> ConsumerError {
    ConsumerError::new("CONSUMER_STORE_IO", e.to_string())
}
fn field<'a>(j: &'a Json, name: &str) -> Result<&'a Json> {
    j.get(name)
        .ok_or_else(|| ConsumerError::new("CONSUMER_DESCRIPTOR", format!("missing {name}")))
}
fn text<'a>(j: &'a Json, name: &str) -> Result<&'a str> {
    field(j, name)?
        .as_str()
        .ok_or_else(|| ConsumerError::new("CONSUMER_DESCRIPTOR", format!("expected text {name}")))
}
fn list<'a>(j: &'a Json, name: &str) -> Result<&'a [Json]> {
    field(j, name)?
        .as_array()
        .ok_or_else(|| ConsumerError::new("CONSUMER_DESCRIPTOR", format!("expected array {name}")))
}
fn canonical(j: &Json) -> CanonicalValue {
    match j {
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
fn bounded(j: &Json) -> Result<String> {
    let bytes = j.render();
    require(
        bytes.len() <= MAX_RECORD_BYTES,
        "CONSUMER_RESOURCE_LIMIT",
        "complete record exceeds registered bound",
    )?;
    Ok(bytes)
}
fn envelope(domain: &str, descriptor: Json) -> Result<Json> {
    let id = identity::identify(domain, &canonical(&descriptor))
        .map_err(|e| ConsumerError::new(e.code, e.message))?;
    let j = Json::object(vec![
        ("identity", Json::string(id.sha256)),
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
fn numeric_json(value: &Numeric) -> Json {
    match value {
        Ok(v) => Json::object(vec![
            ("status", Json::string("Available")),
            ("code", Json::Null),
            ("value", v.json()),
        ]),
        Err(e) => Json::object(vec![
            ("status", Json::string("NumericalUnavailable")),
            ("code", Json::string(e.code)),
            ("reason", Json::string(&e.message)),
            ("value", Json::Null),
        ]),
    }
}
fn exact_value(j: &Json) -> Result<Numeric> {
    Ok(match j {
        Json::String(s) => Ok(Value::Exact(
            Exact::parse(s).map_err(|e| ConsumerError::new(e.code, e.message))?,
        )),
        Json::Bool(b) => Ok(Value::Boolean(*b)),
        _ => {
            return Err(ConsumerError::new(
                "CONSUMER_DECLARATION",
                "unsupported exact declaration carrier",
            ));
        }
    })
}

#[derive(Debug, Clone)]
struct Task {
    registered: Json,
    kind: &'static str,
    name: String,
    ty: Json,
    expression: Option<Json>,
    declaration: Json,
    method_owner: Option<String>,
}
impl Task {
    fn id(&self) -> &str {
        self.registered
            .get("identity")
            .and_then(Json::as_str)
            .expect("registered identity")
    }
    fn descriptor(&self) -> &Json {
        self.registered
            .get("descriptor")
            .expect("registered descriptor")
    }
    fn node(&self) -> &Json {
        self.descriptor().get("node").expect("registered node")
    }
    fn logical(&self) -> &str {
        self.descriptor()
            .get("logical_node")
            .and_then(Json::as_str)
            .expect("logical node")
    }
    fn json(&self) -> Json {
        Json::object(vec![
            ("task", self.registered.clone()),
            ("kind", Json::string(self.kind)),
            ("name", Json::string(&self.name)),
            ("type", self.ty.clone()),
            ("expression", self.expression.clone().unwrap_or(Json::Null)),
            ("declaration", self.declaration.clone()),
            (
                "method_owner",
                self.method_owner.as_ref().map_or(Json::Null, Json::string),
            ),
        ])
    }
}
/// A selection descriptor only; it cannot be imported as execution authority.
#[derive(Debug)]
pub struct ConsumerTask {
    task: Task,
}
impl ConsumerTask {
    pub(crate) fn evaluation_descriptor(&self) -> Json {
        self.task.json()
    }
    pub fn identity(&self) -> &str {
        self.task.id()
    }
    pub fn logical_node(&self) -> &str {
        self.task.logical()
    }
    pub fn operation(&self) -> &str {
        self.task
            .descriptor()
            .get("operation")
            .and_then(Json::as_str)
            .expect("operation")
    }
    pub fn to_json(&self) -> String {
        self.task.json().render()
    }
}
fn scenario<'a>(store: &'a OccurrenceStore, parent: &ConsumerParent) -> Result<&'a Json> {
    let sid = text(
        field(&parent.witness.source().task, "descriptor")?,
        "scenario",
    )?;
    list(
        field(
            store.consumer_document().scientific_descriptor(),
            "descriptor",
        )?,
        "scenarios",
    )?
    .iter()
    .find(|s| s.get("identity").and_then(Json::as_str) == Some(sid))
    .ok_or_else(|| ConsumerError::new("CONSUMER_UNIT", "committed scenario is absent"))
}
fn derive_tasks_from(
    document: &crate::checked::VerifiedDocument,
    roster: &[crate::occurrence::RegisteredTask],
    generator_task: &Json,
) -> Result<Vec<Task>> {
    let pd = field(generator_task, "descriptor")?;
    let sid = text(pd, "scenario")?;
    let s = list(
        field(document.scientific_descriptor(), "descriptor")?,
        "scenarios",
    )?
    .iter()
    .find(|s| s.get("identity").and_then(Json::as_str) == Some(sid))
    .ok_or_else(|| ConsumerError::new("CONSUMER_UNIT", "registered scenario is absent"))?;
    let replicate = field(pd, "replicate")?;
    let sid = text(s, "identity")?;
    let registered: BTreeMap<_, _> = roster
        .iter()
        .filter(|t| t.scenario() == sid && Json::number(t.replicate() as usize) == *replicate)
        .map(|t| (t.logical_node().to_owned(), t.identity().to_owned()))
        .collect();
    let mut tasks = Vec::new();
    let mut push = |logical: String,
                    kind,
                    name: &str,
                    ty: Json,
                    expression: Option<Json>,
                    declaration: Json,
                    owner: Option<String>|
     -> Result<()> {
        let id = registered.get(&logical).ok_or_else(|| {
            ConsumerError::new(
                "CONSUMER_TASK_BINDING",
                "source-derived node is not registered for exact unit",
            )
        })?;
        let registered_task = roster
            .iter()
            .find(|task| task.identity() == id)
            .expect("retained registered task");
        if registered_task.operation() == "conditional.not_applicable" {
            let expression = expression.as_ref().ok_or_else(|| {
                ConsumerError::new(
                    "CONDITIONAL_PLAN",
                    "inactive role requires its checked expression",
                )
            })?;
            require(
                text(expression, "tag")? == "registered_family_case"
                    && field(expression, "selected")? == &Json::Bool(false)
                    && field(expression, "selected_expression")? == &Json::Null,
                "CONDITIONAL_PLAN",
                "inactive role has an inconsistent execution plan",
            )?;
            return Ok(());
        }
        tasks.push(Task {
            registered: registered_task.evidence().clone(),
            kind,
            name: name.to_owned(),
            ty,
            expression,
            declaration,
            method_owner: owner,
        });
        Ok(())
    };
    for obs in list(s, "observed")? {
        push(
            text(obs, "projection")?.to_owned(),
            "observation",
            text(obs, "name")?,
            field(obs, "type")?.clone(),
            None,
            obs.clone(),
            None,
        )?;
    }
    if let Some(shared) = s.get("shared_operations") {
        for output in shared.as_array().ok_or_else(|| {
            ConsumerError::new("CONSUMER_TASK_BINDING", "invalid shared operation roster")
        })? {
            push(
                text(output, "producer")?.to_owned(),
                "shared_operation",
                text(output, "name")?,
                field(output, "type")?.clone(),
                Some(field(output, "expression")?.clone()),
                output.clone(),
                None,
            )?;
        }
    }
    for method in list(s, "methods")? {
        let owner = text(method, "owner")?;
        for input in list(method, "inputs")? {
            let name = text(input, "name")?;
            push(
                key("input", &[owner, name]),
                "input",
                name,
                field(input, "expected")?.clone(),
                None,
                input.clone(),
                Some(owner.to_owned()),
            )?;
        }
        for local in list(method, "locals")? {
            let name = text(local, "name")?;
            push(
                key("local", &[owner, name]),
                "local",
                name,
                field(local, "type")?.clone(),
                Some(field(local, "expression")?.clone()),
                local.clone(),
                Some(owner.to_owned()),
            )?;
        }
        for port in list(method, "ports")? {
            let name = text(port, "name")?;
            push(
                key("output", &[owner, name]),
                "output",
                name,
                field(port, "type")?.clone(),
                Some(field(port, "expression")?.clone()),
                port.clone(),
                Some(owner.to_owned()),
            )?;
        }
    }
    require(
        !tasks.is_empty() && tasks.len() <= MAX_CONSUMER_TASKS,
        "CONSUMER_RESOURCE_LIMIT",
        "selected complete unit consumer roster exceeds 256 nodes",
    )?;
    Ok(tasks)
}

fn derive_tasks(store: &OccurrenceStore, parent: &ConsumerParent) -> Result<Vec<Task>> {
    derive_tasks_from(
        store.consumer_document(),
        store.tasks(),
        &parent.witness.source().task,
    )
}
pub(crate) fn planned_tasks(
    prepared: &crate::occurrence::PreparedOccurrence,
    generator: &str,
) -> Result<Vec<ConsumerTask>> {
    let task = prepared.task_evidence(generator).ok_or_else(|| {
        ConsumerError::new("CONSUMER_TASK_BINDING", "generator is not registered")
    })?;
    derive_tasks_from(prepared.document(), prepared.tasks(), &task).map(|tasks| {
        tasks
            .into_iter()
            .map(|task| ConsumerTask { task })
            .collect()
    })
}

#[derive(Debug, Clone)]
struct Input {
    witness: Json,
    value: Option<Numeric>,
}
fn inputs(
    store: &OccurrenceStore,
    parent: &ConsumerParent,
    task: &Task,
) -> Result<BTreeMap<String, Input>> {
    let desc = field(
        store.consumer_document().scientific_descriptor(),
        "descriptor",
    )?;
    let graph = field(desc, "graph")?;
    let nodes: BTreeMap<_, _> = list(graph, "nodes")?
        .iter()
        .map(|n| Ok((text(n, "id")?, n)))
        .collect::<Result<_>>()?;
    let grants: BTreeMap<_, _> = list(graph, "grants")?
        .iter()
        .map(|g| Ok((text(g, "id")?, g)))
        .collect::<Result<_>>()?;
    let parent_task = field(&parent.witness.source().task, "descriptor")?;
    let s = scenario(store, parent)?;
    let sid = text(s, "identity")?;
    let mut values = BTreeMap::new();
    for edge in list(task.node(), "inputs")? {
        let producer = text(edge, "producer")?;
        let node = nodes
            .get(producer)
            .ok_or_else(|| ConsumerError::new("CONSUMER_PRODUCER", "source producer is absent"))?;
        let grant = grants.get(text(edge, "grant")?).ok_or_else(|| {
            ConsumerError::new("CONSUMER_GRANT", "exact consumer grant is absent")
        })?;
        require(
            text(grant, "producer")? == producer
                && text(grant, "port")? == text(edge, "port")?
                && text(grant, "consumer")? == task.logical()
                && text(grant, "kind")? == text(edge, "required_grant")?,
            "CONSUMER_GRANT",
            "producer, port, consumer and purpose must match exact source grant",
        )?;
        let outputs = list(node, "outputs")?;
        require(
            outputs.len() == 1
                && text(&outputs[0], "name")? == text(edge, "port")?
                && field(&outputs[0], "type")? == field(edge, "type")?,
            "CONSUMER_PORT_TYPE",
            "producer port and requested type differ",
        )?;
        let operation = text(node, "operation")?;
        let (origin, provenance, value) = if producer == text(parent_task, "logical_node")? {
            require(
                task.kind == "observation" && text(edge, "required_grant")? == "internal",
                "CONSUMER_PRIVATE_SAMPLE",
                "private generator payload requires its exact observation projection",
            )?;
            let v = parent
                .witness
                .sample()
                .map(Value::Vector)
                .map_err(|reason| RealizationError {
                    code: "CONSUMER_UPSTREAM_NUMERICAL_UNAVAILABLE",
                    message: reason,
                });
            ("accepted_generator", parent.cut.clone(), Some(v))
        } else if operation == "design_literal" || operation == "exact_literal" {
            require(
                list(node, "inputs")?.is_empty(),
                "CONSUMER_DECLARATION",
                "exact declaration must be dependency-free",
            )?;
            let declaration = if operation == "design_literal" {
                list(s, "factors")?
                    .iter()
                    .find(|f| {
                        f.get("name")
                            .and_then(Json::as_str)
                            .is_some_and(|n| key("factor", &[sid, n]) == producer)
                    })
                    .ok_or_else(|| {
                        ConsumerError::new("CONSUMER_DECLARATION", "factor not in exact scenario")
                    })?
                    .clone()
            } else {
                require(
                    task.kind == "input"
                        && text(field(&task.declaration, "source")?, "form")? == "literal",
                    "CONSUMER_DECLARATION",
                    "literal must belong to this exact source input",
                )?;
                Json::object(vec![
                    ("value", field(&task.declaration, "actual_value")?.clone()),
                    (
                        "source_identity",
                        field(&task.declaration, "source_identity")?.clone(),
                    ),
                ])
            };
            let actual = if task.kind == "input" {
                field(&task.declaration, "actual_value")?.clone()
            } else {
                field(&declaration, "value")?.clone()
            };
            if operation == "design_literal" {
                require(
                    &actual == field(&declaration, "value")?,
                    "CONSUMER_DECLARATION",
                    "bound public value differs from its source factor",
                )?;
            }
            (
                "verified_source_declaration",
                declaration,
                Some(exact_value(&actual)?),
            )
        } else if operation == "target_definition" {
            require(
                text(edge, "required_grant")? == "reference"
                    && text(edge, "name")? == "@target_identity"
                    && task.kind == "output",
                "CONSUMER_TARGET_PURPOSE",
                "target reference is descriptive and cannot supply numerical method input",
            )?;
            let target = list(s, "targets")?
                .iter()
                .find(|t| {
                    t.get("name")
                        .and_then(Json::as_str)
                        .is_some_and(|n| key("target", &[sid, n]) == producer)
                })
                .ok_or_else(|| {
                    ConsumerError::new("CONSUMER_TARGET", "exact target declaration absent")
                })?;
            require(
                field(target, "identity")? == field(&task.declaration, "target")?,
                "CONSUMER_TARGET",
                "output target binding differs",
            )?;
            (
                "descriptive_target_identity",
                Json::object(vec![
                    ("identity", field(target, "identity")?.clone()),
                    ("name", field(target, "name")?.clone()),
                    ("producer_node", Json::string(producer)),
                    (
                        "source_binding",
                        Json::string(store.consumer_document().binding_identity()),
                    ),
                    ("purpose", Json::string("descriptive_target_identity")),
                    ("numerical_truth_access", Json::Bool(false)),
                ]),
                None,
            )
        } else {
            let accepted = store.consumers.accepted.get(producer).ok_or_else(|| {
                ConsumerError::new(
                    "CONSUMER_DEPENDENCY",
                    "exact producer task has no current committed result",
                )
            })?;
            require(
                accepted.context.task.logical() == producer
                    && field(accepted.context.task.descriptor(), "scenario")?
                        == field(task.descriptor(), "scenario")?
                    && field(accepted.context.task.descriptor(), "replicate")?
                        == field(task.descriptor(), "replicate")?
                    && field(accepted.context.task.descriptor(), "revision")?
                        == field(node, "revision")?,
                "CONSUMER_PRODUCER_VERSION",
                "accepted producer version or selected unit differs",
            )?;
            (
                "accepted_consumer",
                accepted.plan.cut.clone(),
                Some(accepted.value.clone()),
            )
        };
        let witness = envelope(
            "simlang/consumer/input/v1",
            Json::object(vec![
                ("consumer_task", Json::string(task.id())),
                ("edge", edge.clone()),
                ("grant", (*grant).clone()),
                ("producer_node", (*node).clone()),
                ("origin", Json::string(origin)),
                ("provenance", provenance),
                ("value", value.as_ref().map_or(Json::Null, numeric_json)),
                ("current_applicability", Json::Bool(true)),
            ]),
        )?;
        require(
            values
                .insert(text(edge, "name")?.to_owned(), Input { witness, value })
                .is_none(),
            "CONSUMER_INPUT",
            "duplicate input name",
        )?;
    }
    Ok(values)
}

#[derive(Debug, Clone)]
struct Context {
    parent: ConsumerParent,
    task: Task,
    inputs: BTreeMap<String, Input>,
    begin: Json,
    index: usize,
}
impl Context {
    fn filename(&self, suffix: &str) -> String {
        format!(
            "{}{}",
            self.parent.witness.source().record_prefix,
            filename(self.index, suffix)
        )
    }
    fn validate(&self, store: &OccurrenceStore) -> Result<()> {
        commitment::recheck_consumer_parent(store, &self.parent)?;
        let actual = derive_tasks(store, &self.parent)?
            .into_iter()
            .find(|t| t.id() == self.task.id())
            .ok_or_else(|| {
                ConsumerError::new("CONSUMER_TASK_BINDING", "task no longer source-bound")
            })?;
        require(
            actual.json() == self.task.json(),
            "CONSUMER_TASK_BINDING",
            "private task snapshot differs from checked source",
        )?;
        let current = inputs(store, &self.parent, &self.task)?;
        require(
            current.len() == self.inputs.len()
                && current.iter().all(|(k, v)| {
                    self.inputs
                        .get(k)
                        .is_some_and(|old| old.witness == v.witness)
                }),
            "CONSUMER_INPUT_BINDING",
            "exact parent, grants, type or current applicability changed",
        )?;
        Ok(())
    }
    fn invocation_json(&self) -> String {
        Json::object(vec![
            (
                "schema",
                Json::string("SimLang-ScopedConsumerInvocation-v1"),
            ),
            ("begin", self.begin.clone()),
            ("task", self.task.json()),
            (
                "inputs",
                Json::Array(self.inputs.values().map(|i| i.witness.clone()).collect()),
            ),
            ("dispatch_authorized", Json::Bool(true)),
            ("primitive_words_authorized", Json::number(0)),
        ])
        .render()
    }

    fn evaluate(&self) -> Numeric {
        let mut env = BTreeMap::new();
        for (name, input) in &self.inputs {
            if let Some(value) = &input.value {
                env.insert(name.clone(), value.clone());
            }
        }
        let mut result = if self.task.kind == "observation" || self.task.kind == "input" {
            env.values().next().cloned().unwrap_or_else(|| {
                Err(RealizationError {
                    code: "CONSUMER_INPUT",
                    message: "required scalar/vector input missing".to_owned(),
                })
            })
        } else {
            realization::eval(
                self.task.expression.as_ref().expect("expression task"),
                &env,
            )
        };
        if self
            .task
            .descriptor()
            .get("operation")
            .and_then(Json::as_str)
            == Some("observe_fixed_rows")
        {
            result = result.and_then(|value| {
                let n = if let Value::Exact(size) = value {
                    size.to_u64()
                } else {
                    None
                };
                match n {
                    Some(size @ (20 | 40)) => {
                        Ok(Value::Vector(crate::ordered_rows::predictor(size as usize)))
                    }
                    _ => Err(RealizationError {
                        code: "ROW_DESIGN_EXTENT",
                        message: "verified predictor requires a registered exact row size"
                            .to_owned(),
                    }),
                }
            });
        }
        if let Some(Err(error)) = env.get("@estimated_output")
            && result.is_ok()
        {
            result = Err(error.clone());
        }
        result.and_then(|value| realization::validate_value(value, &self.task.ty))
    }
}
fn eligibility_evidence(context: &Context, candidate: &Json) -> Result<Json> {
    envelope(
        "simlang/consumer/eligibility/v1",
        Json::object(vec![
            ("schema", Json::string("SimLang-ConsumerEligibility-v1")),
            ("candidate_identity", field(candidate, "identity")?.clone()),
            ("begin_identity", field(&context.begin, "identity")?.clone()),
            ("task_identity", Json::string(context.task.id())),
            ("eligible_at_this_cut", Json::Bool(true)),
            ("scientific_admission", Json::Bool(false)),
        ]),
    )
}

fn decode_retained_result(result: &Json, output_type: &Json) -> Result<Numeric> {
    let value = field(result, "value")?;
    let invalid = || {
        ConsumerError::new(
            "RECOVERY_CONSUMER_CARRIER",
            "retained consumer value is outside the recovered carrier profile",
        )
    };
    let bits = |key| crate::recovery::decode_binary64(field(value, key)?).ok_or_else(invalid);
    require(
        text(result, "status")? == "Available",
        "RECOVERY_CONSUMER_OUTCOME",
        "unavailable consumer value is outside the recovered producer profile",
    )?;
    let typed = match text(value, "kind")? {
        "scalar" => match field(value, "exact")? {
            Json::Null => Value::Rounded(bits("bits")?),
            Json::String(exact) => Value::Exact(Exact::parse(exact).map_err(|_| invalid())?),
            _ => return Err(invalid()),
        },
        "boolean" => match field(value, "value")? {
            Json::Bool(value) => Value::Boolean(*value),
            _ => return Err(invalid()),
        },
        "vector" => Value::Vector(
            list(value, "value_bits")?
                .iter()
                .map(|n| crate::recovery::decode_binary64(n).ok_or_else(invalid))
                .collect::<Result<_>>()?,
        ),
        "registered_coefficient_standard_errors" => Value::RegressionStandardErrors(
            crate::registered_fit::CoefficientStandardErrors::decode(value).ok_or_else(invalid)?,
        ),
        "registered_regression_fit" => Value::RegressionFit(
            crate::registered_fit::FitValue::decode(value).ok_or_else(invalid)?,
        ),
        "law" if text(value, "name")? == "StudentT" => Value::StudentT(bits("df_bits")?),
        "law" => Value::ScalarLaw(
            crate::probability::ScalarLaw::decode_value(value).ok_or_else(invalid)?,
        ),
        "interval" => Value::Interval(bits("lower_bits")?, bits("upper_bits")?),
        _ => return Err(invalid()),
    };
    let typed = realization::validate_value(typed, output_type)
        .map_err(|e| ConsumerError::new(e.code, e.message))?;
    Ok(Ok(typed))
}

fn candidate(context: &Context, value: &Numeric) -> Result<Json> {
    envelope(
        "simlang/consumer/candidate/v1",
        Json::object(vec![
            (
                "schema",
                Json::string("SimLang-GovernedConsumerCandidate-v1"),
            ),
            ("profile", Json::string(PROFILE_ID)),
            ("begin_identity", field(&context.begin, "identity")?.clone()),
            ("task_identity", Json::string(context.task.id())),
            ("task", context.task.json()),
            (
                "parent_generator_commit",
                field(&context.parent.cut, "identity")?.clone(),
            ),
            (
                "inputs",
                Json::Array(context.inputs.values().map(|v| v.witness.clone()).collect()),
            ),
            ("result", numeric_json(value)),
            ("primitive_words_consumed", Json::number(0)),
            ("normal_transformations", Json::number(0)),
            ("scientific_admission", Json::Bool(false)),
            ("attempt_unresolved", Json::Bool(true)),
            ("public_release_authorized", Json::Bool(false)),
            (
                "numerical_profile",
                Json::string(realization::ARITHMETIC_PROFILE),
            ),
            ("engine_version", Json::string(crate::VERSION)),
            ("engine_build", Json::string(crate::BUILD_COMMIT)),
        ]),
    )
}
#[derive(Debug, Clone)]
struct Plan {
    request: Json,
    candidate: Json,
    cut: Json,
}
fn plan(context: &Context, value: &Numeric) -> Result<Plan> {
    let c = candidate(context, value)?;
    let request = envelope(
        "simlang/consumer/request/v1",
        Json::object(vec![
            ("schema", Json::string("SimLang-ConsumerCommitRequest-v1")),
            ("profile", Json::string(PROFILE_ID)),
            ("begin_identity", field(&context.begin, "identity")?.clone()),
            ("task_identity", Json::string(context.task.id())),
            ("candidate_identity", field(&c, "identity")?.clone()),
            (
                "parent_generator_commit",
                field(&context.parent.cut, "identity")?.clone(),
            ),
            ("attempt", Json::number(1)),
        ]),
    )?;
    let cut = envelope(
        "simlang/consumer/commit/v1",
        Json::object(vec![
            ("schema", Json::string("SimLang-ConsumerCommitCut-v1")),
            ("profile", Json::string(PROFILE_ID)),
            ("event", Json::string("COMMIT")),
            (
                "event_ordinal",
                Json::number(context.parent.witness.source().begin_ordinal + 1 + 2 * context.index),
            ),
            ("predecessor", field(&context.begin, "identity")?.clone()),
            ("request", request.clone()),
            ("task_identity", Json::string(context.task.id())),
            (
                "task_version",
                field(context.task.descriptor(), "revision")?.clone(),
            ),
            (
                "payload",
                Json::object(vec![
                    ("file", Json::string(context.filename("CANDIDATE"))),
                    (
                        "sha256",
                        Json::string(identity::sha256_hex(c.render().as_bytes())),
                    ),
                    ("bytes", Json::number(c.render().len())),
                    ("identity", field(&c, "identity")?.clone()),
                ]),
            ),
            (
                "accepted_result",
                Json::object(vec![
                    ("task_identity", Json::string(context.task.id())),
                    ("logical_node", Json::string(context.task.logical())),
                    (
                        "version",
                        field(context.task.descriptor(), "revision")?.clone(),
                    ),
                    ("candidate_identity", field(&c, "identity")?.clone()),
                    ("type", context.task.ty.clone()),
                    ("result", numeric_json(value)),
                ]),
            ),
            (
                "request_index_delta",
                Json::Array(vec![Json::object(vec![
                    ("request_identity", field(&request, "identity")?.clone()),
                    ("candidate_identity", field(&c, "identity")?.clone()),
                    ("disposition", Json::string("Accepted")),
                ])]),
            ),
            (
                "accepted_index_delta",
                Json::Array(vec![Json::object(vec![
                    ("task_identity", Json::string(context.task.id())),
                    (
                        "task_version",
                        field(context.task.descriptor(), "revision")?.clone(),
                    ),
                    ("candidate_identity", field(&c, "identity")?.clone()),
                ])]),
            ),
            (
                "applicability_index_delta",
                Json::Array(vec![Json::object(vec![
                    ("task_identity", Json::string(context.task.id())),
                    (
                        "task_version",
                        field(context.task.descriptor(), "revision")?.clone(),
                    ),
                    ("status", Json::string("AdmittedAtCommittedCut")),
                    (
                        "port_status",
                        field(&numeric_json(value), "status")?.clone(),
                    ),
                    ("consumer_use_requires_live_grant_check", Json::Bool(true)),
                ])]),
            ),
            (
                "index_semantics",
                Json::string("append_only_deltas_over_exact_predecessor_chain"),
            ),
            (
                "event_identity_semantics",
                Json::string("consumer_cut_is_the_committed_event"),
            ),
            ("request_disposition", Json::string("Accepted")),
            ("attempt_disposition", Json::string("Completed")),
            ("attempt", Json::number(1)),
            ("attempt_unresolved", Json::Bool(false)),
            ("current_applicability", Json::Bool(true)),
            ("historical_disposition_only", Json::Bool(true)),
            ("current_applicability_authority", Json::Bool(false)),
            ("accepted_parent_authority", Json::Bool(false)),
            (
                "current_applicability_meaning",
                Json::string("admitted_at_this_committed_cut"),
            ),
            ("accepted_task_versions_delta", Json::number(1)),
            ("scientific_admissions_delta", Json::number(1)),
            ("scientific_units_completed", Json::number(0)),
            ("public_release_authorized", Json::Bool(false)),
            ("resume_authorized", Json::Bool(false)),
        ]),
    )?;
    Ok(Plan {
        request,
        candidate: c,
        cut,
    })
}
fn filename(index: usize, suffix: &str) -> String {
    format!("CONSUMER-{index:06}-{suffix}.json")
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Stamp {
    device: u64,
    inode: u64,
    bytes: u64,
}
impl Stamp {
    fn from(meta: &Metadata) -> Self {
        Self {
            device: meta.dev(),
            inode: meta.ino(),
            bytes: meta.len(),
        }
    }
}
fn regular(meta: &Metadata) -> Result<()> {
    require(
        meta.is_file()
            && !meta.file_type().is_symlink()
            && meta.nlink() == 1
            && meta.mode() & 0o777 == 0o600,
        "CONSUMER_RECORD_INTEGRITY",
        "single-link regular mode-0600 record required",
    )
}
#[derive(Debug)]
struct Record {
    name: String,
    bytes: String,
    stamp: Stamp,
    // One original handle per immutable record, including a renamed pending cut.
    file: File,
}
impl Record {
    fn verify_held(&self) -> Result<()> {
        let held = self.file.metadata().map_err(io)?;
        regular(&held)?;
        require(
            Stamp::from(&held) == self.stamp,
            "CONSUMER_RECORD_INTEGRITY",
            "held record identity, length, links or permissions changed",
        )
    }
    fn verify(&self, path: &Path) -> Result<()> {
        self.verify_held()?;
        let p = path.join(&self.name);
        let meta = fs::symlink_metadata(&p).map_err(io)?;
        regular(&meta)?;
        require(
            Stamp::from(&meta) == self.stamp && meta.len() <= MAX_RECORD_BYTES as u64,
            "CONSUMER_RECORD_INTEGRITY",
            "record identity or length changed",
        )?;
        let mut file = File::open(&p).map_err(io)?;
        let opened = file.metadata().map_err(io)?;
        regular(&opened)?;
        require(
            Stamp::from(&opened) == self.stamp,
            "CONSUMER_RECORD_INTEGRITY",
            "record changed while opening",
        )?;
        let mut bytes = Vec::new();
        Read::by_ref(&mut file)
            .take(self.stamp.bytes + 1)
            .read_to_end(&mut bytes)
            .map_err(io)?;
        require(
            bytes == self.bytes.as_bytes(),
            "CONSUMER_RECORD_INTEGRITY",
            "record differs from exact live intent",
        )?;
        let after = fs::symlink_metadata(p).map_err(io)?;
        let opened_after = file.metadata().map_err(io)?;
        regular(&after)?;
        regular(&opened_after)?;
        self.verify_held()?;
        require(
            Stamp::from(&after) == self.stamp && Stamp::from(&opened_after) == self.stamp,
            "CONSUMER_RECORD_INTEGRITY",
            "record changed during verification",
        )
    }
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Phase {
    Begin,
    Issued,
    Running,
    Candidate,
    Eligible,
    Prepared,
    Staging,
    PublishedUnconfirmed,
    Committed,
}
impl Phase {
    fn name(self) -> &'static str {
        match self {
            Self::Begin => "BeginAcknowledged",
            Self::Issued => "InvocationIssued",
            Self::Running => "Running",
            Self::Candidate => "CandidateProduced",
            Self::Eligible => "Eligible",
            Self::Prepared => "RequestPrepared",
            Self::Staging => "Staging",
            Self::PublishedUnconfirmed => "PublishedUnconfirmed",
            Self::Committed => "Committed",
        }
    }
}
#[derive(Debug)]
struct Active {
    context: Context,
    phase: Cell<Phase>,
    intent: Option<Plan>,
    value: Option<Numeric>,
    rename_attempted: bool,
    rename_completed: bool,
}
#[derive(Debug, Clone)]
struct Accepted {
    context: Context,
    value: Numeric,
    plan: Plan,
}

/// Original typed result and provenance for a distinct, source-granted evaluator.
/// This crate-private carrier is never constructed from exported evidence.
#[derive(Debug, Clone)]
pub(crate) struct EvaluationOperand {
    pub(crate) value: std::result::Result<Value, RealizationError>,
    pub(crate) task: Json,
    pub(crate) candidate: Json,
    pub(crate) cut: Json,
}
#[derive(Debug, Default)]
pub(crate) struct State {
    records: BTreeMap<String, Record>,
    attempted: BTreeSet<String>,
    active: Option<Active>,
    accepted: BTreeMap<String, Accepted>,
    held: Cell<bool>,
    reason: RefCell<Option<String>>,
    invocations: usize,
    candidates: usize,
    begin_count: usize,
    methods: BTreeSet<String>,
    observations: usize,
    exact_replays: usize,
    resolutions: usize,
}
impl State {
    pub(crate) fn evaluation_operand(&self, task: &str) -> Option<EvaluationOperand> {
        self.accepted
            .values()
            .find(|a| a.context.task.id() == task)
            .map(|a| EvaluationOperand {
                value: a.value.clone(),
                task: a.context.task.json(),
                candidate: a.plan.candidate.clone(),
                cut: a.plan.cut.clone(),
            })
    }

    pub(crate) fn retained_bytes(&self) -> usize {
        self.records.values().map(|r| r.bytes.len()).sum()
    }
    pub(crate) fn is_idle(&self) -> bool {
        self.active.is_none() && !self.held.get()
    }
    pub(crate) fn accepted_count(&self) -> usize {
        self.accepted.len()
    }
    pub(crate) fn recorded_cut(&self, task: &str) -> Option<&Json> {
        self.accepted
            .values()
            .find(|a| a.context.task.id() == task)
            .map(|a| &a.plan.cut)
    }
    pub(crate) fn started(&self) -> bool {
        self.begin_count > 0 || !self.attempted.is_empty()
    }
    pub(crate) fn hold(&self, reason: &str) {
        self.held.set(true);
        if self.reason.borrow().is_none() {
            *self.reason.borrow_mut() = Some(reason.to_owned());
        }
    }
    pub(crate) fn expected_names(&self) -> BTreeSet<String> {
        self.attempted.clone()
    }
    pub(crate) fn verify_records(&self, path: &Path) -> Result<()> {
        require(
            !self.held.get(),
            "CONSUMER_STORE_HELD",
            "consumer store has unresolved custody or publication effects",
        )?;
        for record in self.records.values() {
            record.verify(path)?;
        }
        require(
            self.records.len() == self.attempted.len(),
            "CONSUMER_STORE_HELD",
            "incomplete record creation remains held",
        )?;
        Ok(())
    }
    pub(crate) fn json(&self) -> Json {
        let pending = self.active.as_ref().is_some_and(|a| a.rename_attempted);
        Json::object(vec![
            ("schema", Json::string("SimLang-ConsumerProgress-v1")),
            ("profile", Json::string(PROFILE_ID)),
            (
                "state",
                Json::string(if self.held.get() {
                    "Held"
                } else {
                    self.active
                        .as_ref()
                        .map_or("Idle", |a| a.phase.get().name())
                }),
            ),
            ("begin_records", Json::number(self.begin_count)),
            (
                "begin_records_meaning",
                Json::string("acknowledged_durable_begins"),
            ),
            (
                "acknowledged_committed_task_versions",
                Json::number(self.accepted.len()),
            ),
            (
                "unconfirmed_additional_transition",
                if pending { Json::Null } else { Json::number(0) },
            ),
            ("consumer_invocations", Json::number(self.invocations)),
            ("method_invocations", Json::number(self.methods.len())),
            ("observation_invocations", Json::number(self.observations)),
            ("candidates_produced", Json::number(self.candidates)),
            ("committed_task_versions", Json::number(self.accepted.len())),
            ("scientific_admissions", Json::number(self.accepted.len())),
            ("scientific_commits", Json::number(self.accepted.len())),
            ("publication_unconfirmed", Json::Bool(pending)),
            ("attempt_unresolved", Json::Bool(self.active.is_some())),
            ("exact_replays", Json::number(self.exact_replays)),
            ("resolution_calls", Json::number(self.resolutions)),
            ("primitive_words_consumed", Json::number(0)),
            ("normal_transformations", Json::number(0)),
            ("scientific_units_completed", Json::number(0)),
            ("reports", Json::number(0)),
            ("recovered_executions", Json::number(0)),
            (
                "reason",
                self.reason
                    .borrow()
                    .as_ref()
                    .map_or(Json::Null, Json::string),
            ),
            (
                "active_begin",
                self.active
                    .as_ref()
                    .map_or(Json::Null, |a| a.context.begin.clone()),
            ),
            (
                "accepted_tasks",
                Json::Array(
                    self.accepted
                        .values()
                        .map(|a| {
                            Json::object(vec![
                                ("task_identity", Json::string(a.context.task.id())),
                                ("logical_node", Json::string(a.context.task.logical())),
                                (
                                    "commit_identity",
                                    a.plan.cut.get("identity").cloned().unwrap_or(Json::Null),
                                ),
                                ("result", numeric_json(&a.value)),
                            ])
                        })
                        .collect(),
                ),
            ),
        ])
    }
}

#[derive(Debug)]
pub struct ConsumerBegin {
    context: Context,
}
impl ConsumerBegin {
    pub fn identity(&self) -> &str {
        self.context
            .begin
            .get("identity")
            .and_then(Json::as_str)
            .expect("BEGIN identity")
    }
    pub fn to_json(&self) -> String {
        self.context.begin.render()
    }
}
#[derive(Debug)]
pub struct ScopedConsumerInvocation<'a> {
    store: Option<&'a mut OccurrenceStore>,
    context: Context,
}
impl ScopedConsumerInvocation<'_> {
    pub fn identity(&self) -> &str {
        self.context
            .begin
            .get("identity")
            .and_then(Json::as_str)
            .expect("BEGIN identity")
    }
    pub fn to_json(&self) -> String {
        self.context.invocation_json()
    }
}
impl Drop for ScopedConsumerInvocation<'_> {
    fn drop(&mut self) {
        if let Some(store) = &self.store {
            store.consumers.hold("CONSUMER_INVOCATION_DROPPED");
        }
    }
}
#[derive(Debug)]
pub struct ConsumerCandidate<'a> {
    store: Option<&'a mut OccurrenceStore>,
    context: Context,
    value: Numeric,
    evidence: Json,
}
impl ConsumerCandidate<'_> {
    pub fn identity(&self) -> &str {
        self.evidence
            .get("identity")
            .and_then(Json::as_str)
            .expect("candidate identity")
    }
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
    pub fn check_eligibility(mut self) -> Result<EligibleConsumer> {
        let store = self.store.as_deref_mut().expect("live candidate");
        let result: Result<_> = (|| {
            self.context.validate(store)?;
            active_matches(store, &self.context, Phase::Candidate)?;
            require(
                candidate(&self.context, &self.value)? == self.evidence,
                "CONSUMER_CANDIDATE_SEAL",
                "candidate differs from private typed construction",
            )?;
            let evidence = eligibility_evidence(&self.context, &self.evidence)?;
            store
                .consumers
                .active
                .as_ref()
                .expect("active candidate")
                .phase
                .set(Phase::Eligible);
            Ok(EligibleConsumer {
                context: self.context.clone(),
                value: self.value.clone(),
                candidate: self.evidence.clone(),
                evidence,
            })
        })();
        match result {
            Ok(v) => {
                self.store.take();
                Ok(v)
            }
            Err(e) => Err(e.bind(store)),
        }
    }
}
impl Drop for ConsumerCandidate<'_> {
    fn drop(&mut self) {
        if let Some(store) = &self.store {
            store.consumers.hold("CONSUMER_CANDIDATE_DROPPED");
        }
    }
}
#[derive(Debug)]
pub struct EligibleConsumer {
    context: Context,
    value: Numeric,
    candidate: Json,
    evidence: Json,
}
impl EligibleConsumer {
    pub fn identity(&self) -> &str {
        self.evidence
            .get("identity")
            .and_then(Json::as_str)
            .expect("eligible identity")
    }
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
}
#[derive(Debug)]
pub struct ConsumerCommitRequest {
    context: Context,
    value: Numeric,
    plan: Plan,
}
impl ConsumerCommitRequest {
    pub fn identity(&self) -> &str {
        self.plan
            .request
            .get("identity")
            .and_then(Json::as_str)
            .expect("request identity")
    }
    pub fn to_json(&self) -> String {
        self.plan.request.render()
    }
}
#[derive(Debug)]
pub struct ConsumerDisposition {
    evidence: Json,
}
impl ConsumerDisposition {
    pub(crate) fn evidence(&self) -> &Json {
        &self.evidence
    }
    pub fn identity(&self) -> &str {
        self.evidence
            .get("identity")
            .and_then(Json::as_str)
            .expect("commit identity")
    }
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
}

fn active_matches(store: &OccurrenceStore, context: &Context, phase: Phase) -> Result<()> {
    let active = store
        .consumers
        .active
        .as_ref()
        .ok_or_else(|| ConsumerError::new("CONSUMER_ATTEMPT", "no active consumer attempt"))?;
    require(
        active.phase.get() == phase
            && active.context.begin == context.begin
            && active.context.task.json() == context.task.json(),
        "CONSUMER_ATTEMPT",
        "one exact live task attempt is required",
    )
}
fn write_record(
    store: &mut OccurrenceStore,
    name: String,
    evidence: &Json,
    fault_stage: u8,
    offset: u8,
) -> Result<()> {
    let bytes = bounded(evidence)?;
    let existing = store
        .consumers
        .records
        .values()
        .map(|r| r.bytes.len())
        .sum::<usize>();
    require(
        existing
            .checked_add(bytes.len())
            .is_some_and(|n| n <= MAX_HISTORY_BYTES),
        "CONSUMER_RESOURCE_LIMIT",
        "bounded consumer history is exhausted",
    )?;
    require(
        store.consumers.attempted.insert(name.clone()),
        "CONSUMER_RECORD_EXISTS",
        "immutable record was already attempted",
    )?;
    let mut file = OpenOptions::new()
        .read(true)
        .write(true)
        .create_new(true)
        .mode(0o600)
        .open(store.path().join(&name))
        .map_err(io)?;
    fault(fault_stage, offset)?;
    file.write_all(bytes.as_bytes()).map_err(io)?;
    fault(fault_stage, offset + 1)?;
    file.sync_all().map_err(io)?;
    let meta = file.metadata().map_err(io)?;
    regular(&meta)?;
    let record = Record {
        name: name.clone(),
        bytes,
        stamp: Stamp::from(&meta),
        file,
    };
    record.verify(store.path())?;
    store.consumers.records.insert(name, record);
    fault(fault_stage, offset + 2)?;
    store.sync_commitment_directory()?;
    fault(fault_stage, offset + 3)?;
    Ok(())
}
impl OccurrenceStore {
    pub fn consumer_tasks(&self, parent: &CommitRequest) -> Result<Vec<ConsumerTask>> {
        let result: Result<_> = (|| {
            let parent = commitment::consumer_parent(self, parent)?;
            derive_tasks(self, &parent).map(|tasks| {
                tasks
                    .into_iter()
                    .map(|task| ConsumerTask { task })
                    .collect()
            })
        })();
        result.map_err(|e: ConsumerError| e.bind(self))
    }
    pub fn consumer_audit_json(&self) -> Result<String> {
        self.checked_commitment_live()
            .map_err(ConsumerError::from)
            .map_err(|e| e.bind(self))?;
        Ok(self.consumers.json().render())
    }
    pub fn begin_consumer(
        &mut self,
        parent: &CommitRequest,
        task_identity: &str,
    ) -> Result<ConsumerBegin> {
        self.begin_consumer_inner(parent, task_identity, 0)
            .map_err(|e| e.bind(self))
    }
    fn begin_consumer_inner(
        &mut self,
        parent: &CommitRequest,
        task_identity: &str,
        fault_stage: u8,
    ) -> Result<ConsumerBegin> {
        let context = self.consumer_context(parent, task_identity)?;
        // Worst supported vector value bounds the scalar/law/interval carriers;
        // preflight all complete envelopes before BEGIN and numerical work.
        let template = plan(&context, &Ok(Value::Vector(vec![f64::MAX; 4096])))?;
        let reservation = context.begin.render().len()
            + template.candidate.render().len()
            + template.cut.render().len();
        let history = self
            .consumers
            .records
            .values()
            .map(|r| r.bytes.len())
            .sum::<usize>();
        require(
            history
                .checked_add(reservation)
                .is_some_and(|n| n <= MAX_HISTORY_BYTES),
            "CONSUMER_RESOURCE_LIMIT",
            "complete prospective task records exceed bounded history",
        )?;
        self.consumers.active = Some(Active {
            context: context.clone(),
            phase: Cell::new(Phase::Begin),
            intent: None,
            value: None,
            rename_attempted: false,
            rename_completed: false,
        });
        let result = write_record(
            self,
            context.filename("BEGIN"),
            &context.begin,
            fault_stage,
            1,
        );
        if let Err(e) = result {
            self.consumers.hold(e.code);
            return Err(e);
        }
        self.consumers.begin_count += 1;
        context.validate(self)?;
        Ok(ConsumerBegin { context })
    }
    fn consumer_context(&self, parent: &CommitRequest, task_identity: &str) -> Result<Context> {
        let parent = commitment::consumer_parent(self, parent)?;
        require(
            self.consumers.active.is_none(),
            "CONSUMER_OPEN_ATTEMPT",
            "one active attempt must resolve before another BEGIN",
        )?;
        let task = derive_tasks(self, &parent)?
            .into_iter()
            .find(|t| t.id() == task_identity)
            .ok_or_else(|| {
                ConsumerError::new(
                    "CONSUMER_TASK_SCOPE",
                    "only observation and method nodes of the committed unit are available",
                )
            })?;
        require(
            !self.consumers.accepted.contains_key(task.logical()),
            "CONSUMER_TASK_ALREADY_COMMITTED",
            "same task version cannot begin again",
        )?;
        let values = inputs(self, &parent, &task)?;
        let index = self.consumers.accepted.len() + 1;
        let predecessor = self
            .consumers
            .accepted
            .values()
            .max_by_key(|a| a.context.index)
            .map(|a| field(&a.plan.cut, "identity"))
            .unwrap_or_else(|| field(field(&parent.cut, "descriptor")?, "event_tip"))?;
        let begin = envelope(
            "simlang/consumer/begin/v1",
            Json::object(vec![
                ("schema", Json::string("SimLang-Consumer-BEGIN-v1")),
                ("profile", Json::string(PROFILE_ID)),
                ("event", Json::string("BEGIN")),
                (
                    "event_ordinal",
                    Json::number(parent.witness.source().begin_ordinal + 2 * index),
                ),
                ("predecessor", predecessor.clone()),
                (
                    "registration_identity",
                    Json::string(&parent.witness.source().registration_identity),
                ),
                (
                    "root_identity",
                    Json::string(&parent.witness.source().root_identity),
                ),
                (
                    "parent_generator_commit",
                    field(&parent.cut, "identity")?.clone(),
                ),
                ("task_identity", Json::string(task.id())),
                ("task", task.json()),
                ("attempt", Json::number(1)),
                (
                    "inputs",
                    Json::Array(values.values().map(|v| v.witness.clone()).collect()),
                ),
                ("status", Json::string("Open")),
                ("primitive_words_authorized", Json::number(0)),
                ("scientific_admission", Json::Bool(false)),
                ("attempt_unresolved", Json::Bool(true)),
            ]),
        )?;
        Ok(Context {
            parent,
            task,
            inputs: values,
            begin,
            index,
        })
    }

    pub(crate) fn restore_reconciled_consumer(
        &mut self,
        parent: &CommitRequest,
        task_identity: &str,
    ) -> Result<(ConsumerCommitRequest, Json, String, String)> {
        let context = self.consumer_context(parent, task_identity)?;
        let begin_name = context.filename("BEGIN");
        let candidate_name = context.filename("CANDIDATE");
        let commit_name = context.filename("COMMIT");
        let retained = crate::recovery::decode_record(self.retained_record_bytes(&candidate_name)?)
            .ok_or_else(|| {
                ConsumerError::new(
                    "RECOVERY_CONSUMER_ENCODING",
                    "invalid original consumer candidate",
                )
            })?;
        let result = field(field(&retained, "descriptor")?, "result")?;
        // On the shared profile, restore this registered unavailable numerical
        // result from the original authenticated cut. For dependent consumers,
        // the disposition must be present on an exact committed input edge.
        // Neither path invokes the original shared expression on restoration.
        let shared_zero_divisor = scenario(self, &context.parent)?
            .get("shared_operations")
            .is_some()
            && text(result, "status")? == "NumericalUnavailable"
            && text(result, "code")? == "ZERO_DIVISOR";
        let value = if shared_zero_divisor {
            let unavailable = Err(RealizationError {
                code: "ZERO_DIVISOR",
                message: "represented denominator is zero".to_owned(),
            });
            require(
                numeric_json(&unavailable) == *result
                    && (context.task.kind == "shared_operation"
                        || context.inputs.values().any(|input| {
                            input
                                .value
                                .as_ref()
                                .is_some_and(|value| numeric_json(value) == *result)
                        })),
                "RECOVERY_CONSUMER_OUTCOME",
                "shared unavailable result lacks its exact original numeric disposition or dependency",
            )?;
            unavailable
        } else if text(result, "status")? == "NumericalUnavailable"
            && context.task.expression.as_ref().is_some_and(|expression| {
                let active = expression.get("selected_expression").unwrap_or(expression);
                !crate::registered_fit::is_fit(active)
                    && match result.get("code").and_then(Json::as_str) {
                        Some("FIT_NO_FINITE_POISSON_MLE" | "FIT_STANDARD_ERROR_UNAVAILABLE") => {
                            true
                        }
                        Some(
                            "FIT_LIKELIHOOD_ORDER_UNRESOLVED"
                            | "FIT_LIKELIHOOD_NUMERICS"
                            | "FIT_INTERVAL_UNAVAILABLE",
                        ) => {
                            context.task.declaration.get("inference_contract").is_some()
                                || active.get("tag").and_then(Json::as_str)
                                    == Some("registered_likelihood_ratio")
                        }
                        _ => false,
                    }
            })
        {
            // Reconcile only checked projection and inference failure evidence
            // using the original committed inputs. No fit or new task can run.
            let original = context.evaluate();
            require(
                numeric_json(&original) == *result,
                "RECOVERY_CONSUMER_OUTCOME",
                "retained scientific failure lacks its exact original fitted provenance",
            )?;
            original
        } else {
            decode_retained_result(result, &context.task.ty)?
        };
        let plan = plan(&context, &value)?;
        require(
            self.retained_record_bytes(&begin_name)? == context.begin.render()
                && self.retained_record_bytes(&candidate_name)? == plan.candidate.render()
                && self.retained_record_bytes(&commit_name)? == plan.cut.render(),
            "RECOVERY_CONSUMER_CUT",
            "original consumer records differ from the checked task, exact input grants or committed result",
        )?;
        let invocation = context.invocation_json();
        let eligibility = eligibility_evidence(&context, &plan.candidate)?.render();
        for name in [begin_name, candidate_name, commit_name] {
            let original = self.take_retained_record(&name)?;
            let meta = original.file.metadata().map_err(io)?;
            let record = Record {
                name: original.name,
                bytes: original.bytes,
                stamp: Stamp::from(&meta),
                file: original.file,
            };
            record.verify(self.path())?;
            self.consumers.attempted.insert(name.clone());
            self.consumers.records.insert(name, record);
        }
        require(
            self.consumers.retained_bytes() <= MAX_HISTORY_BYTES,
            "RECOVERY_CONSUMER_LIMIT",
            "original consumer history exceeds the registered unit bound",
        )?;
        self.consumers.begin_count += 1;
        self.consumers.invocations += 1;
        self.consumers.candidates += 1;
        if let Some(owner) = &context.task.method_owner {
            self.consumers.methods.insert(owner.clone());
        }
        if context.task.kind == "observation" {
            self.consumers.observations += 1;
        }
        self.consumers.accepted.insert(
            context.task.logical().to_owned(),
            Accepted {
                context: context.clone(),
                value: value.clone(),
                plan: plan.clone(),
            },
        );
        let cut = plan.cut.clone();
        let request = ConsumerCommitRequest {
            context,
            value,
            plan,
        };
        request.validate(self)?;
        Ok((request, cut, invocation, eligibility))
    }

    pub fn prepare_consumer_invocation(
        &mut self,
        begin: ConsumerBegin,
    ) -> Result<ScopedConsumerInvocation<'_>> {
        let result: Result<_> = (|| {
            begin.context.validate(self)?;
            active_matches(self, &begin.context, Phase::Begin)?;
            self.consumers
                .active
                .as_ref()
                .expect("active BEGIN")
                .phase
                .set(Phase::Issued);
            Ok(())
        })();
        match result {
            Ok(()) => Ok(ScopedConsumerInvocation {
                store: Some(self),
                context: begin.context,
            }),
            Err(e) => Err(e.bind(self)),
        }
    }
    pub fn prepare_consumer_commitment(
        &mut self,
        eligible: EligibleConsumer,
    ) -> Result<ConsumerCommitRequest> {
        let result: Result<_> = (|| {
            eligible.context.validate(self)?;
            active_matches(self, &eligible.context, Phase::Eligible)?;
            require(
                candidate(&eligible.context, &eligible.value)? == eligible.candidate,
                "CONSUMER_CANDIDATE_SEAL",
                "candidate differs from retained typed value",
            )?;
            let p = plan(&eligible.context, &eligible.value)?;
            let active = self.consumers.active.as_mut().expect("eligible attempt");
            active.intent = Some(p.clone());
            active.value = Some(eligible.value.clone());
            active.phase.set(Phase::Prepared);
            Ok(ConsumerCommitRequest {
                context: eligible.context,
                value: eligible.value,
                plan: p,
            })
        })();
        result.map_err(|e: ConsumerError| e.bind(self))
    }
    pub fn commit_consumer(
        &mut self,
        request: &ConsumerCommitRequest,
    ) -> Result<ConsumerDisposition> {
        self.commit_consumer_inner(request, 0)
            .map_err(|e| e.bind(self))
    }
    #[cfg(test)]
    pub(crate) fn stage_consumer_candidate_without_cut(
        &mut self,
        request: &ConsumerCommitRequest,
    ) -> Result<ConsumerDisposition> {
        self.commit_consumer_inner(request, 4)
    }

    pub fn resolve_consumer(
        &mut self,
        request: &ConsumerCommitRequest,
    ) -> Result<ConsumerDisposition> {
        self.consumers.resolutions += 1;
        let result: Result<_> = (|| {
            request.validate(self)?;
            if let Some(accepted) = self.consumers.accepted.get(request.context.task.logical()) {
                return Ok(ConsumerDisposition {
                    evidence: accepted.plan.cut.clone(),
                });
            }
            require(
                self.consumers
                    .active
                    .as_ref()
                    .is_some_and(|a| a.rename_completed),
                "CONSUMER_REQUEST_PENDING",
                "request has not reached a known published cut",
            )?;
            self.sync_commitment_directory()?;
            finish(self, request);
            Ok(ConsumerDisposition {
                evidence: request.plan.cut.clone(),
            })
        })();
        result.map_err(|e: ConsumerError| e.bind(self))
    }
    fn commit_consumer_inner(
        &mut self,
        request: &ConsumerCommitRequest,
        fault_stage: u8,
    ) -> Result<ConsumerDisposition> {
        request.validate(self)?;
        if let Some(accepted) = self.consumers.accepted.get(request.context.task.logical()) {
            self.consumers.exact_replays += 1;
            return Ok(ConsumerDisposition {
                evidence: accepted.plan.cut.clone(),
            });
        }
        if self
            .consumers
            .active
            .as_ref()
            .is_some_and(|a| a.rename_completed)
        {
            return self.resolve_consumer(request);
        }
        active_matches(self, &request.context, Phase::Prepared)?;
        self.consumers
            .active
            .as_ref()
            .expect("prepared attempt")
            .phase
            .set(Phase::Staging);
        let result: Result<_> = (|| {
            write_record(
                self,
                request.context.filename("CANDIDATE"),
                &request.plan.candidate,
                fault_stage,
                1,
            )?;
            write_record(
                self,
                request.context.filename("COMMIT.pending"),
                &request.plan.cut,
                fault_stage,
                5,
            )?;
            request.validate(self)?;
            let pending = request.context.filename("COMMIT.pending");
            let committed = request.context.filename("COMMIT");
            require(
                fs::symlink_metadata(self.path().join(&committed))
                    .is_err_and(|e| e.kind() == std::io::ErrorKind::NotFound),
                "CONSUMER_DESTINATION_EXISTS",
                "committed destination must be absent under sole writer",
            )?;
            self.consumers
                .active
                .as_mut()
                .expect("active attempt")
                .rename_attempted = true;
            fault(fault_stage, 9)?;
            fs::rename(self.path().join(&pending), self.path().join(&committed)).map_err(io)?;
            let mut record = self.consumers.records.remove(&pending).expect("staged cut");
            record.name = committed.clone();
            self.consumers.records.insert(committed.clone(), record);
            self.consumers.attempted.remove(&pending);
            self.consumers.attempted.insert(committed);
            let active = self.consumers.active.as_mut().expect("active attempt");
            active.rename_completed = true;
            active.phase.set(Phase::PublishedUnconfirmed);
            fault(fault_stage, 10)?;
            request.validate(self)?;
            self.sync_commitment_directory()?;
            finish(self, request);
            fault(fault_stage, 11)?;
            self.checked_commitment_live()?;
            Ok(ConsumerDisposition {
                evidence: request.plan.cut.clone(),
            })
        })();
        if let Err(error) = &result
            && self
                .consumers
                .active
                .as_ref()
                .is_some_and(|a| !a.rename_completed)
        {
            self.consumers.hold(error.code);
        }
        result
    }
}
impl<'a> ScopedConsumerInvocation<'a> {
    pub fn realize(mut self) -> Result<ConsumerCandidate<'a>> {
        let store = self.store.as_deref_mut().expect("live invocation");
        let result: Result<_> = (|| {
            self.context.validate(store)?;
            active_matches(store, &self.context, Phase::Issued)?;
            store
                .consumers
                .active
                .as_ref()
                .expect("issued attempt")
                .phase
                .set(Phase::Running);
            store.consumers.invocations += 1;
            if let Some(owner) = &self.context.task.method_owner {
                store.consumers.methods.insert(owner.clone());
            }
            if self.context.task.kind == "observation" {
                store.consumers.observations += 1;
            }
            let value = self.context.evaluate();
            let evidence = candidate(&self.context, &value)?;
            self.context.validate(store)?;
            store.consumers.candidates += 1;
            store
                .consumers
                .active
                .as_ref()
                .expect("running attempt")
                .phase
                .set(Phase::Candidate);
            Ok((value, evidence))
        })();
        match result {
            Ok((value, evidence)) => Ok(ConsumerCandidate {
                store: self.store.take(),
                context: self.context.clone(),
                value,
                evidence,
            }),
            Err(e) => Err(e.bind(store)),
        }
    }
}
impl ConsumerCommitRequest {
    fn validate(&self, store: &OccurrenceStore) -> Result<()> {
        self.context.validate(store)?;
        let rebuilt = plan(&self.context, &self.value)?;
        require(
            rebuilt.request == self.plan.request
                && rebuilt.candidate == self.plan.candidate
                && rebuilt.cut == self.plan.cut,
            "CONSUMER_REQUEST_SEAL",
            "request differs from its private typed construction",
        )?;
        if let Some(accepted) = store.consumers.accepted.get(self.context.task.logical()) {
            require(
                accepted.plan.request == self.plan.request
                    && accepted.plan.cut == self.plan.cut
                    && numeric_json(&accepted.value) == numeric_json(&self.value),
                "CONSUMER_REQUEST_CONFLICT",
                "exact task was accepted under another request",
            )
        } else {
            let active = store.consumers.active.as_ref().ok_or_else(|| {
                ConsumerError::new("CONSUMER_REQUEST_UNKNOWN", "no current live request intent")
            })?;
            let intent = active.intent.as_ref().ok_or_else(|| {
                ConsumerError::new(
                    "CONSUMER_REQUEST_UNKNOWN",
                    "request not prepared by this live owner",
                )
            })?;
            require(
                active.context.begin == self.context.begin
                    && intent.request == self.plan.request
                    && intent.candidate == self.plan.candidate
                    && intent.cut == self.plan.cut
                    && active
                        .value
                        .as_ref()
                        .is_some_and(|v| numeric_json(v) == numeric_json(&self.value)),
                "CONSUMER_REQUEST_BINDING",
                "request does not match this live writer's exact current intent",
            )
        }
    }
}
fn finish(store: &mut OccurrenceStore, request: &ConsumerCommitRequest) {
    let active = store
        .consumers
        .active
        .take()
        .expect("published active task");
    active.phase.set(Phase::Committed);
    store.consumers.accepted.insert(
        request.context.task.logical().to_owned(),
        Accepted {
            context: request.context.clone(),
            value: request.value.clone(),
            plan: request.plan.clone(),
        },
    );
}
fn fault(selected: u8, point: u8) -> Result<()> {
    if selected == point + 100 {
        panic!("consumer injected unwind {point}");
    }
    if selected == point {
        Err(ConsumerError::new(
            "CONSUMER_INJECTED_FAULT",
            format!("fault point {point}"),
        ))
    } else {
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checked::check_and_plan;
    use crate::occurrence::{self, OccurrenceOptions};
    use std::fs::{DirBuilder, Permissions};
    use std::os::fd::AsRawFd;
    use std::os::unix::fs::{DirBuilderExt, PermissionsExt, symlink};
    use std::path::PathBuf;
    use std::sync::atomic::{AtomicU64, Ordering};
    const MEAN: &str = include_str!("../../../examples/SampleMeanDemo.sl");
    const BOTH: &str = include_str!("../../../examples/NormalLocationAndVariance.sl");
    static NEXT: AtomicU64 = AtomicU64::new(0);
    struct Root(PathBuf);
    impl Root {
        fn new() -> Self {
            let p = fs::canonicalize(std::env::temp_dir())
                .unwrap()
                .join(format!(
                    "simlang-consumer-{}-{}",
                    std::process::id(),
                    NEXT.fetch_add(1, Ordering::Relaxed)
                ));
            DirBuilder::new().mode(0o700).create(&p).unwrap();
            Self(p)
        }
    }
    impl Drop for Root {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    fn fresh(source: &str, last: bool, commit: bool) -> (Root, OccurrenceStore, CommitRequest) {
        let doc = check_and_plan(source.as_bytes(), "consumers.sl", None).unwrap();
        let prepared =
            occurrence::prepare_occurrence(&doc, OccurrenceOptions::new("consumer-control"))
                .unwrap();
        let tasks = prepared
            .tasks()
            .iter()
            .filter(|t| t.begin_eligible())
            .collect::<Vec<_>>();
        let id = if last {
            tasks.last().unwrap().identity()
        } else {
            tasks[0].identity()
        }
        .to_owned();
        let root = Root::new();
        let mut store = prepared.create_under_root(&root.0).unwrap();
        let begin = store.begin(&id).unwrap();
        let eligible = store
            .prepare_invocation(begin)
            .unwrap()
            .realize()
            .unwrap()
            .check_eligibility()
            .unwrap();
        let request = store.prepare_commitment(eligible).unwrap();
        if commit {
            store.commit(&request).unwrap();
        }
        (root, store, request)
    }
    fn request(
        store: &mut OccurrenceStore,
        parent: &CommitRequest,
        id: &str,
    ) -> ConsumerCommitRequest {
        let begin = store.begin_consumer(parent, id).unwrap();
        let eligible = store
            .prepare_consumer_invocation(begin)
            .unwrap()
            .realize()
            .unwrap()
            .check_eligibility()
            .unwrap();
        store.prepare_consumer_commitment(eligible).unwrap()
    }
    fn execute(store: &mut OccurrenceStore, parent: &CommitRequest) -> Vec<ConsumerCommitRequest> {
        let tasks = store.consumer_tasks(parent).unwrap();
        let mut requests = Vec::new();
        for task in tasks {
            let r = request(store, parent, task.identity());
            store.commit_consumer(&r).unwrap();
            requests.push(r);
        }
        requests
    }
    fn inventory(path: &Path) -> BTreeMap<String, Vec<u8>> {
        fs::read_dir(path)
            .unwrap()
            .map(|e| {
                let e = e.unwrap();
                (
                    e.file_name().to_string_lossy().to_string(),
                    fs::read(e.path()).unwrap(),
                )
            })
            .collect()
    }
    fn mutate(j: &mut Json, name: &str, value: Json) {
        match j {
            Json::Object(fields) | Json::Node { fields, .. } => {
                *fields.iter_mut().find(|(k, _)| k == name).unwrap() = (name.to_owned(), value)
            }
            _ => panic!("object"),
        }
    }
    #[test]
    fn original_event_tip_precedes_first_consumer_begin_and_each_task_has_its_own_attempt() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        let original = store.commit(&parent).unwrap().to_json();
        let p = commitment::consumer_parent(&store, &parent).unwrap();
        let tip = field(field(&p.cut, "descriptor").unwrap(), "event_tip")
            .unwrap()
            .clone();
        let tasks = store.consumer_tasks(&parent).unwrap();
        let first = store.begin_consumer(&parent, tasks[0].identity()).unwrap();
        assert_eq!(
            field(
                field(&first.context.begin, "descriptor").unwrap(),
                "predecessor"
            )
            .unwrap(),
            &tip
        );
        assert_ne!(&tip, field(&p.cut, "identity").unwrap());
        let eligible = store
            .prepare_consumer_invocation(first)
            .unwrap()
            .realize()
            .unwrap()
            .check_eligibility()
            .unwrap();
        let req = store.prepare_consumer_commitment(eligible).unwrap();
        let d = store.commit_consumer(&req).unwrap();
        let second = store.begin_consumer(&parent, tasks[1].identity()).unwrap();
        assert_eq!(
            text(
                field(&second.context.begin, "descriptor").unwrap(),
                "predecessor"
            )
            .unwrap(),
            d.identity()
        );
        assert_eq!(
            field(
                field(&second.context.begin, "descriptor").unwrap(),
                "event_ordinal"
            )
            .unwrap(),
            &Json::number(5)
        );
        assert_eq!(store.commit(&parent).unwrap().to_json(), original);
    }
    #[test]
    fn complete_mean_uses_committed_sample_without_new_randomness_or_old_history_changes() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        let before = inventory(store.path());
        let invocation = store.invocation_progress.json();
        let requests = execute(&mut store, &parent);
        assert_eq!(requests.len(), 5);
        assert_eq!(store.consumers.accepted.len(), 5);
        assert_eq!(store.consumers.methods.len(), 1);
        assert_eq!(store.consumers.observations, 1);
        assert_eq!(store.invocation_progress.json(), invocation);
        for (name, bytes) in before {
            assert_eq!(fs::read(store.path().join(name)).unwrap(), bytes);
        }
        let sample = commitment::consumer_parent(&store, &parent)
            .unwrap()
            .witness
            .sample()
            .unwrap();
        let output = store
            .consumers
            .accepted
            .values()
            .find(|a| a.context.task.kind == "output")
            .unwrap();
        let expected = sample.iter().sum::<f64>() / sample.len() as f64;
        assert_eq!(
            numeric_json(&output.value)
                .get("value")
                .unwrap()
                .get("bits")
                .unwrap(),
            &Json::string(format!("{:016x}", expected.to_bits()))
        );
        assert!(
            store
                .audit_json()
                .unwrap()
                .contains("\"committed_task_versions\":6")
        );
        assert!(
            store
                .consumer_audit_json()
                .unwrap()
                .contains("\"primitive_words_consumed\":0")
        );
    }
    #[test]
    fn all_declared_methods_and_later_unit_reuse_one_exact_selected_sample() {
        let (_root, mut store, parent) = fresh(BOTH, true, true);
        let generator = commitment::consumer_parent(&store, &parent).unwrap();
        let sid = field(
            field(&generator.witness.source().task, "descriptor").unwrap(),
            "scenario",
        )
        .unwrap()
        .clone();
        let requests = execute(&mut store, &parent);
        assert_eq!(requests.len(), 19);
        assert_eq!(store.consumers.methods.len(), 2);
        assert_eq!(
            store
                .consumers
                .accepted
                .values()
                .filter(|a| a.context.task.kind == "output")
                .count(),
            5
        );
        for a in store.consumers.accepted.values() {
            assert_eq!(
                field(a.context.task.descriptor(), "scenario").unwrap(),
                &sid
            );
            assert!(a.value.is_ok());
        }
    }
    #[test]
    fn literal_actual_and_renamed_method_use_generic_declared_expressions() {
        let source = MEAN
            .replace("SampleMean", "MyEstimator")
            .replace("n = context.n", "n = 4")
            .replace("m = mean(X)", "m = mean(X) + 1");
        let (_root, mut store, parent) = fresh(&source, false, true);
        execute(&mut store, &parent);
        let output = store
            .consumers
            .accepted
            .values()
            .find(|a| a.context.task.kind == "output")
            .unwrap();
        assert!(output.value.is_ok());
        assert!(
            store
                .consumers
                .accepted
                .values()
                .find(|a| a.context.task.kind == "input" && a.context.task.name == "n")
                .unwrap()
                .context
                .inputs
                .values()
                .any(|i| i.witness.render().contains("exact_literal"))
        );
    }
    #[test]
    fn completed_numerical_unavailability_does_not_erase_available_sibling() {
        let source = MEAN.replace("m = mean(X)","m = mean(X)\n    d = m - m\n    se = sqrt(1 / (d^2))").replace("output estimate : Estimate(T) = m","output estimate : Estimate(T) = m\n    output standard_error : StandardError(T) = se");
        let (_root, mut store, parent) = fresh(&source, false, true);
        execute(&mut store, &parent);
        let output: Vec<_> = store
            .consumers
            .accepted
            .values()
            .filter(|a| a.context.task.kind == "output")
            .collect();
        assert_eq!(output.len(), 2);
        assert_eq!(output.iter().filter(|a| a.value.is_ok()).count(), 1);
        assert_eq!(output.iter().filter(|a| a.value.is_err()).count(), 1);
        assert!(
            output
                .iter()
                .any(|a| a.context.task.name == "estimate" && a.value.is_ok())
        );
        assert!(
            store
                .consumer_audit_json()
                .unwrap()
                .contains("NumericalUnavailable")
        );
    }
    #[test]
    fn target_reference_exposes_identity_without_truth_value_or_evaluation() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        execute(&mut store, &parent);
        let output = store
            .consumers
            .accepted
            .values()
            .find(|a| a.context.task.kind == "output")
            .unwrap();
        let target = &output.context.inputs["@target_identity"];
        assert!(target.value.is_none());
        let witness = target.witness.render();
        assert!(!witness.contains("definition_value"));
        assert!(!witness.contains("\"context\""));
        assert!(witness.contains("descriptive_target_identity"));
    }
    #[test]
    fn uncommitted_or_foreign_generator_cannot_authorize_consumer_work() {
        let (_r, mut store, parent) = fresh(MEAN, false, false);
        assert_eq!(
            store.consumer_tasks(&parent).unwrap_err().code,
            "CONSUMER_PARENT_UNCOMMITTED"
        );
        store.commit(&parent).unwrap();
        let (_r2, mut other, _p2) = fresh(MEAN, false, true);
        let id = store.consumer_tasks(&parent).unwrap()[0]
            .identity()
            .to_owned();
        let before = inventory(other.path());
        assert!(other.begin_consumer(&parent, &id).is_err());
        assert_eq!(inventory(other.path()), before);
    }
    #[test]
    fn method_observed_input_requires_committed_observation_and_scope_is_one_unit() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        let tasks = store.consumer_tasks(&parent).unwrap();
        let observed = tasks
            .iter()
            .find(|t| t.task.kind == "input" && t.task.name == "X")
            .unwrap()
            .identity()
            .to_owned();
        let before = inventory(store.path());
        assert_eq!(
            store.begin_consumer(&parent, &observed).unwrap_err().code,
            "CONSUMER_DEPENDENCY"
        );
        assert_eq!(inventory(store.path()), before);
        let outside = store
            .tasks()
            .iter()
            .find(|t| t.operation() == "observe_projection" && t.replicate() == 2)
            .unwrap()
            .identity()
            .to_owned();
        assert_eq!(
            store.begin_consumer(&parent, &outside).unwrap_err().code,
            "CONSUMER_TASK_SCOPE"
        );
        let metric = store
            .tasks()
            .iter()
            .find(|t| t.operation().starts_with("metric."))
            .unwrap()
            .identity()
            .to_owned();
        assert_eq!(
            store.begin_consumer(&parent, &metric).unwrap_err().code,
            "CONSUMER_TASK_SCOPE"
        );
    }
    #[test]
    fn open_attempt_and_committed_version_prevent_duplicate_dispatch() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        let tasks = store.consumer_tasks(&parent).unwrap();
        let id = tasks[0].identity();
        let begin = store.begin_consumer(&parent, id).unwrap();
        assert_eq!(
            store.begin_consumer(&parent, id).unwrap_err().code,
            "CONSUMER_OPEN_ATTEMPT"
        );
        let eligible = store
            .prepare_consumer_invocation(begin)
            .unwrap()
            .realize()
            .unwrap()
            .check_eligibility()
            .unwrap();
        let request = store.prepare_consumer_commitment(eligible).unwrap();
        store.commit_consumer(&request).unwrap();
        assert_eq!(
            store.begin_consumer(&parent, id).unwrap_err().code,
            "CONSUMER_TASK_ALREADY_COMMITTED"
        );
    }
    #[test]
    fn exact_old_consumer_and_generator_replays_after_descendants_do_not_change_history() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        let requests = execute(&mut store, &parent);
        let before = inventory(store.path());
        let counts = (
            store.consumers.invocations,
            store.consumers.candidates,
            store.consumers.accepted.len(),
        );
        for r in &requests {
            let d = store.commit_consumer(r).unwrap();
            assert_eq!(d.to_json(), store.resolve_consumer(r).unwrap().to_json());
        }
        store.resolve_commitment(&parent).unwrap();
        assert_eq!(inventory(store.path()), before);
        assert_eq!(
            (
                store.consumers.invocations,
                store.consumers.candidates,
                store.consumers.accepted.len()
            ),
            counts
        );
    }
    #[test]
    fn dropped_invocation_or_candidate_holds_actual_work_without_new_authority() {
        for after_work in [false, true] {
            let (_root, mut store, parent) = fresh(MEAN, false, true);
            let id = store.consumer_tasks(&parent).unwrap()[0]
                .identity()
                .to_owned();
            let begin = store.begin_consumer(&parent, &id).unwrap();
            let invocation = store.prepare_consumer_invocation(begin).unwrap();
            if after_work {
                drop(invocation.realize().unwrap())
            } else {
                drop(invocation)
            }
            let diagnostic = store.consumer_audit_json().unwrap_err().to_json();
            assert!(diagnostic.contains(if after_work {
                "CONSUMER_CANDIDATE_DROPPED"
            } else {
                "CONSUMER_INVOCATION_DROPPED"
            }));
            assert_eq!(store.consumers.invocations, usize::from(after_work));
            assert_eq!(store.consumers.accepted.len(), 0);
            assert!(store.begin_consumer(&parent, &id).is_err());
        }
    }
    #[test]
    fn corrupted_record_before_dispatch_or_commit_refuses_with_actual_counts() {
        for stage in [0, 1] {
            let (_root, mut store, parent) = fresh(MEAN, false, true);
            let id = store.consumer_tasks(&parent).unwrap()[0]
                .identity()
                .to_owned();
            let begin = store.begin_consumer(&parent, &id).unwrap();
            if stage == 0 {
                fs::write(store.path().join(filename(1, "BEGIN")), b"{}").unwrap();
                assert!(store.prepare_consumer_invocation(begin).is_err());
                assert_eq!(store.consumers.invocations, 0);
            } else {
                let eligible = store
                    .prepare_consumer_invocation(begin)
                    .unwrap()
                    .realize()
                    .unwrap()
                    .check_eligibility()
                    .unwrap();
                let r = store.prepare_consumer_commitment(eligible).unwrap();
                fs::write(store.path().join(filename(1, "BEGIN")), b"{}").unwrap();
                assert!(store.commit_consumer(&r).is_err());
                assert_eq!(store.consumers.invocations, 1);
            }
            assert_eq!(store.consumers.accepted.len(), 0);
        }
    }
    #[test]
    fn current_record_corruption_keeps_historical_commits_but_withholds_access() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        let requests = execute(&mut store, &parent);
        let original = fs::read(store.path().join(filename(1, "COMMIT"))).unwrap();
        fs::write(store.path().join(filename(1, "COMMIT")), b"{}").unwrap();
        assert!(store.commit_consumer(&requests[0]).is_err());
        assert_eq!(store.consumers.accepted.len(), 5);
        fs::write(store.path().join(filename(1, "COMMIT")), original).unwrap();
        assert!(store.consumer_audit_json().is_err());
    }
    #[test]
    fn hardlink_symlink_mode_and_inode_replacement_are_not_current_custody() {
        for mutation in 0..4 {
            let (_root, mut store, parent) = fresh(MEAN, false, true);
            let id = store.consumer_tasks(&parent).unwrap()[0]
                .identity()
                .to_owned();
            let r = request(&mut store, &parent, &id);
            store.commit_consumer(&r).unwrap();
            let p = store.path().join(filename(1, "CANDIDATE"));
            let bytes = fs::read(&p).unwrap();
            match mutation {
                0 => {
                    fs::hard_link(&p, store.path().join("linked")).unwrap();
                }
                1 => {
                    fs::remove_file(&p).unwrap();
                    symlink("COMMIT.json", &p).unwrap();
                }
                2 => fs::set_permissions(&p, Permissions::from_mode(0o644)).unwrap(),
                _ => {
                    fs::remove_file(&p).unwrap();
                    let mut f = OpenOptions::new()
                        .write(true)
                        .create_new(true)
                        .mode(0o600)
                        .open(&p)
                        .unwrap();
                    f.write_all(&bytes).unwrap();
                }
            }
            let held = store.consumers.records[&filename(1, "CANDIDATE")]
                .file
                .metadata()
                .unwrap();
            match mutation {
                0 => assert_eq!(held.nlink(), 2),
                1 | 3 => assert_eq!(held.nlink(), 0),
                2 => assert_eq!(held.mode() & 0o777, 0o644),
                _ => unreachable!(),
            }
            assert!(store.resolve_consumer(&r).is_err());
            assert_eq!(store.consumers.accepted.len(), 1);
        }
    }
    #[test]
    fn altered_private_task_grant_value_or_request_cannot_be_rehashed_into_authority() {
        for mutation in 0..3 {
            let (_root, mut store, parent) = fresh(MEAN, false, true);
            let id = store.consumer_tasks(&parent).unwrap()[0]
                .identity()
                .to_owned();
            let mut r = request(&mut store, &parent, &id);
            match mutation {
                0 => mutate(&mut r.plan.request, "identity", Json::string("forged")),
                1 => r.value = Ok(Value::Vector(vec![1.0; 4])),
                _ => {
                    let input = r.context.inputs.values_mut().next().unwrap();
                    mutate(&mut input.witness, "identity", Json::string("forged"));
                }
            }
            assert!(store.commit_consumer(&r).is_err());
            assert_eq!(store.consumers.accepted.len(), 0);
        }
    }
    #[test]
    fn every_begin_fault_retains_open_unacknowledged_work_and_prevents_a_second_begin() {
        for point in 1..=4 {
            let (_root, mut store, parent) = fresh(MEAN, false, true);
            let id = store.consumer_tasks(&parent).unwrap()[0]
                .identity()
                .to_owned();
            assert!(store.begin_consumer_inner(&parent, &id, point).is_err());
            assert_eq!(store.consumers.begin_count, 0);
            assert!(store.consumers.active.is_some());
            assert_eq!(store.consumers.invocations, 0);
            assert!(store.begin_consumer(&parent, &id).is_err());
        }
    }
    #[test]
    fn incomplete_candidate_cut_or_ambiguous_rename_never_admits_or_retries() {
        for point in 1..=9 {
            let (_root, mut store, parent) = fresh(MEAN, false, true);
            let id = store.consumer_tasks(&parent).unwrap()[0]
                .identity()
                .to_owned();
            let r = request(&mut store, &parent, &id);
            assert!(store.commit_consumer_inner(&r, point).is_err());
            assert_eq!(store.consumers.accepted.len(), 0);
            assert!(store.consumers.active.is_some());
            assert!(store.commit_consumer(&r).is_err());
            assert!(store.resolve_consumer(&r).is_err());
            assert_eq!(store.consumers.invocations, 1);
        }
    }
    #[test]
    fn known_published_cut_resolves_without_new_execution_or_another_event() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        let id = store.consumer_tasks(&parent).unwrap()[0]
            .identity()
            .to_owned();
        let r = request(&mut store, &parent, &id);
        assert!(store.commit_consumer_inner(&r, 10).is_err());
        assert_eq!(store.consumers.accepted.len(), 0);
        assert!(store.consumers.active.as_ref().unwrap().rename_completed);
        let transition = &store.consumers.records[&filename(1, "COMMIT")];
        let held_fd = transition.file.as_raw_fd();
        let held_stamp = transition.stamp;
        assert_eq!(
            Stamp::from(&transition.file.metadata().unwrap()),
            held_stamp
        );
        assert!(!store.path().join(filename(1, "COMMIT.pending")).exists());
        let before = inventory(store.path());
        assert!(
            store
                .audit_json()
                .unwrap()
                .contains("\"scientific_commits\":null")
        );
        let d = store.resolve_consumer(&r).unwrap();
        assert_eq!(d.to_json(), store.commit_consumer(&r).unwrap().to_json());
        assert_eq!(inventory(store.path()), before);
        assert_eq!(store.consumers.accepted.len(), 1);
        assert_eq!(store.consumers.invocations, 1);
        let transition = &store.consumers.records[&filename(1, "COMMIT")];
        assert_eq!(transition.file.as_raw_fd(), held_fd);
        assert_eq!(
            Stamp::from(&transition.file.metadata().unwrap()),
            held_stamp
        );
        assert_eq!(transition.file.metadata().unwrap().nlink(), 1);
    }
    #[test]
    fn lost_ack_after_durable_cut_keeps_positive_history_and_exact_disposition() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        let id = store.consumer_tasks(&parent).unwrap()[0]
            .identity()
            .to_owned();
        let r = request(&mut store, &parent, &id);
        assert!(store.commit_consumer_inner(&r, 11).is_err());
        assert_eq!(store.consumers.accepted.len(), 1);
        assert!(store.consumers.active.is_none());
        let before = inventory(store.path());
        assert_eq!(
            store.resolve_consumer(&r).unwrap().to_json(),
            r.plan.cut.render()
        );
        assert_eq!(inventory(store.path()), before);
    }
    #[test]
    fn pending_request_resolution_is_read_only_and_does_not_poison_correct_later_commit() {
        let (_root, mut store, parent) = fresh(MEAN, false, true);
        let id = store.consumer_tasks(&parent).unwrap()[0]
            .identity()
            .to_owned();
        let r = request(&mut store, &parent, &id);
        let before = inventory(store.path());
        assert_eq!(
            store.resolve_consumer(&r).unwrap_err().code,
            "CONSUMER_REQUEST_PENDING"
        );
        assert_eq!(inventory(store.path()), before);
        store.commit_consumer(&r).unwrap();
    }
    #[test]
    fn standard_error_requires_its_exact_committed_estimate_outcome() {
        let source=MEAN.replace("m = mean(X)","m = mean(X)\n    d = m-m").replace("output estimate : Estimate(T) = m","output estimate : Estimate(T) = m / d\n    output standard_error : StandardError(T) = sqrt(1)");
        let (_root, mut store, parent) = fresh(&source, false, true);
        execute(&mut store, &parent);
        let outputs = store
            .consumers
            .accepted
            .values()
            .filter(|a| a.context.task.kind == "output")
            .collect::<Vec<_>>();
        assert_eq!(outputs.len(), 2);
        for output in outputs {
            assert_eq!(output.value.as_ref().unwrap_err().code, "ZERO_DIVISOR");
        }
    }
    #[test]
    fn oversized_consumer_source_refuses_at_inherited_resource_admission_before_store_creation() {
        let locals = (0..253)
            .map(|i| format!("    z{i} = 0\n"))
            .collect::<String>();
        let source = MEAN
            .replace("    m = mean(X)", &format!("{locals}    m = mean(X)"))
            .replace("SampleMeanDemo", "S")
            .replace("SampleMean", "M")
            .replace("Average", "A")
            .replace("replicates = 4", "replicates = 1");
        let root = Root::new();
        let before = inventory(&root.0);
        let document = check_and_plan(source.as_bytes(), "oversized-consumers.sl", None).unwrap();
        let error = occurrence::prepare_occurrence(
            &document,
            OccurrenceOptions::new("oversized-consumers"),
        )
        .unwrap_err();
        assert_eq!(error.code, "REALIZATION_RECEIPT_LIMIT");
        assert_eq!(inventory(&root.0), before);
        assert!(before.is_empty());
        assert!(error.to_json().contains("\"store_accessed\":false"));
    }
    #[test]
    fn publication_unwinds_keep_one_attempt_and_only_known_rename_can_resolve() {
        for point in [1, 4, 8, 9, 10, 11] {
            let (_root, mut store, parent) = fresh(MEAN, false, true);
            let id = store.consumer_tasks(&parent).unwrap()[0]
                .identity()
                .to_owned();
            let r = request(&mut store, &parent, &id);
            assert!(
                std::panic::catch_unwind(std::panic::AssertUnwindSafe(
                    || store.commit_consumer_inner(&r, point + 100)
                ))
                .is_err()
            );
            assert_eq!(store.consumers.invocations, 1);
            if point >= 10 {
                assert!(store.resolve_consumer(&r).is_ok());
                assert_eq!(store.consumers.accepted.len(), 1);
            } else {
                assert!(store.resolve_consumer(&r).is_err());
                assert_eq!(store.consumers.accepted.len(), 0);
                assert!(store.begin_consumer(&parent, &id).is_err());
            }
        }
    }
    #[test]
    fn retained_consumer_handles_reject_equal_byte_recreation_for_every_record_role() {
        for suffix in ["BEGIN", "CANDIDATE", "COMMIT"] {
            let (_root, mut store, parent) = fresh(MEAN, false, true);
            let id = store.consumer_tasks(&parent).unwrap()[0]
                .identity()
                .to_owned();
            let r = request(&mut store, &parent, &id);
            let committed = store.commit_consumer(&r).unwrap().to_json();
            let name = filename(1, suffix);
            let path = store.path().join(&name);
            let bytes = fs::read(&path).unwrap();
            let record = &store.consumers.records[&name];
            let original = record.stamp;
            assert_eq!(Stamp::from(&record.file.metadata().unwrap()), original);
            fs::remove_file(&path).unwrap();
            assert_eq!(record.file.metadata().unwrap().nlink(), 0);
            let mut replacement = OpenOptions::new()
                .write(true)
                .create_new(true)
                .mode(0o600)
                .open(&path)
                .unwrap();
            replacement.write_all(&bytes).unwrap();
            replacement.sync_all().unwrap();
            drop(replacement);
            assert_eq!(fs::read(&path).unwrap(), bytes);
            assert_eq!(fs::metadata(&path).unwrap().mode() & 0o777, 0o600);
            assert_ne!(Stamp::from(&fs::metadata(&path).unwrap()), original);
            assert_eq!(Stamp::from(&record.file.metadata().unwrap()), original);
            assert_eq!(record.file.metadata().unwrap().nlink(), 0);
            let before = inventory(store.path());
            let error = store.resolve_consumer(&r).unwrap_err();
            assert_eq!(error.code, "CONSUMER_RECORD_INTEGRITY");
            assert_eq!(inventory(store.path()), before);
            assert_eq!(store.consumers.accepted.len(), 1);
            assert_eq!(store.consumers.invocations, 1);
            assert!(store.consumers.active.is_none());
            assert_eq!(
                store.commitment.json().get("committed_task_versions"),
                Some(&Json::number(1))
            );
            assert_eq!(store.invocation_progress.words_json(), Json::number(8));
            assert_eq!(
                store
                    .consumers
                    .accepted
                    .values()
                    .next()
                    .unwrap()
                    .plan
                    .cut
                    .render(),
                committed
            );
            assert!(error.to_json().contains("\"committed_task_versions\":1"));
            assert!(error.to_json().contains("\"attempt_unresolved\":false"));
        }
    }
}
