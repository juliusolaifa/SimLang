//! Checked, source-derived scientific descriptors for the bounded inspection profile.
//!
//! Plan verification is distinct from runtime readiness and admission. No public
//! constructor accepts JSON as a verified document or dispatch credential.

use crate::frontend::{self, Diagnostic, Json, Span};
use crate::identity::{self, CanonicalValue, DescriptorIdentity};
use crate::{BUILD_COMMIT, REFERENCE_COMMIT, VERSION};
use std::collections::{BTreeMap, BTreeSet, VecDeque};

pub const PROFILE_ID: &str = "scalar-normal-inspection-v0.1";
pub const MAX_SCENARIOS: usize = 256;
pub const MAX_FACTORS: usize = 16;
pub const MAX_METHODS: usize = 16;
pub const MAX_DRAW_COUNT: u64 = 4096;
pub const MAX_REPLICATES: u64 = 1_000_000;
pub const MAX_UNITS: u64 = 1_000_000;
pub const MAX_NODES: usize = 16_384;
pub const MAX_EDGES: usize = 65_536;
pub const MAX_ID_BYTES: usize = 8192;
pub const MAX_DESCRIPTOR_BYTES: usize = 32 * 1024 * 1024;

pub type PlanDiagnostic = Diagnostic;
type Result<T> = std::result::Result<T, PlanDiagnostic>;

fn diagnostic(
    stage: &'static str,
    code: &'static str,
    message: impl Into<String>,
) -> PlanDiagnostic {
    Diagnostic::new(
        stage,
        code,
        message,
        Span {
            byte_start: 0,
            byte_end: 0,
            line: 1,
            column: 1,
        },
    )
}

fn need(ok: bool, code: &'static str, message: impl Into<String>) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(diagnostic("plan", code, message))
    }
}

fn identifier(value: &str) -> bool {
    !value.is_empty() && value.len() <= MAX_ID_BYTES && !value.contains('\0')
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ScientificKind {
    Ordinary,
    Target,
    Estimate,
    StandardError,
    ConfidenceSet,
    PValue,
    TestDecision,
    Metric,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Carrier {
    ExactInteger,
    Real,
    Boolean,
    Law,
    Interval,
    RegisteredFit,
    RegressionStandardErrors,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PortType {
    pub kind: ScientificKind,
    pub carrier: Carrier,
    pub domain: String,
    pub target: Option<String>,
    pub shape: Vec<u64>,
}

impl PortType {
    fn validate(&self) -> Result<()> {
        let domain_ok = match self.carrier {
            Carrier::ExactInteger => matches!(
                self.domain.as_str(),
                "Integer" | "Natural" | "PositiveInteger"
            ),
            Carrier::Real => matches!(
                self.domain.as_str(),
                "Real" | "PositiveReal" | "NonnegativeReal" | "Rational" | "Probability"
            ),
            Carrier::Boolean => {
                self.domain == "Boolean"
                    || (self.domain == "Hypothesis"
                        && self.kind == ScientificKind::Target
                        && self.shape.is_empty())
            }
            Carrier::Law => matches!(
                self.domain.as_str(),
                "Normal" | "StudentT" | "PointMass" | "Bernoulli" | "Binomial" | "Poisson"
            ),
            Carrier::Interval => self.domain == "Interval",
            Carrier::RegressionStandardErrors => {
                self.domain == crate::registered_fit::STANDARD_ERRORS_DOMAIN
                    && self.kind == ScientificKind::StandardError
                    && self.shape == [2]
            }
            Carrier::RegisteredFit => {
                self.domain == crate::registered_fit::DOMAIN
                    && self.kind == ScientificKind::Ordinary
                    && self.shape.is_empty()
            }
        };
        need(
            domain_ok,
            "PLAN_TYPE_DOMAIN",
            "carrier and mathematical domain disagree",
        )?;
        let governed_target = !matches!(self.kind, ScientificKind::Ordinary);
        let target_ok = if governed_target {
            self.target.as_deref().is_some_and(identifier)
        } else {
            self.target.is_none()
        };
        need(
            target_ok,
            "PLAN_TARGET",
            "scientific role has the wrong nominal target alternative",
        )?;
        if matches!(self.kind, ScientificKind::ConfidenceSet) {
            need(
                self.carrier == Carrier::Interval,
                "PLAN_TYPE_ROLE",
                "confidence-set carrier must be an interval",
            )?;
        }
        if matches!(
            self.kind,
            ScientificKind::Estimate | ScientificKind::StandardError | ScientificKind::Metric
        ) {
            need(
                matches!(self.carrier, Carrier::Real | Carrier::ExactInteger)
                    || self.carrier == Carrier::RegressionStandardErrors,
                "PLAN_TYPE_ROLE",
                "numeric scientific role requires a numeric carrier",
            )?;
        }
        match self.kind {
            ScientificKind::PValue => need(
                self.domain == "Probability" && self.shape.is_empty(),
                "PLAN_TYPE_ROLE",
                "a p-value requires a scalar probability carrier",
            )?,
            ScientificKind::TestDecision => need(
                self.domain == "Boolean" && self.shape.is_empty(),
                "PLAN_TYPE_ROLE",
                "a test decision requires a scalar Boolean carrier",
            )?,
            _ => {}
        }
        if matches!(self.carrier, Carrier::Law | Carrier::Interval) {
            need(
                self.shape.is_empty(),
                "PLAN_TYPE_SHAPE",
                "this law/interval profile is scalar",
            )?;
        }
        need(
            self.shape.len() <= 8,
            "PLAN_TYPE_SHAPE",
            "shape rank exceeds inspection profile",
        )?;
        let mut count = 1_u64;
        for dimension in &self.shape {
            need(
                *dimension > 0 && *dimension <= MAX_DRAW_COUNT,
                "PLAN_TYPE_SHAPE",
                "shape dimension exceeds inspection profile",
            )?;
            count = count.checked_mul(*dimension).ok_or_else(|| {
                diagnostic("plan", "PLAN_TYPE_SHAPE", "shape arithmetic overflow")
            })?;
            need(
                count <= MAX_UNITS,
                "PLAN_TYPE_SHAPE",
                "shape element count exceeds inspection profile",
            )?;
        }
        Ok(())
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PlanPort {
    pub name: String,
    pub ty: PortType,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum GrantKind {
    Internal,
    Public,
    Observed,
    Reference,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PlanInput {
    pub name: String,
    pub producer: String,
    pub port: String,
    pub ty: PortType,
    pub grant: String,
    pub required_grant: GrantKind,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PlanNode {
    pub id: String,
    pub operation: String,
    pub revision: String,
    pub inputs: Vec<PlanInput>,
    pub outputs: Vec<PlanPort>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct InformationGrant {
    pub id: String,
    pub producer: String,
    pub port: String,
    pub consumer: String,
    pub kind: GrantKind,
}

/// A graph candidate is not a scientific plan or an execution grant.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PlanningGraph {
    pub nodes: Vec<PlanNode>,
    pub grants: Vec<InformationGrant>,
}

/// Structural/type/edge verification only. Source authority is checked separately.
#[derive(Clone, Debug)]
pub struct VerifiedGraph {
    nodes: usize,
    edges: usize,
    topological_order: Vec<String>,
}

impl VerifiedGraph {
    pub fn node_count(&self) -> usize {
        self.nodes
    }
    pub fn edge_count(&self) -> usize {
        self.edges
    }
    pub fn topological_order(&self) -> &[String] {
        &self.topological_order
    }
}

/// Verify graph closure and exact typed grants without executing any node.
pub fn verify_graph(graph: &PlanningGraph) -> Result<VerifiedGraph> {
    need(
        !graph.nodes.is_empty() && graph.nodes.len() <= MAX_NODES,
        "PLAN_NODE_LIMIT",
        "node count outside inspection profile",
    )?;
    need(
        graph.grants.len() <= MAX_EDGES,
        "PLAN_EDGE_LIMIT",
        "grant count exceeds inspection profile",
    )?;
    let mut node_indices = BTreeMap::new();
    let mut ports = BTreeMap::new();
    let mut edge_count = 0_usize;
    for (index, node) in graph.nodes.iter().enumerate() {
        need(
            identifier(&node.id) && identifier(&node.operation) && identifier(&node.revision),
            "PLAN_NODE_ID",
            "invalid node or operation identity",
        )?;
        need(
            node_indices.insert(node.id.as_str(), index).is_none(),
            "PLAN_DUPLICATE_NODE",
            "duplicate logical node identity",
        )?;
        need(
            !node.outputs.is_empty(),
            "PLAN_PORT",
            "a planned producer must declare an output",
        )?;
        for port in &node.outputs {
            need(
                identifier(&port.name),
                "PLAN_PORT",
                "invalid output port name",
            )?;
            port.ty.validate()?;
            need(
                ports
                    .insert((node.id.as_str(), port.name.as_str()), &port.ty)
                    .is_none(),
                "PLAN_DUPLICATE_PORT",
                "duplicate output port",
            )?;
        }
        edge_count = edge_count
            .checked_add(node.inputs.len())
            .ok_or_else(|| diagnostic("plan", "PLAN_EDGE_LIMIT", "edge arithmetic overflow"))?;
        need(
            edge_count <= MAX_EDGES,
            "PLAN_EDGE_LIMIT",
            "edge count exceeds inspection profile",
        )?;
    }
    let mut grants = BTreeMap::new();
    for grant in &graph.grants {
        need(
            identifier(&grant.id),
            "PLAN_GRANT",
            "invalid grant identity",
        )?;
        need(
            grants.insert(grant.id.as_str(), grant).is_none(),
            "PLAN_DUPLICATE_GRANT",
            "duplicate grant identity",
        )?;
        need(
            node_indices.contains_key(grant.consumer.as_str())
                && ports.contains_key(&(grant.producer.as_str(), grant.port.as_str())),
            "PLAN_DANGLING_GRANT",
            "grant does not bind declared producer and consumer",
        )?;
    }
    let mut prerequisites = BTreeSet::new();
    let mut used_grants = BTreeSet::new();
    for (consumer_index, node) in graph.nodes.iter().enumerate() {
        let mut input_names = BTreeSet::new();
        for input in &node.inputs {
            need(
                identifier(&input.name) && input_names.insert(input.name.as_str()),
                "PLAN_INPUT",
                "duplicate or invalid input port",
            )?;
            input.ty.validate()?;
            let producer_type = ports
                .get(&(input.producer.as_str(), input.port.as_str()))
                .ok_or_else(|| {
                    diagnostic(
                        "plan",
                        "PLAN_DANGLING_INPUT",
                        "required producer port is not in the graph",
                    )
                })?;
            need(
                **producer_type == input.ty,
                "PLAN_INPUT_TYPE",
                "required type, target, domain or shape differs from producer port",
            )?;
            let grant = grants.get(input.grant.as_str()).ok_or_else(|| {
                diagnostic(
                    "plan",
                    "PLAN_MISSING_GRANT",
                    "required information grant is missing",
                )
            })?;
            need(
                grant.producer == input.producer
                    && grant.port == input.port
                    && grant.consumer == node.id
                    && grant.kind == input.required_grant,
                "PLAN_GRANT_BINDING",
                "grant does not match the exact required input",
            )?;
            used_grants.insert(input.grant.as_str());
            let producer_index = node_indices[input.producer.as_str()];
            prerequisites.insert((producer_index, consumer_index));
        }
    }
    need(
        used_grants.len() == grants.len(),
        "PLAN_UNUSED_GRANT",
        "unbound grants are not part of this checked graph",
    )?;
    let mut indegree = vec![0_usize; graph.nodes.len()];
    let mut outgoing = vec![Vec::new(); graph.nodes.len()];
    for (producer, consumer) in prerequisites {
        indegree[consumer] += 1;
        outgoing[producer].push(consumer);
    }
    let mut available: VecDeque<_> = indegree
        .iter()
        .enumerate()
        .filter_map(|(index, degree)| (*degree == 0).then_some(index))
        .collect();
    let mut order = Vec::with_capacity(graph.nodes.len());
    while let Some(index) = available.pop_front() {
        order.push(graph.nodes[index].id.clone());
        for successor in &outgoing[index] {
            indegree[*successor] -= 1;
            if indegree[*successor] == 0 {
                available.push_back(*successor);
            }
        }
    }
    need(
        order.len() == graph.nodes.len(),
        "PLAN_CYCLE",
        "scientific prerequisites contain a cycle",
    )?;
    Ok(VerifiedGraph {
        nodes: graph.nodes.len(),
        edges: edge_count,
        topological_order: order,
    })
}

fn field<'a>(value: &'a Json, name: &str) -> Result<&'a Json> {
    value.get(name).ok_or_else(|| {
        diagnostic(
            "plan",
            "PLAN_SCHEMA",
            format!("missing descriptor field {name}"),
        )
    })
}
fn text(value: &Json) -> Result<&str> {
    value
        .as_str()
        .ok_or_else(|| diagnostic("plan", "PLAN_SCHEMA", "expected descriptor text"))
}
fn list(value: &Json) -> Result<&[Json]> {
    value
        .as_array()
        .ok_or_else(|| diagnostic("plan", "PLAN_SCHEMA", "expected descriptor list"))
}
fn grant_kind(value: &str) -> Result<GrantKind> {
    match value {
        "internal" => Ok(GrantKind::Internal),
        "public" => Ok(GrantKind::Public),
        "observed" => Ok(GrantKind::Observed),
        "reference" => Ok(GrantKind::Reference),
        _ => Err(diagnostic("plan", "PLAN_GRANT_KIND", "unknown grant kind")),
    }
}
fn port_type(value: &Json) -> Result<PortType> {
    let kind = match text(field(value, "kind")?)? {
        "ordinary" => ScientificKind::Ordinary,
        "target" => ScientificKind::Target,
        "estimate" => ScientificKind::Estimate,
        "standard_error" => ScientificKind::StandardError,
        "confidence_set" => ScientificKind::ConfidenceSet,
        "p_value" => ScientificKind::PValue,
        "test_decision" => ScientificKind::TestDecision,
        "metric" => ScientificKind::Metric,
        _ => {
            return Err(diagnostic(
                "plan",
                "PLAN_TYPE_KIND",
                "unknown scientific kind",
            ));
        }
    };
    let carrier = match text(field(value, "carrier")?)? {
        "exact_integer" => Carrier::ExactInteger,
        "real" => Carrier::Real,
        "boolean" => Carrier::Boolean,
        "law" => Carrier::Law,
        "interval" => Carrier::Interval,
        "registered_fit" => Carrier::RegisteredFit,
        "registered_regression_standard_errors" => Carrier::RegressionStandardErrors,
        _ => {
            return Err(diagnostic(
                "plan",
                "PLAN_TYPE_CARRIER",
                "unknown mathematical carrier",
            ));
        }
    };
    let target = match field(value, "target")? {
        Json::Null => None,
        value => Some(text(value)?.to_owned()),
    };
    let shape = list(field(value, "shape")?)?
        .iter()
        .map(|value| {
            value.as_number().map(|n| n as u64).ok_or_else(|| {
                diagnostic(
                    "plan",
                    "PLAN_SCHEMA",
                    "shape must contain exact nonnegative integers",
                )
            })
        })
        .collect::<Result<_>>()?;
    Ok(PortType {
        kind,
        carrier,
        domain: text(field(value, "domain")?)?.to_owned(),
        target,
        shape,
    })
}
fn decode_graph(value: &Json) -> Result<PlanningGraph> {
    let nodes = list(field(value, "nodes")?)?
        .iter()
        .map(|node| {
            let outputs = list(field(node, "outputs")?)?
                .iter()
                .map(|port| {
                    Ok(PlanPort {
                        name: text(field(port, "name")?)?.to_owned(),
                        ty: port_type(field(port, "type")?)?,
                    })
                })
                .collect::<Result<_>>()?;
            let inputs = list(field(node, "inputs")?)?
                .iter()
                .map(|input| {
                    Ok(PlanInput {
                        name: text(field(input, "name")?)?.to_owned(),
                        producer: text(field(input, "producer")?)?.to_owned(),
                        port: text(field(input, "port")?)?.to_owned(),
                        ty: port_type(field(input, "type")?)?,
                        grant: text(field(input, "grant")?)?.to_owned(),
                        required_grant: grant_kind(text(field(input, "required_grant")?)?)?,
                    })
                })
                .collect::<Result<_>>()?;
            if let Some(realized) = node.get("realized") {
                need(
                    *realized == Json::Bool(false),
                    "PLAN_REALIZED_CLAIM",
                    "planning cannot claim a realized producer",
                )?;
            }
            Ok(PlanNode {
                id: text(field(node, "id")?)?.to_owned(),
                operation: text(field(node, "operation")?)?.to_owned(),
                revision: text(field(node, "revision")?)?.to_owned(),
                inputs,
                outputs,
            })
        })
        .collect::<Result<_>>()?;
    let grants = list(field(value, "grants")?)?
        .iter()
        .map(|grant| {
            Ok(InformationGrant {
                id: text(field(grant, "id")?)?.to_owned(),
                producer: text(field(grant, "producer")?)?.to_owned(),
                port: text(field(grant, "port")?)?.to_owned(),
                consumer: text(field(grant, "consumer")?)?.to_owned(),
                kind: grant_kind(text(field(grant, "kind")?)?)?,
            })
        })
        .collect::<Result<_>>()?;
    Ok(PlanningGraph { nodes, grants })
}

fn canonical(value: &Json) -> CanonicalValue {
    match value {
        Json::Null => CanonicalValue::Null,
        Json::Bool(value) => CanonicalValue::Boolean(*value),
        Json::Number(value) => CanonicalValue::Integer(*value as i128),
        Json::String(value) => CanonicalValue::Text(value.clone()),
        Json::Array(values) => CanonicalValue::List(values.iter().map(canonical).collect()),
        Json::Object(fields) | Json::Node { fields, .. } => CanonicalValue::Record(
            fields
                .iter()
                .map(|(name, value)| (name.clone(), canonical(value)))
                .collect(),
        ),
    }
}
fn identify(domain: &str, value: &CanonicalValue) -> Result<DescriptorIdentity> {
    identity::identify(domain, value).map_err(|error| {
        let stage = if matches!(error.code, "IDENTITY_SIZE" | "IDENTITY_DEPTH") {
            "capability"
        } else {
            "plan"
        };
        diagnostic(stage, error.code, error.message)
    })
}
fn identity_json(value: &DescriptorIdentity) -> Json {
    Json::object(vec![
        ("schema", Json::string(identity::CANONICAL_SCHEMA)),
        ("domain", Json::string(&value.domain)),
        ("sha256", Json::string(&value.sha256)),
        (
            "canonical_hex",
            Json::string(identity::hex(&value.canonical)),
        ),
    ])
}

/// An opaque, source-derived plan verified only for the declared inspection purpose.
#[derive(Clone, Debug)]
pub struct VerifiedPlan {
    identity: DescriptorIdentity,
    graph: VerifiedGraph,
    units: u64,
}
impl VerifiedPlan {
    pub fn scientific_identity(&self) -> &str {
        &self.identity.sha256
    }
    pub fn node_count(&self) -> usize {
        self.graph.node_count()
    }
    pub fn edge_count(&self) -> usize {
        self.graph.edge_count()
    }
    pub fn unit_count(&self) -> u64 {
        self.units
    }
}

#[derive(Clone, Debug)]
pub struct VerifiedDocument {
    source: Json,
    scientific: Json,
    execution_request: Json,
    report_request: Json,
    binding: Json,
    source_identity: DescriptorIdentity,
    execution_identity: DescriptorIdentity,
    report_identity: DescriptorIdentity,
    binding_identity: DescriptorIdentity,
    plan: VerifiedPlan,
    counts: Json,
}
impl VerifiedDocument {
    /// Immutable checked descriptor for in-process qualification lowering.
    /// This accessor neither constructs authority nor grants production dispatch.
    pub(crate) fn scientific_descriptor(&self) -> &Json {
        &self.scientific
    }

    /// Source-bound request only; a separate occurrence gate owns store effects.
    pub(crate) fn execution_descriptor(&self) -> &Json {
        &self.execution_request
    }

    pub(crate) fn report_descriptor(&self) -> &Json {
        &self.report_request
    }

    pub fn plan(&self) -> &VerifiedPlan {
        &self.plan
    }
    pub fn source_identity(&self) -> &str {
        &self.source_identity.sha256
    }
    pub fn execution_request_identity(&self) -> &str {
        &self.execution_identity.sha256
    }
    pub fn report_request_identity(&self) -> &str {
        &self.report_identity.sha256
    }
    pub fn binding_identity(&self) -> &str {
        &self.binding_identity.sha256
    }
    pub fn to_json(&self) -> String {
        self.render("PlanVerified")
    }
    pub fn check_json(&self) -> String {
        self.render("Checked")
    }
    fn render(&self, status: &str) -> String {
        Json::object(vec![
            ("schema", Json::string("SimLang-Native-CheckedPlan-v0.1")),
            ("status", Json::string(status)),
            ("profile", Json::string(PROFILE_ID)),
            ("purpose", Json::string("inspection")),
            ("scientific_typing", Json::Bool(true)),
            ("plan_verified", Json::Bool(true)),
            ("plan_ready", Json::Bool(false)),
            ("runtime_ready", Json::Bool(false)),
            ("dispatch_authorized", Json::Bool(false)),
            ("scientific_execution", Json::Bool(false)),
            ("scientific_admission", Json::Bool(false)),
            ("scientific_work_started", Json::Bool(false)),
            ("randomization_words_consumed", Json::number(0)),
            ("store_accessed", Json::Bool(false)),
            ("source", self.source.clone()),
            ("scientific", self.scientific.clone()),
            ("execution_request", self.execution_request.clone()),
            ("report_request", self.report_request.clone()),
            ("binding", self.binding.clone()),
            ("counts", self.counts.clone()),
            (
                "identities",
                Json::object(vec![
                    ("source", identity_json(&self.source_identity)),
                    ("scientific", identity_json(&self.plan.identity)),
                    ("execution_request", identity_json(&self.execution_identity)),
                    ("report_request", identity_json(&self.report_identity)),
                    ("binding", identity_json(&self.binding_identity)),
                ]),
            ),
        ])
        .render()
    }
}

/// Inspect checked target definitions and invocation inputs without authorizing
/// outputs, evaluation, registration or dispatch.
pub fn check_targets(bytes: &[u8], locator: &str, study: Option<&str>) -> Result<String> {
    need(
        locator.len() <= MAX_ID_BYTES && !locator.contains('\0'),
        "SOURCE_LOCATOR",
        "source locator exceeds inspection profile",
    )?;
    let parsed = frontend::inspect(bytes)?;
    let source_digest = identity::sha256_hex(bytes);
    let bound = crate::source::bind(
        parsed.ast(),
        "simlang.native",
        "1",
        study,
        true,
        &source_digest,
    )?;
    verify_graph(&decode_graph(field(&bound.scientific, "graph")?)?)?;
    Ok(Json::object(vec![
        ("schema", Json::string("SimLang-Native-TargetInspection-v1")),
        ("locator", Json::string(locator)),
        ("source_sha256", Json::string(source_digest)),
        ("inspection_only", Json::Bool(true)),
        ("dispatch_authorized", Json::Bool(false)),
        ("scientific_admission", Json::Bool(false)),
        ("descriptor", bound.scientific),
    ])
    .render())
}

/// Check one combined source module and a selected study without host I/O or draws.
pub fn check_and_plan(
    bytes: &[u8],
    locator: &str,
    study: Option<&str>,
) -> Result<VerifiedDocument> {
    need(
        locator.len() <= MAX_ID_BYTES && !locator.contains('\0'),
        "SOURCE_LOCATOR",
        "source locator exceeds inspection profile",
    )?;
    let parsed = frontend::inspect(bytes)?;
    let bound = crate::source::bind(
        parsed.ast(),
        "simlang.native",
        "1",
        study,
        false,
        &identity::sha256_hex(bytes),
    )?;
    need(
        bound.scenario_count > 0 && bound.scenario_count <= MAX_SCENARIOS,
        "PLAN_POPULATION",
        "scenario count outside inspection profile",
    )?;
    need(
        bound.replicates > 0 && bound.replicates <= MAX_REPLICATES,
        "PLAN_POPULATION",
        "replication count outside inspection profile",
    )?;
    let units = (bound.scenario_count as u64)
        .checked_mul(bound.replicates)
        .ok_or_else(|| diagnostic("plan", "PLAN_RESOURCE_OVERFLOW", "unit arithmetic overflow"))?;
    if units > MAX_UNITS {
        return Err(diagnostic(
            "capability",
            "PLAN_UNIT_LIMIT",
            "required population exceeds inspection profile; no units were dropped",
        ));
    }
    need(
        bound.method_count > 0 && bound.method_count <= MAX_METHODS,
        "PLAN_METHOD_LIMIT",
        "method count outside inspection profile",
    )?;
    need(
        bound.words_per_scenario.len() == bound.scenario_count,
        "PLAN_RANDOMIZATION",
        "draw obligations do not cover every scenario",
    )?;
    let mut primitive_words = 0_u64;
    for words in &bound.words_per_scenario {
        need(
            *words <= 2_147_483_647,
            "PLAN_RANDOMIZATION",
            "per-unit primitive budget exceeds reference profile",
        )?;
        primitive_words = words
            .checked_mul(bound.replicates)
            .and_then(|n| primitive_words.checked_add(n))
            .ok_or_else(|| {
                diagnostic(
                    "plan",
                    "PLAN_RESOURCE_OVERFLOW",
                    "primitive budget arithmetic overflow",
                )
            })?;
    }
    let graph = verify_graph(&decode_graph(field(&bound.scientific, "graph")?)?)?;
    let source_identity = identify(
        "simlang/source/v1",
        &CanonicalValue::Record(vec![
            ("role".to_owned(), CanonicalValue::Text("module".to_owned())),
            (
                "selected_study".to_owned(),
                CanonicalValue::Text(bound.selected_study.clone()),
            ),
            ("bytes".to_owned(), CanonicalValue::Bytes(bytes.to_vec())),
        ]),
    )?;
    let source = Json::object(vec![
        ("role", Json::string("module")),
        ("selected_study", Json::string(&bound.selected_study)),
        ("locator", Json::string(locator)),
        ("byte_length", Json::number(bytes.len())),
        ("text", Json::string(parsed.raw_source())),
        ("raw_sha256", Json::string(identity::sha256_hex(bytes))),
    ]);
    let scientific = Json::object(vec![
        ("schema", Json::string("SimLang-Native-ScientificPlan-v0.1")),
        ("profile", Json::string(PROFILE_ID)),
        ("purpose", Json::string("inspection")),
        ("namespace", Json::string("simlang.native")),
        ("revision", Json::string("1")),
        ("study", Json::string(&bound.selected_study)),
        ("descriptor", bound.scientific),
    ]);
    let scientific_identity = identify("simlang/scientific-plan/v1", &canonical(&scientific))?;
    let execution_request = Json::object(vec![
        (
            "schema",
            Json::string("SimLang-Native-ExecutionRequest-v0.1"),
        ),
        (
            "scientific_plan_id",
            Json::string(&scientific_identity.sha256),
        ),
        ("request", bound.execution.clone()),
    ]);
    let report_request = Json::object(vec![
        ("schema", Json::string("SimLang-Native-ReportRequest-v0.1")),
        (
            "scientific_plan_id",
            Json::string(&scientific_identity.sha256),
        ),
        ("request", bound.reporting.clone()),
    ]);
    let execution_identity = identify(
        "simlang/execution-request/v1",
        &canonical(&execution_request),
    )?;
    let report_identity = identify("simlang/report-request/v1", &canonical(&report_request))?;
    let binding = Json::object(vec![
        ("schema", Json::string("SimLang-Native-RequestBinding-v0.1")),
        ("profile", Json::string(PROFILE_ID)),
        (
            "scientific_plan_id",
            Json::string(&scientific_identity.sha256),
        ),
        ("source_id", Json::string(&source_identity.sha256)),
        ("execution", bound.execution),
        ("reporting", bound.reporting),
        (
            "engine",
            Json::object(vec![
                ("version", Json::string(VERSION)),
                ("build_commit", Json::string(BUILD_COMMIT)),
                ("reference_commit", Json::string(REFERENCE_COMMIT)),
            ]),
        ),
        ("runtime_binding_verified", Json::Bool(false)),
    ]);
    let binding_identity = identify("simlang/operational-binding/v1", &canonical(&binding))?;
    let counts = Json::object(vec![
        ("scenarios", Json::number(bound.scenario_count)),
        ("replicates", Json::number(bound.replicates as usize)),
        ("units", Json::number(units as usize)),
        ("methods", Json::number(bound.method_count)),
        ("nodes", Json::number(graph.node_count())),
        ("edges", Json::number(graph.edge_count())),
        (
            "primitive_word_obligations",
            Json::string(primitive_words.to_string()),
        ),
    ]);
    let plan = VerifiedPlan {
        identity: scientific_identity,
        graph,
        units,
    };
    Ok(VerifiedDocument {
        source,
        scientific,
        execution_request,
        report_request,
        binding,
        source_identity,
        execution_identity,
        report_identity,
        binding_identity,
        plan,
        counts,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn descriptor(realized: Option<Json>) -> Json {
        let mut producer = Json::object(vec![
            ("id", Json::string("producer")),
            ("operation", Json::string("exact_literal")),
            ("revision", Json::string("r1")),
            ("inputs", Json::Array(vec![])),
            (
                "outputs",
                Json::Array(vec![Json::object(vec![
                    ("name", Json::string("value")),
                    (
                        "type",
                        Json::object(vec![
                            ("kind", Json::string("ordinary")),
                            ("carrier", Json::string("real")),
                            ("domain", Json::string("Real")),
                            ("target", Json::Null),
                            ("shape", Json::Array(vec![])),
                        ]),
                    ),
                ])]),
            ),
        ]);
        if let (Some(realized), Json::Object(fields)) = (realized, &mut producer) {
            fields.push(("realized".to_owned(), realized));
        }
        Json::object(vec![
            ("nodes", Json::Array(vec![producer])),
            ("grants", Json::Array(vec![])),
        ])
    }

    #[test]
    fn private_descriptor_decoder_cannot_promote_realization_claims() {
        for realized in [None, Some(Json::Bool(false))] {
            let graph = decode_graph(&descriptor(realized)).unwrap();
            assert_eq!(verify_graph(&graph).unwrap().node_count(), 1);
        }
        for realized in [Json::Bool(true), Json::Null, Json::string("false")] {
            let error = decode_graph(&descriptor(Some(realized))).unwrap_err();
            assert_eq!(error.stage, "plan");
            assert_eq!(error.code, "PLAN_REALIZED_CLAIM");
        }
    }
}
