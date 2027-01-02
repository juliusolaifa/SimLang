//! Fresh, source-bound occurrence registration and durable qualification BEGIN.
//!
//! This component does not supply a production executor or a recovered writer.
//! Only an in-process verified source document can enter the preparation gate.
//! Evidence JSON is descriptive and cannot be imported as authority. BEGIN
//! holds one local attempt; only the separately qualified commitment transition
//! can resolve that attempt. A BEGIN itself grants no invocation or admission.
//!
//! Store profile: Linux x86_64, a fresh empty private qualification root on a
//! trusted local filesystem, cooperating processes, no hostile concurrent path
//! replacement, and ordinary file/directory synchronization semantics. Process
//! loss is qualified; power-loss, remote filesystems, restart, rollback recovery,
//! external path races and production custody are not supplied by this profile.

use crate::checked::VerifiedDocument;
use crate::exact::Exact;
use crate::frontend::Json;
use crate::identity::{self, CanonicalValue};
use crate::{
    BOOK_COMMIT, BUILD_COMMIT, REFERENCE_COMMIT, VERSION, commitment, invocation, realization, rng,
};
use std::cell::Cell;
use std::collections::{BTreeMap, BTreeSet};
use std::fs::{self, DirBuilder, File, Metadata, OpenOptions};
use std::io::{Read, Write};
use std::os::unix::fs::{DirBuilderExt, MetadataExt, OpenOptionsExt};
use std::path::{Component, Path, PathBuf};

pub const PROFILE_ID: &str = "source-bound-generator-begin-qualification-v1";
pub const STORE_PROFILE: &str = "trusted-linux-local-process-loss-v1";
pub const STORE_MAPPING: &str = "qualification-relative-store-v1";
pub const ROOT_FILE: &str = "ROOT.json";
pub const OWNER_FILE: &str = "OWNER.json";
pub const REGISTRATION_FILE: &str = "REGISTRATION.json";
pub const BEGIN_FILE: &str = "BEGIN.json";
pub const MAX_TASKS: usize = 4096;
pub const MAX_REGISTRATION_BYTES: usize = 2 * 1024 * 1024;
const COMPACT_PROFILE: &str = "balanced-regression-compact-registration-v1";
const COMPACT_CONSTRUCTION_BYTES: usize = 8 * 1024 * 1024;
pub const MAX_BEGIN_BYTES: usize = 1024 * 1024;
pub const MAX_PATH_BYTES: usize = 4096;
pub const MAX_STORE_COMPONENTS: usize = 32;
pub const MAX_OCCURRENCE_ID_BYTES: usize = 128;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OccurrenceError {
    pub code: &'static str,
    pub message: String,
    pub store_accessed: bool,
    pub begin_may_exist: bool,
    invocation_progress: Option<Json>,
    commitment_progress: Option<Json>,
}
impl OccurrenceError {
    fn new(code: &'static str, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
            store_accessed: false,
            begin_may_exist: false,
            invocation_progress: None,
            commitment_progress: None,
        }
    }
    fn store(mut self, begin_may_exist: bool) -> Self {
        self.store_accessed = true;
        self.begin_may_exist = begin_may_exist;
        self
    }
    pub fn to_json(&self) -> String {
        let mut fields = vec![
            (
                "schema",
                Json::string("SimLang-Native-OccurrenceDiagnostic-v1"),
            ),
            ("status", Json::string("Refused")),
            ("stage", Json::string("occurrence_begin")),
            ("code", Json::string(self.code)),
            ("message", Json::string(&self.message)),
            ("store_accessed", Json::Bool(self.store_accessed)),
            ("begin_may_exist", Json::Bool(self.begin_may_exist)),
            ("runtime_ready", Json::Bool(false)),
            ("dispatch_authorized", Json::Bool(false)),
            (
                "scientific_admission",
                self.commitment_progress
                    .as_ref()
                    .and_then(|p| p.get("scientific_admission"))
                    .cloned()
                    .unwrap_or(Json::Bool(false)),
            ),
            ("scientific_units_committed", Json::number(0)),
            (
                "primitive_words_consumed",
                self.invocation_progress
                    .as_ref()
                    .and_then(|p| p.get("primitive_words_consumed"))
                    .cloned()
                    .unwrap_or_else(|| Json::number(0)),
            ),
        ];
        if let Some(progress) = &self.invocation_progress {
            fields.push(("invocation_progress", progress.clone()));
        }
        if let Some(progress) = &self.commitment_progress {
            fields.push(("commitment_progress", progress.clone()));
            fields.push(("current_access_authorized", Json::Bool(false)));
            for key in [
                "scientific_admissions",
                "scientific_commits",
                "committed_task_versions",
                "attempt_unresolved",
            ] {
                fields.push((key, progress.get(key).cloned().unwrap_or(Json::Null)));
            }
        }
        Json::object(fields).render()
    }
}
impl std::fmt::Display for OccurrenceError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}
impl std::error::Error for OccurrenceError {}
type Result<T> = std::result::Result<T, OccurrenceError>;
fn need(ok: bool, code: &'static str, message: &str) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(OccurrenceError::new(code, message))
    }
}
fn io_error(error: std::io::Error) -> OccurrenceError {
    OccurrenceError::new("OCCURRENCE_STORE_IO", error.to_string())
}
fn field<'a>(value: &'a Json, name: &str) -> Result<&'a Json> {
    value.get(name).ok_or_else(|| {
        OccurrenceError::new(
            "OCCURRENCE_SOURCE_BINDING",
            format!("missing checked field {name}"),
        )
    })
}
fn text<'a>(value: &'a Json, name: &str) -> Result<&'a str> {
    field(value, name)?.as_str().ok_or_else(|| {
        OccurrenceError::new(
            "OCCURRENCE_SOURCE_BINDING",
            format!("expected checked text {name}"),
        )
    })
}
fn list<'a>(value: &'a Json, name: &str) -> Result<&'a [Json]> {
    field(value, name)?.as_array().ok_or_else(|| {
        OccurrenceError::new(
            "OCCURRENCE_SOURCE_BINDING",
            format!("expected checked list {name}"),
        )
    })
}
fn number(value: &Json, name: &str) -> Result<usize> {
    field(value, name)?.as_number().ok_or_else(|| {
        OccurrenceError::new(
            "OCCURRENCE_SOURCE_BINDING",
            format!("expected checked count {name}"),
        )
    })
}
fn canonical(value: &Json) -> CanonicalValue {
    match value {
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
fn identify(domain: &str, descriptor: &Json) -> Result<String> {
    identity::identify(domain, &canonical(descriptor))
        .map(|v| v.sha256)
        .map_err(|e| OccurrenceError::new(e.code, e.message))
}
fn envelope(domain: &str, descriptor: Json) -> Result<Json> {
    Ok(Json::object(vec![
        ("identity", Json::string(identify(domain, &descriptor)?)),
        ("descriptor", descriptor),
    ]))
}
fn key(role: &str, parts: &[&str]) -> String {
    std::iter::once(role)
        .chain(parts.iter().copied())
        .map(|s| format!("{}:{s}", s.len()))
        .collect::<Vec<_>>()
        .join("|")
}
fn bounded_json(value: &Json, limit: usize) -> Result<String> {
    let bytes = value.render();
    need(
        bytes.len() <= limit,
        "OCCURRENCE_RESOURCE_LIMIT",
        "occurrence evidence exceeds its byte limit",
    )?;
    Ok(bytes)
}
fn validate_store_request(value: &str) -> Result<()> {
    need(
        !value.is_empty() && value.len() <= MAX_PATH_BYTES && !value.contains('\0'),
        "OCCURRENCE_STORE_PATH",
        "store request must be bounded nonempty relative text",
    )?;
    need(
        !Path::new(value).is_absolute()
            && value.split('/').count() <= MAX_STORE_COMPONENTS
            && value
                .split('/')
                .all(|p| !p.is_empty() && p != "." && p != ".." && p != ROOT_FILE)
            && Path::new(value)
                .components()
                .all(|p| matches!(p, Component::Normal(_))),
        "OCCURRENCE_STORE_PATH",
        "only exact relative normal components are supported; ROOT.json is reserved",
    )
}

/// Operational identifiers do not themselves confer authority. These options
/// select the single qualified fresh-occurrence profile, checked on preparation.
#[derive(Debug, Clone)]
pub struct OccurrenceOptions {
    pub occurrence_id: String,
    pub backend: String,
    pub workers: u32,
    pub epoch: u64,
    pub generation: u64,
}
impl OccurrenceOptions {
    pub fn new(occurrence_id: &str) -> Self {
        Self {
            occurrence_id: occurrence_id.to_owned(),
            backend: "serial".to_owned(),
            workers: 1,
            epoch: 1,
            generation: 1,
        }
    }
    fn validate(&self) -> Result<()> {
        need(
            cfg!(all(target_os = "linux", target_arch = "x86_64")),
            "OCCURRENCE_PLATFORM",
            "this store profile is qualified only on Linux x86_64",
        )?;
        need(
            !self.occurrence_id.is_empty()
                && self.occurrence_id.len() <= MAX_OCCURRENCE_ID_BYTES
                && !self.occurrence_id.contains('\0'),
            "OCCURRENCE_OPTIONS",
            "occurrence label is empty or outside the bounded identity profile",
        )?;
        need(
            self.backend == "serial"
                && self.workers == 1
                && self.epoch == 1
                && self.generation == 1,
            "OCCURRENCE_OPTIONS",
            "only serial, one worker, initial epoch and initial generation are qualified",
        )
    }
}

#[derive(Debug)]
pub struct RegisteredTask {
    identity: String,
    logical_node: String,
    operation: String,
    scenario: String,
    replicate: u32,
    eligible: bool,
    evidence: Json,
}
impl RegisteredTask {
    pub(crate) fn evidence(&self) -> &Json {
        &self.evidence
    }
    pub fn identity(&self) -> &str {
        &self.identity
    }
    pub fn logical_node(&self) -> &str {
        &self.logical_node
    }
    pub fn operation(&self) -> &str {
        &self.operation
    }
    pub fn scenario(&self) -> &str {
        &self.scenario
    }
    pub fn replicate(&self) -> u32 {
        self.replicate
    }
    pub fn begin_eligible(&self) -> bool {
        self.eligible
    }
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
}

/// Opaque preparation. It cannot be deserialized and confers no filesystem or
/// invocation authority until fresh store registration succeeds.
#[derive(Debug)]
pub struct PreparedOccurrence {
    options: OccurrenceOptions,
    source_store: String,
    identity: String,
    evidence: Json,
    tasks: Vec<RegisteredTask>,
    registry: rng::Registry,
    document: VerifiedDocument,
}
impl PreparedOccurrence {
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
    pub fn tasks(&self) -> &[RegisteredTask] {
        &self.tasks
    }
    pub fn identity(&self) -> &str {
        &self.identity
    }
    pub(crate) fn document(&self) -> &VerifiedDocument {
        &self.document
    }
    pub(crate) fn evidence(&self) -> &Json {
        &self.evidence
    }
    pub(crate) fn task_evidence(&self, id: &str) -> Option<Json> {
        self.tasks
            .iter()
            .find(|t| t.identity == id)
            .map(|t| t.evidence.clone())
    }
    pub fn source_store(&self) -> &str {
        &self.source_store
    }

    /// Creates the exact relative source store under an explicit fresh empty
    /// private root, atomically reserved for one occurrence before child writes.
    /// The caller selects the qualification root and the declared trusted-local
    /// process-loss profile; this is not a production store or resume API.
    pub fn create_under_root(self, root: &Path) -> Result<OccurrenceStore> {
        create_store(self, root)
    }
}

fn scenario_nodes(scenario: &Json) -> Result<BTreeSet<String>> {
    let sid = text(scenario, "identity")?;
    let mut ids = BTreeSet::new();
    for factor in list(scenario, "factors")? {
        ids.insert(key("factor", &[sid, text(factor, "name")?]));
    }
    let generator = field(scenario, "generator")?;
    let draw = key("draw", &[sid, text(generator, "name")?]);
    need(
        text(generator, "producer")? == draw,
        "OCCURRENCE_SOURCE_BINDING",
        "generator producer differs from the source-derived node",
    )?;
    ids.insert(draw);
    for observation in list(scenario, "observed")? {
        ids.insert(text(observation, "projection")?.to_owned());
    }
    if let Some(shared) = scenario.get("shared_operations") {
        for port in shared.as_array().ok_or_else(|| {
            OccurrenceError::new(
                "OCCURRENCE_SOURCE_BINDING",
                "invalid shared operation roster",
            )
        })? {
            let scope = key("operation", &[sid, text(port, "operation")?]);
            let producer = key("shared_output", &[&scope, text(port, "name")?]);
            need(
                text(port, "producer")? == producer && ids.insert(producer),
                "OCCURRENCE_SOURCE_BINDING",
                "shared port producer differs from the unique source-derived node",
            )?;
        }
    }
    for target in list(scenario, "targets")? {
        ids.insert(key("target", &[sid, text(target, "name")?]));
    }
    for method in list(scenario, "methods")? {
        let owner = text(method, "owner")?;
        need(
            owner == key("method", &[sid, text(method, "name")?]),
            "OCCURRENCE_SOURCE_BINDING",
            "method owner differs from source scope",
        )?;
        for input in list(method, "inputs")? {
            ids.insert(key("input", &[owner, text(input, "name")?]));
            if text(field(input, "source")?, "form")? == "literal" {
                ids.insert(key("literal", &[owner, text(input, "name")?]));
            }
        }
        for local in list(method, "locals")? {
            ids.insert(key("local", &[owner, text(local, "name")?]));
        }
        for port in list(method, "ports")? {
            ids.insert(key("output", &[owner, text(port, "name")?]));
        }
    }
    for evaluation in list(scenario, "evaluations")? {
        ids.insert(key("evaluation", &[sid, text(evaluation, "name")?]));
    }
    Ok(ids)
}
fn declaration_witnesses(
    document: &VerifiedDocument,
    scenario: &Json,
    replicate: u32,
    task_id: &str,
    node: &Json,
    nodes: &BTreeMap<String, &Json>,
    grants: &BTreeMap<String, &Json>,
) -> Result<Vec<Json>> {
    let sid = text(scenario, "identity")?;
    let factors = list(scenario, "factors")?;
    let mut witnesses = Vec::new();
    for input in list(node, "inputs")? {
        let producer = text(input, "producer")?;
        let source = nodes.get(producer).ok_or_else(|| {
            OccurrenceError::new("OCCURRENCE_DECLARATION_INPUT", "missing declaration source")
        })?;
        need(
            text(source, "operation")? == "design_literal" && list(source, "inputs")?.is_empty(),
            "OCCURRENCE_DECLARATION_INPUT",
            "generator input requires an exact dependency-free declaration source",
        )?;
        let factor = factors
            .iter()
            .find(|f| {
                f.get("name")
                    .and_then(Json::as_str)
                    .is_some_and(|name| key("factor", &[sid, name]) == producer)
            })
            .ok_or_else(|| {
                OccurrenceError::new(
                    "OCCURRENCE_DECLARATION_INPUT",
                    "producer is not a factor of the exact scenario",
                )
            })?;
        let outputs = list(source, "outputs")?;
        need(
            outputs.len() == 1
                && text(&outputs[0], "name")? == text(input, "port")?
                && field(&outputs[0], "type")? == field(input, "type")?,
            "OCCURRENCE_DECLARATION_INPUT",
            "declaration port or type differs",
        )?;
        match field(factor, "value")? {
            Json::String(value) => {
                Exact::parse(value).map_err(|e| OccurrenceError::new(e.code, e.message))?;
            }
            Json::Bool(_) => {}
            _ => {
                return Err(OccurrenceError::new(
                    "OCCURRENCE_DECLARATION_INPUT",
                    "declaration requires an exact scalar or Boolean witness",
                ));
            }
        }
        let grant = grants.get(text(input, "grant")?).ok_or_else(|| {
            OccurrenceError::new("OCCURRENCE_DECLARATION_GRANT", "matched grant missing")
        })?;
        need(
            text(grant, "producer")? == producer
                && text(grant, "port")? == text(input, "port")?
                && text(grant, "consumer")? == text(node, "id")?
                && text(grant, "kind")? == "internal"
                && text(input, "required_grant")? == "internal",
            "OCCURRENCE_DECLARATION_GRANT",
            "grant does not match the exact input edge and purpose",
        )?;
        witnesses.push(envelope(
            "simlang/occurrence/declaration-input/v1",
            Json::object(vec![
                (
                    "schema",
                    Json::string("SimLang-Occurrence-DeclarationInput-v1"),
                ),
                ("source", Json::string(document.source_identity())),
                (
                    "scientific_plan",
                    Json::string(document.plan().scientific_identity()),
                ),
                ("scenario", Json::string(sid)),
                ("replicate", Json::number(replicate as usize)),
                ("consumer_task", Json::string(task_id)),
                ("edge", input.clone()),
                ("producer_node", (*source).clone()),
                ("factor", factor.clone()),
                ("exact_value", field(factor, "value")?.clone()),
                ("grant", (*grant).clone()),
                ("purpose", Json::string("generator_internal_parameter")),
                ("origin", Json::string("verified_source_declaration")),
                ("scientific_result_admission", Json::Bool(false)),
                ("public_release_authorized", Json::Bool(false)),
            ]),
        )?);
    }
    Ok(witnesses)
}

/// Complete bounded registration preflight. This creates allocation/cursor
/// descriptors but consumes zero primitive words and invokes no scientific task.
pub fn prepare_occurrence(
    document: &VerifiedDocument,
    options: OccurrenceOptions,
) -> Result<PreparedOccurrence> {
    options.validate()?;
    prepare_checked_occurrence(document, options)
}

fn prepare_checked_occurrence(
    document: &VerifiedDocument,
    options: OccurrenceOptions,
) -> Result<PreparedOccurrence> {
    realization::preflight_candidate_profile(document)
        .map_err(|e| OccurrenceError::new(e.code, e.message))?;
    let request = field(document.execution_descriptor(), "request")?;
    need(
        text(request, "backend")? == "serial",
        "OCCURRENCE_OPTIONS",
        "source backend is not the qualified serial backend",
    )?;
    let source_store = text(request, "store")?.to_owned();
    validate_store_request(&source_store)?;
    let inference_compact = crate::ordered_rows::compact_inference_roster(document);
    let compact = crate::ordered_rows::complete_roster(document) || inference_compact;
    let checked_json = document.to_json();
    let construction_limit = if compact {
        COMPACT_CONSTRUCTION_BYTES
    } else {
        MAX_REGISTRATION_BYTES
    };
    let checked_limit = if inference_compact {
        construction_limit - 65536
    } else {
        construction_limit / 2
    };
    need(
        checked_json.len() < checked_limit,
        "OCCURRENCE_RESOURCE_LIMIT",
        "checked source exceeds the registration envelope",
    )?;
    let checked_bytes = checked_json.len();
    let checked_document = if compact {
        let digest = identity::sha256_hex(checked_json.as_bytes());
        drop(checked_json);
        ("checked_document_sha256", Json::string(digest))
    } else {
        ("checked_document_json", Json::string(checked_json))
    };
    let descriptor = field(document.scientific_descriptor(), "descriptor")?;
    let replication = field(descriptor, "replication")?;
    let exact_count = |name| -> Result<u64> {
        Exact::parse(text(replication, name)?)
            .map_err(|e| OccurrenceError::new(e.code, e.message))?
            .to_u64()
            .ok_or_else(|| {
                OccurrenceError::new(
                    "OCCURRENCE_SOURCE_BINDING",
                    "bounded exact integer required",
                )
            })
    };
    let replicates = exact_count("replicates")? as u32;
    let seed = exact_count("seed")? as u32;
    let namespace = text(descriptor, "namespace")?;
    let mut scenarios: Vec<_> = list(descriptor, "scenarios")?.iter().collect();
    scenarios.sort_by_key(|s| s.get("identity").and_then(Json::as_str));
    let nodes = list(field(descriptor, "graph")?, "nodes")?
        .iter()
        .map(|n| Ok((text(n, "id")?.to_owned(), n)))
        .collect::<Result<BTreeMap<_, _>>>()?;
    let grants = list(field(descriptor, "graph")?, "grants")?
        .iter()
        .map(|g| Ok((text(g, "id")?.to_owned(), g)))
        .collect::<Result<BTreeMap<_, _>>>()?;
    need(
        nodes
            .len()
            .checked_mul(replicates as usize)
            .is_some_and(|n| n <= MAX_TASKS),
        "OCCURRENCE_RESOURCE_LIMIT",
        "complete task roster exceeds 4096; no subset is selected",
    )?;
    let mut covered = BTreeSet::new();
    let mut scoped = Vec::new();
    let mut requests = Vec::new();
    for scenario in &scenarios {
        let ids = scenario_nodes(scenario)?;
        for id in &ids {
            need(
                nodes.contains_key(id) && covered.insert(id.clone()),
                "OCCURRENCE_SOURCE_BINDING",
                "task scope is missing, duplicated or ambiguous",
            )?;
        }
        scoped.push(ids);
        let generator = field(scenario, "generator")?;
        let component = key(
            "local",
            &[text(generator, "producer")?, text(generator, "name")?],
        );
        let (contract, words) = if let Some(law) = crate::ordered_rows::RowLaw::decode(generator) {
            (
                crate::ordered_rows::EFFECT,
                law.words_per_row() * number(generator, "count")?,
            )
        } else if let Some(law) = crate::probability::ScalarLaw::decode(generator) {
            (
                law.contract(),
                law.words_per_observation() * number(generator, "count")?,
            )
        } else {
            (
                "normal-cosine-two-word-candidate-v1",
                2 * number(generator, "count")?,
            )
        };
        for replicate in 1..=replicates {
            let address = rng::Address::new(
                namespace,
                text(scenario, "name")?,
                replicate,
                "data",
                &component,
                vec![],
            )
            .map_err(|e| OccurrenceError::new(e.code, e.message))?;
            requests.push(
                rng::Request::new(address, contract, words as u32)
                    .map_err(|e| OccurrenceError::new(e.code, e.message))?,
            );
        }
    }
    need(
        covered.len() == nodes.len(),
        "OCCURRENCE_SOURCE_BINDING",
        "complete graph contains an unbound task template",
    )?;
    let registry = rng::Registry::new(
        rng::Config::new(namespace, seed, requests.len() as u32)
            .map_err(|e| OccurrenceError::new(e.code, e.message))?,
    )
    .and_then(|r| r.register(&requests))
    .map_err(|e| OccurrenceError::new(e.code, e.message))?
    .registry;
    let mut tasks = Vec::new();
    // In the inference profile, the separately bounded checked rendering is
    // released after hashing and before any per-task evidence is constructed.
    // Legacy profiles keep their original aggregate accounting.
    let retained_checked_bytes = if inference_compact {
        checked_document.1.render().len()
    } else {
        checked_bytes
    };
    let mut serialized_budget = retained_checked_bytes + 32768;
    for (scenario_index, scenario) in scenarios.iter().enumerate() {
        let generator = field(scenario, "generator")?;
        for replicate in 1..=replicates {
            let slot = scenario_index * replicates as usize + (replicate - 1) as usize;
            let request = &requests[slot];
            let cursor = rng::open(&registry, &request.address, &request.contract)
                .map_err(|e| OccurrenceError::new(e.code, e.message))?;
            let effect = envelope(
                "simlang/occurrence/effect-assignment/v1",
                Json::object(vec![
                    (
                        "schema",
                        Json::string("SimLang-Occurrence-EffectAssignment-v1"),
                    ),
                    ("namespace", Json::string(namespace)),
                    ("seed", Json::number(seed as usize)),
                    ("capacity", Json::number(registry.config.capacity as usize)),
                    (
                        "scientific_plan",
                        Json::string(document.plan().scientific_identity()),
                    ),
                    ("scenario", Json::string(text(scenario, "identity")?)),
                    ("scenario_name", Json::string(text(scenario, "name")?)),
                    ("replicate", Json::number(replicate as usize)),
                    ("role", Json::string("data")),
                    ("component", Json::string(&request.address.component)),
                    ("path", Json::Array(vec![])),
                    (
                        "address_token",
                        Json::string(
                            request
                                .address
                                .token()
                                .map_err(|e| OccurrenceError::new(e.code, e.message))?,
                        ),
                    ),
                    ("slot", Json::number(slot)),
                    ("budget", Json::number(request.budget as usize)),
                    ("contract", Json::string(&request.contract)),
                    ("allocator", Json::string(rng::REFERENCE_ALLOCATOR)),
                    ("backend", Json::string(rng::REFERENCE_BACKEND)),
                    ("cursor_used", Json::number(0)),
                    (
                        "cursor_start",
                        Json::Array(
                            cursor
                                .state
                                .words
                                .iter()
                                .map(|v| Json::number(*v as usize))
                                .collect(),
                        ),
                    ),
                    ("primitive_words_consumed", Json::number(0)),
                    ("production_cursor_ownership", Json::Bool(false)),
                ]),
            )?;
            for id in &scoped[scenario_index] {
                let node = nodes[id];
                let operation = text(node, "operation")?;
                let task_descriptor = Json::object(vec![
                    ("schema", Json::string("SimLang-Occurrence-Task-v1")),
                    (
                        "scientific_plan",
                        Json::string(document.plan().scientific_identity()),
                    ),
                    ("scenario", Json::string(text(scenario, "identity")?)),
                    ("replicate", Json::number(replicate as usize)),
                    ("logical_node", Json::string(id)),
                    ("revision", field(node, "revision")?.clone()),
                    ("operation", Json::string(operation)),
                    ("node", node.clone()),
                ]);
                let task_id = identify("simlang/occurrence/task/v1", &task_descriptor)?;
                let eligible = id == text(generator, "producer")?
                    && (matches!(operation, "Normal.sample" | crate::ordered_rows::OPERATION)
                        || crate::probability::ScalarLaw::decode(generator)
                            .is_some_and(|law| law.family.operation() == operation));
                let witnesses = if eligible {
                    declaration_witnesses(
                        document, scenario, replicate, &task_id, node, &nodes, &grants,
                    )?
                } else {
                    vec![]
                };
                let evidence = Json::object(vec![
                    ("identity", Json::string(&task_id)),
                    ("descriptor", task_descriptor),
                    ("begin_eligible", Json::Bool(eligible)),
                    (
                        "readiness",
                        Json::string(if eligible {
                            "ExactDeclarationInputsMatched"
                        } else {
                            "OutsideInitialGeneratorBeginScope"
                        }),
                    ),
                    ("input_witnesses", Json::Array(witnesses)),
                    (
                        "generator_parameters",
                        if eligible {
                            generator.clone()
                        } else {
                            Json::Null
                        },
                    ),
                    ("effect", if eligible { effect.clone() } else { Json::Null }),
                    ("runtime_ready", Json::Bool(false)),
                    ("dispatch_authorized", Json::Bool(false)),
                ]);
                let evidence_bytes = evidence.render().len();
                if eligible {
                    need(
                        evidence_bytes
                            .checked_add(16_384)
                            .is_some_and(|n| n <= MAX_BEGIN_BYTES),
                        "OCCURRENCE_RESOURCE_LIMIT",
                        "a complete generator BEGIN exceeds its pre-store serialization envelope",
                    )?;
                }
                serialized_budget =
                    serialized_budget
                        .checked_add(evidence_bytes)
                        .ok_or_else(|| {
                            OccurrenceError::new(
                                "OCCURRENCE_RESOURCE_LIMIT",
                                "registration byte accounting overflow",
                            )
                        })?;
                need(
                    serialized_budget <= construction_limit - 32768,
                    "OCCURRENCE_RESOURCE_LIMIT",
                    "complete registration evidence exceeds the byte envelope",
                )?;
                tasks.push(RegisteredTask {
                    identity: task_id,
                    logical_node: id.clone(),
                    operation: operation.to_owned(),
                    scenario: text(scenario, "identity")?.to_owned(),
                    replicate,
                    eligible,
                    evidence,
                });
            }
        }
    }
    let preparation = Json::object(vec![
        ("schema", Json::string("SimLang-Occurrence-Preparation-v1")),
        (
            "profile",
            Json::string(if compact { COMPACT_PROFILE } else { PROFILE_ID }),
        ),
        ("occurrence_label", Json::string(&options.occurrence_id)),
        ("epoch", Json::number(1)),
        ("generation", Json::number(1)),
        ("source", Json::string(document.source_identity())),
        (
            "scientific_plan",
            Json::string(document.plan().scientific_identity()),
        ),
        (
            "execution_request",
            Json::string(document.execution_request_identity()),
        ),
        (
            "report_request",
            Json::string(document.report_request_identity()),
        ),
        (
            "source_inspection_binding",
            Json::string(document.binding_identity()),
        ),
        (
            "source_inspection_binding_verified_for_runtime",
            Json::Bool(false),
        ),
        ("backend", Json::string(&options.backend)),
        ("workers", Json::number(1)),
        ("source_store_request", Json::string(&source_store)),
        ("store_mapping", Json::string(STORE_MAPPING)),
        ("store_profile", Json::string(STORE_PROFILE)),
        ("engine_version", Json::string(VERSION)),
        ("engine_build", Json::string(BUILD_COMMIT)),
        ("reference_commit", Json::string(REFERENCE_COMMIT)),
        ("book_commit", Json::string(BOOK_COMMIT)),
        ("numerical_profile", Json::string(realization::PROFILE_ID)),
        (
            "conversion_profile",
            Json::string(realization::CONVERSION_PROFILE),
        ),
        checked_document,
        ("unit_count", Json::number(requests.len())),
        ("registered_assignment_count", Json::number(requests.len())),
        ("task_count", Json::number(tasks.len())),
        (
            "tasks",
            Json::Array(
                tasks
                    .iter()
                    .map(|task| {
                        if compact {
                            // Exact recovery re-derives every task from the same source,
                            // graph and allocations, and compares these ordered digests.
                            Json::object(vec![
                                ("identity", Json::string(&task.identity)),
                                (
                                    "evidence_sha256",
                                    Json::string(identity::sha256_hex(
                                        task.evidence.render().as_bytes(),
                                    )),
                                ),
                            ])
                        } else {
                            task.evidence.clone()
                        }
                    })
                    .collect(),
            ),
        ),
        ("primitive_words_consumed", Json::number(0)),
        ("numeric_candidates", Json::number(0)),
        ("store_accessed", Json::Bool(false)),
        ("runtime_ready", Json::Bool(false)),
        ("dispatch_authorized", Json::Bool(false)),
        ("scientific_admission", Json::Bool(false)),
        ("scientific_units_committed", Json::number(0)),
    ]);
    bounded_json(&preparation, MAX_REGISTRATION_BYTES - 65536)?;
    let identity = identify("simlang/occurrence/preparation/v1", &preparation)?;
    let evidence = Json::object(vec![
        ("identity", Json::string(&identity)),
        ("descriptor", preparation),
    ]);
    Ok(PreparedOccurrence {
        options,
        source_store,
        identity,
        evidence,
        tasks,
        registry,
        document: document.clone(),
    })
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
    fn json(self) -> Json {
        Json::object(vec![
            ("device", Json::string(self.device.to_string())),
            ("inode", Json::string(self.inode.to_string())),
        ])
    }
}
#[derive(Debug)]
struct Directory {
    path: PathBuf,
    file: File,
    stamp: Stamp,
}
fn checked_directory(path: &Path, private: bool) -> Result<Directory> {
    let meta = fs::symlink_metadata(path).map_err(io_error)?;
    need(
        meta.is_dir()
            && !meta.file_type().is_symlink()
            && (!private || meta.mode() & 0o777 == 0o700),
        "OCCURRENCE_STORE_DIRECTORY",
        "a regular private directory with mode 0700 is required",
    )?;
    let file = File::open(path).map_err(io_error)?;
    let opened = file.metadata().map_err(io_error)?;
    need(
        meta.dev() == opened.dev() && meta.ino() == opened.ino(),
        "OCCURRENCE_STORE_INTEGRITY",
        "directory changed while opening",
    )?;
    Ok(Directory {
        path: path.to_owned(),
        file,
        stamp: Stamp::from(&opened),
    })
}
impl Directory {
    fn verify(&self) -> Result<()> {
        let meta = fs::symlink_metadata(&self.path).map_err(io_error)?;
        let held = self.file.metadata().map_err(io_error)?;
        need(
            meta.is_dir()
                && !meta.file_type().is_symlink()
                && meta.mode() & 0o777 == 0o700
                && meta.dev() == self.stamp.device
                && meta.ino() == self.stamp.inode
                && held.dev() == self.stamp.device
                && held.ino() == self.stamp.inode,
            "OCCURRENCE_STORE_INTEGRITY",
            "private directory identity or permissions changed",
        )
    }
    fn sync(&self) -> Result<()> {
        self.file.sync_all().map_err(io_error)
    }
}
#[derive(Debug)]
pub(crate) struct Record {
    pub(crate) name: String,
    pub(crate) bytes: String,
    stamp: Stamp,
    // Retaining the original open object prevents inode reuse after unlink.
    // ROOT/OWNER also retain their original ownership locks through this File.
    pub(crate) file: File,
}
impl Record {
    fn verify_held(&self) -> Result<()> {
        let held = self.file.metadata().map_err(io_error)?;
        check_regular(&held)?;
        need(
            Stamp::from(&held) == self.stamp,
            "OCCURRENCE_STORE_INTEGRITY",
            "held record identity, length, links or permissions changed",
        )
    }
}
fn check_regular(meta: &Metadata) -> Result<()> {
    need(
        meta.is_file()
            && !meta.file_type().is_symlink()
            && meta.nlink() == 1
            && meta.mode() & 0o777 == 0o600,
        "OCCURRENCE_STORE_INTEGRITY",
        "record must be a single-link regular file with mode 0600",
    )
}
fn create_file(path: &Path) -> Result<File> {
    OpenOptions::new()
        .read(true)
        .write(true)
        .create_new(true)
        .mode(0o600)
        .open(path)
        .map_err(io_error)
}
fn write_record(directory: &Directory, name: &str, bytes: String) -> Result<Record> {
    let path = directory.path.join(name);
    let mut file = create_file(&path)?;
    file.write_all(bytes.as_bytes()).map_err(io_error)?;
    file.sync_all().map_err(io_error)?;
    directory.sync()?;
    let meta = file.metadata().map_err(io_error)?;
    check_regular(&meta)?;
    let record = Record {
        name: name.to_owned(),
        bytes,
        stamp: Stamp::from(&meta),
        file,
    };
    check_record(directory, &record)?;
    Ok(record)
}
fn check_record(directory: &Directory, record: &Record) -> Result<()> {
    record.verify_held()?;
    let path = directory.path.join(&record.name);
    let before = fs::symlink_metadata(&path).map_err(io_error)?;
    check_regular(&before)?;
    need(
        Stamp::from(&before) == record.stamp
            && before.len() <= crate::consumers::MAX_RECORD_BYTES as u64,
        "OCCURRENCE_STORE_INTEGRITY",
        "record inode, length or bound changed",
    )?;
    let mut file = File::open(&path).map_err(io_error)?;
    let opened = file.metadata().map_err(io_error)?;
    check_regular(&opened)?;
    need(
        Stamp::from(&opened) == record.stamp,
        "OCCURRENCE_STORE_INTEGRITY",
        "record changed while opening",
    )?;
    let mut actual = Vec::new();
    Read::by_ref(&mut file)
        .take(record.stamp.bytes + 1)
        .read_to_end(&mut actual)
        .map_err(io_error)?;
    need(
        actual == record.bytes.as_bytes(),
        "OCCURRENCE_STORE_INTEGRITY",
        "record bytes differ from live trusted registration",
    )?;
    let after = file.metadata().map_err(io_error)?;
    let published_after = fs::symlink_metadata(&path).map_err(io_error)?;
    check_regular(&after)?;
    check_regular(&published_after)?;
    record.verify_held()?;
    need(
        Stamp::from(&after) == record.stamp && Stamp::from(&published_after) == record.stamp,
        "OCCURRENCE_STORE_INTEGRITY",
        "record changed during bounded inspection",
    )
}

fn check_inventory(directory: &Directory, expected: &BTreeSet<String>) -> Result<()> {
    let mut actual = BTreeSet::new();
    for entry in fs::read_dir(&directory.path).map_err(io_error)? {
        need(
            actual.len() <= expected.len(),
            "OCCURRENCE_STORE_INTEGRITY",
            "directory inventory exceeds the declared bounded role",
        )?;
        let entry = entry.map_err(io_error)?;
        let name = entry.file_name().into_string().map_err(|_| {
            OccurrenceError::new("OCCURRENCE_STORE_INTEGRITY", "nontext directory entry")
        })?;
        actual.insert(name);
    }
    need(
        actual == *expected,
        "OCCURRENCE_STORE_INTEGRITY",
        "directory inventory differs from its reserved occurrence role",
    )
}

/// Presence is sufficient to refuse an ancestor reservation. No external
/// marker is parsed or imported as authority, and stale markers are not cleared.
fn check_ancestor_roles(root: &Path, allow_current_root: bool) -> Result<()> {
    let mut ancestor = PathBuf::new();
    for part in root.components() {
        ancestor.push(part);
        if allow_current_root && ancestor.as_os_str() == root.as_os_str() {
            continue;
        }
        match fs::symlink_metadata(ancestor.join(ROOT_FILE)) {
            Ok(_) => {
                return Err(OccurrenceError::new(
                    "OCCURRENCE_ROOT_OVERLAP",
                    "qualification root overlaps an existing or partial occurrence reservation",
                ));
            }
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => return Err(io_error(error)),
        }
    }
    Ok(())
}

fn container_entries(directories: &[Directory], index: usize) -> BTreeSet<String> {
    let next = directories[index + 1]
        .path
        .file_name()
        .expect("source store components were validated")
        .to_str()
        .expect("source store is UTF-8")
        .to_owned();
    if index == 0 {
        BTreeSet::from([ROOT_FILE.to_owned(), next])
    } else {
        BTreeSet::from([next])
    }
}

fn container_item(
    index: usize,
    component: Option<&str>,
    stamp: Stamp,
    entries: &BTreeSet<String>,
) -> Json {
    Json::object(vec![
        ("ordinal", Json::number(index)),
        (
            "relative_component",
            component.map_or(Json::Null, Json::string),
        ),
        ("identity", stamp.json()),
        (
            "role",
            Json::string(if index == 0 {
                "qualification_root"
            } else {
                "source_store_container"
            }),
        ),
        (
            "entries",
            Json::Array(entries.iter().map(Json::string).collect()),
        ),
    ])
}

fn container_evidence(directories: &[Directory]) -> Json {
    Json::Array(
        (0..directories.len() - 1)
            .map(|index| {
                container_item(
                    index,
                    if index == 0 {
                        None
                    } else {
                        Some(
                            directories[index]
                                .path
                                .file_name()
                                .expect("validated component")
                                .to_str()
                                .expect("UTF-8 component"),
                        )
                    },
                    directories[index].stamp,
                    &container_entries(directories, index),
                )
            })
            .collect(),
    )
}

fn bounded_container_template(source_store: &str, root_stamp: Stamp, maximum_stamp: Stamp) -> Json {
    let components: Vec<_> = source_store.split('/').collect();
    Json::Array(
        (0..components.len())
            .map(|index| {
                let entries = if index == 0 {
                    BTreeSet::from([ROOT_FILE.to_owned(), components[index].to_owned()])
                } else {
                    BTreeSet::from([components[index].to_owned()])
                };
                container_item(
                    index,
                    if index == 0 {
                        None
                    } else {
                        Some(components[index - 1])
                    },
                    if index == 0 {
                        root_stamp
                    } else {
                        maximum_stamp
                    },
                    &entries,
                )
            })
            .collect(),
    )
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum State {
    Registered,
    Open,
    Committed,
    Poisoned,
}

/// Exclusive writer. Dropping it closes the locks but never deletes records.
/// Only the fresh constructor currently grants dispatch authority.
#[derive(Debug)]
pub struct OccurrenceStore {
    prepared: PreparedOccurrence,
    directories: Vec<Directory>,
    root_record: Record,
    root_identity: String,
    owner: Record,
    registration: Record,
    registration_id: String,
    begin: Option<Record>,
    state: Cell<State>,
    pub(crate) invocation_progress: invocation::Progress,
    pub(crate) commitment: commitment::State,
    pub(crate) consumers: crate::consumers::State,
    serial_context: Option<SerialFrameContext>,
    serial_frames: Vec<ExecutionFrame>,
    serial_records: BTreeMap<String, Record>,
    serial_held: Cell<bool>,
    recovery_source: Option<(PathBuf, Option<String>)>,
}

/// Private scheduling context supplied only by the full-roster coordinator.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct SerialFrameContext {
    pub(crate) prefix: String,
    pub(crate) begin_ordinal: usize,
    pub(crate) generator: String,
    pub(crate) binding: Json,
}
#[derive(Debug)]
struct ExecutionFrame {
    begin: Option<Record>,
    invocation: invocation::Progress,
    commitment: commitment::State,
    consumers: crate::consumers::State,
    context: SerialFrameContext,
}
impl OccurrenceStore {
    /// Only the serial coordinator can advance the private execution cell. No
    /// historical cell is ever installed again, including for exact resolution.
    pub(crate) fn serial_start_frame(
        &mut self,
        context: SerialFrameContext,
        previous_consumers: usize,
    ) -> Result<()> {
        self.checked_live()?;
        if let Some(previous) = self.serial_context.take() {
            if self.state.get() != State::Committed
                || !self.commitment.is_durable()
                || !self.consumers.is_idle()
                || self.consumers.accepted_count() != previous_consumers
            {
                self.serial_context = Some(previous);
                return Err(OccurrenceError::new(
                    "SERIAL_OPEN_ATTEMPT",
                    "the preceding complete producer cell has not resolved",
                ));
            }
            self.serial_frames.push(ExecutionFrame {
                begin: self.begin.take(),
                invocation: std::mem::take(&mut self.invocation_progress),
                commitment: std::mem::take(&mut self.commitment),
                consumers: std::mem::take(&mut self.consumers),
                context: previous,
            });
        } else {
            need(
                self.state.get() == State::Registered && self.begin.is_none(),
                "SERIAL_ALREADY_STARTED",
                "serial binding precedes every BEGIN",
            )?;
        }
        self.commitment = commitment::State::with_prefix(&context.prefix);
        self.serial_context = Some(context);
        self.state.set(State::Registered);
        self.checked_live()
    }
    pub(crate) fn serial_registration_identity(&self) -> &str {
        &self.registration_id
    }
    pub(crate) fn serial_root_identity(&self) -> &str {
        &self.root_identity
    }
    pub(crate) fn serial_current_resolved(&self, consumers: usize) -> bool {
        self.state.get() == State::Committed
            && self.commitment.is_durable()
            && self.consumers.is_idle()
            && self.consumers.accepted_count() == consumers
    }
    pub(crate) fn has_recovered_owner(&self) -> bool {
        self.recovery_source.is_some()
    }

    pub(crate) fn serial_check(&self) -> Result<()> {
        self.checked_live()?;
        if let Some((source, study)) = &self.recovery_source {
            self.verify_recovery_source(source, study.as_deref())?;
        }
        Ok(())
    }

    fn verify_recovery_source(&self, source: &Path, study: Option<&str>) -> Result<()> {
        let document = checked_recovery_source(source, study)?;
        need(
            document.binding_identity() == self.prepared.document.binding_identity(),
            "RECOVERY_SOURCE",
            "the current source differs from the original checked binding",
        )
    }

    pub(crate) fn activate_unstarted_recovery(
        &mut self,
        source: &Path,
        study: Option<&str>,
        original_tip: &str,
    ) -> Result<(usize, RecoveryReceipt)> {
        self.verify_recovery_source(source, study)?;
        let transition = RecoveryTransition::new(self, 0, original_tip)?;
        transition.retain(self)?;
        self.checked_live()?;
        let receipt = transition.publish(self, 0, 0)?;
        self.recovery_source = Some((source.to_owned(), study.map(str::to_owned)));
        Ok((
            number(field(&transition.commit, "descriptor")?, "event_ordinal")?,
            receipt,
        ))
    }
    pub(crate) fn serial_hold(&self, reason: &str) {
        self.serial_held.set(true);
        self.state.set(State::Poisoned);
        self.commitment.hold_integrity(reason);
        self.consumers.hold(reason);
        if self.invocation_progress.issued() {
            self.invocation_progress.hold(reason);
        }
        for frame in &self.serial_frames {
            frame.commitment.hold_integrity(reason);
            frame.consumers.hold(reason);
            if frame.invocation.issued() {
                frame.invocation.hold(reason);
            }
        }
    }
    pub(crate) fn serial_history_bytes(&self) -> usize {
        self.root_record.bytes.len()
            + self.owner.bytes.len()
            + self.registration.bytes.len()
            + self.begin.as_ref().map_or(0, |r| r.bytes.len())
            + self.commitment.retained_bytes()
            + self.consumers.retained_bytes()
            + self
                .serial_records
                .values()
                .map(|r| r.bytes.len())
                .sum::<usize>()
            + self
                .serial_frames
                .iter()
                .map(|f| {
                    f.begin.as_ref().map_or(0, |r| r.bytes.len())
                        + f.commitment.retained_bytes()
                        + f.consumers.retained_bytes()
                })
                .sum::<usize>()
    }
    pub(crate) fn serial_recorded_cut(&self, task: &str) -> Option<&Json> {
        if self
            .serial_context
            .as_ref()
            .is_some_and(|c| c.generator == task)
        {
            return self.commitment.recorded_cut();
        }
        if let Some(cut) = self.consumers.recorded_cut(task) {
            return Some(cut);
        }
        for frame in &self.serial_frames {
            if frame.context.generator == task {
                return frame.commitment.recorded_cut();
            }
            if let Some(cut) = frame.consumers.recorded_cut(task) {
                return Some(cut);
            }
        }
        None
    }
    pub(crate) fn evaluation_operand(
        &self,
        task: &str,
    ) -> Result<Option<crate::consumers::EvaluationOperand>> {
        self.checked_live()?;
        if let Some(value) = self.consumers.evaluation_operand(task) {
            return Ok(Some(value));
        }
        for frame in &self.serial_frames {
            if let Some(value) = frame.consumers.evaluation_operand(task) {
                return Ok(Some(value));
            }
        }
        Ok(None)
    }
    pub(crate) fn serial_progress(&self) -> Json {
        let frame_json = |context: &SerialFrameContext,
                          begin: &Option<Record>,
                          invocation: &invocation::Progress,
                          commitment: &commitment::State,
                          consumers: &crate::consumers::State| {
            Json::object(vec![
                ("serial_context", context.binding.clone()),
                ("begin_ordinal", Json::number(context.begin_ordinal)),
                ("generator_task", Json::string(&context.generator)),
                ("begin_records", Json::number(usize::from(begin.is_some()))),
                ("invocation_progress", invocation.json()),
                ("commitment_progress", commitment.json()),
                ("consumer_progress", consumers.json()),
            ])
        };
        let mut frames: Vec<_> = self
            .serial_frames
            .iter()
            .map(|f| {
                frame_json(
                    &f.context,
                    &f.begin,
                    &f.invocation,
                    &f.commitment,
                    &f.consumers,
                )
            })
            .collect();
        if let Some(context) = &self.serial_context {
            frames.push(frame_json(
                context,
                &self.begin,
                &self.invocation_progress,
                &self.commitment,
                &self.consumers,
            ));
        }
        Json::Array(frames)
    }
    /// Complete synchronized metadata is staged and atomically published. Every
    /// attempted mutation latches the whole owner until it is acknowledged.
    pub(crate) fn serial_publish(&mut self, name: &str, bytes: String) -> Result<()> {
        self.serial_publish_at_fault(name, bytes, 0)
    }
    pub(crate) fn serial_publish_at_fault(
        &mut self,
        name: &str,
        bytes: String,
        fault_stage: u8,
    ) -> Result<()> {
        self.checked_live()?;
        if let Some(record) = self.serial_records.get(name) {
            return need(
                record.bytes == bytes,
                "SERIAL_RECONCILIATION_CONFLICT",
                "exact metadata retransmission differs",
            );
        }
        need(
            bytes.len() <= MAX_REGISTRATION_BYTES,
            "SERIAL_RECORD_LIMIT",
            "complete serial metadata exceeds its registered record ceiling",
        )?;
        need(
            !name.contains('/') && name.ends_with(".json"),
            "SERIAL_RECORD_NAME",
            "serial metadata name is not a flat JSON record",
        )?;
        let pending = format!("{}.pending.json", name.trim_end_matches(".json"));
        self.serial_held.set(true);
        let result: Result<()> = (|| {
            let record = write_record(self.directory(), &pending, bytes)?;
            self.serial_records.insert(pending.clone(), record);
            serial_metadata_fault(fault_stage, 1)?;
            self.verify_live_inner(true)?;
            need(
                fs::symlink_metadata(self.path().join(name))
                    .is_err_and(|e| e.kind() == std::io::ErrorKind::NotFound),
                "SERIAL_DESTINATION_EXISTS",
                "serial metadata destination must be absent",
            )?;
            fs::rename(self.path().join(&pending), self.path().join(name)).map_err(io_error)?;
            let mut record = self
                .serial_records
                .remove(&pending)
                .expect("original staged record retained");
            record.name = name.to_owned();
            self.serial_records.insert(name.to_owned(), record);
            serial_metadata_fault(fault_stage, 2)?;
            self.verify_live_inner(true)?;
            self.directory().sync()?;
            serial_metadata_fault(fault_stage, 3)?;
            Ok(())
        })();
        if let Err(error) = result {
            self.serial_hold(error.code);
            return Err(error.store(true));
        }
        self.serial_held.set(false);
        self.checked_live()
    }
    pub(crate) fn consumer_document(&self) -> &VerifiedDocument {
        &self.prepared.document
    }
    pub fn path(&self) -> &Path {
        &self
            .directories
            .last()
            .expect("store construction retains its directory")
            .path
    }
    pub fn registration_json(&self) -> String {
        self.registration.bytes.clone()
    }
    pub fn tasks(&self) -> &[RegisteredTask] {
        self.prepared.tasks()
    }
    /// Consume the acknowledged BEGIN into one scoped, store-borrowing invocation.
    /// No exported descriptor can construct this capability.
    pub fn prepare_invocation(
        &mut self,
        begin: DurableBegin,
    ) -> invocation::Result<invocation::ScopedInvocation<'_>> {
        invocation::prepare(self, begin)
    }
    pub fn prepare_commitment(
        &mut self,
        candidate: invocation::EligibleGeneratorCandidate,
    ) -> commitment::Result<commitment::CommitRequest> {
        commitment::prepare(self, candidate)
    }
    pub fn commit(
        &mut self,
        request: &commitment::CommitRequest,
    ) -> commitment::Result<commitment::CommitDisposition> {
        commitment::commit(self, request)
    }
    pub fn resolve_commitment(
        &mut self,
        request: &commitment::CommitRequest,
    ) -> commitment::Result<commitment::CommitDisposition> {
        commitment::resolve(self, request)
    }
    fn bind_invocation_error(&self, mut error: OccurrenceError) -> OccurrenceError {
        if self.invocation_progress.issued() {
            error.invocation_progress = Some(self.invocation_progress.json());
        }
        if self.commitment.started() {
            error.commitment_progress = Some(self.commitment.json());
        }
        error
    }
    pub(crate) fn checked_commitment_live(&self) -> Result<()> {
        self.checked_live()
    }
    pub(crate) fn sync_commitment_directory(&self) -> Result<()> {
        self.directory().sync()
    }
    pub(crate) fn record_generator_commitment(&self) {
        self.state.set(State::Committed);
        self.invocation_progress.commitment_recorded();
    }
    pub(crate) fn invocation_source(&self, begin: &DurableBegin) -> Result<invocation::Source> {
        self.checked_live()?;
        need(
            self.state.get() == State::Open,
            "INVOCATION_BEGIN_REQUIRED",
            "an acknowledged live open BEGIN is required",
        )?;
        let record = self.begin.as_ref().ok_or_else(|| {
            OccurrenceError::new("INVOCATION_BEGIN_REQUIRED", "BEGIN record is absent")
        })?;
        need(
            begin.registration == self.registration_id && begin.evidence.render() == record.bytes,
            "INVOCATION_BEGIN_BINDING",
            "BEGIN belongs to a different live occurrence or task",
        )?;
        let descriptor = field(&begin.evidence, "descriptor")?;
        let task_id = text(descriptor, "task_identity")?;
        let task = self
            .prepared
            .tasks
            .iter()
            .find(|t| t.identity == task_id)
            .ok_or_else(|| {
                OccurrenceError::new("INVOCATION_TASK_BINDING", "BEGIN task is not registered")
            })?;
        need(
            task.eligible && field(descriptor, "task")? == &task.evidence,
            "INVOCATION_TASK_BINDING",
            "BEGIN no longer matches its exact eligible task",
        )?;
        Ok(invocation::Source {
            preparation: std::sync::Arc::new(self.prepared.evidence.clone()),
            registration_identity: self.registration_id.clone(),
            root_identity: self.root_identity.clone(),
            begin: begin.evidence.clone(),
            task: task.evidence.clone(),
            registry: self.prepared.registry.clone(),
            begin_ordinal: self.serial_context.as_ref().map_or(1, |c| c.begin_ordinal),
            record_prefix: self
                .serial_context
                .as_ref()
                .map_or_else(String::new, |c| c.prefix.clone()),
            serial_context: self.serial_context.as_ref().map(|c| c.binding.clone()),
        })
    }
    pub(crate) fn recheck_invocation(&self, source: &invocation::Source) -> Result<()> {
        self.recheck_source(source, false)
    }
    pub(crate) fn recheck_commitment_source(&self, source: &invocation::Source) -> Result<()> {
        self.recheck_source(source, true)
    }
    fn recheck_source(&self, source: &invocation::Source, accepted: bool) -> Result<()> {
        self.checked_live()?;
        need(
            (self.state.get() == State::Open || (accepted && self.state.get() == State::Committed))
                && *source.preparation == self.prepared.evidence
                && source.registration_identity == self.registration_id
                && source.root_identity == self.root_identity
                && source.registry == self.prepared.registry
                && source.begin_ordinal
                    == self.serial_context.as_ref().map_or(1, |c| c.begin_ordinal)
                && source.record_prefix
                    == self
                        .serial_context
                        .as_ref()
                        .map_or("", |c| c.prefix.as_str())
                && source.serial_context == self.serial_context.as_ref().map(|c| c.binding.clone())
                && self
                    .begin
                    .as_ref()
                    .is_some_and(|b| b.bytes == source.begin.render()),
            "INVOCATION_LIVE_BINDING",
            "invocation does not match the current live occurrence cut",
        )?;
        let task_id = text(&source.task, "identity")?;
        need(
            self.prepared
                .tasks
                .iter()
                .any(|t| t.identity == task_id && t.eligible && t.evidence == source.task),
            "INVOCATION_TASK_BINDING",
            "invocation does not match the registered eligible task",
        )
    }
    fn directory(&self) -> &Directory {
        self.directories
            .last()
            .expect("store construction retains its directory")
    }
    fn verify_live(&self) -> Result<()> {
        self.verify_live_inner(false)
    }
    fn verify_live_inner(&self, serial_staging: bool) -> Result<()> {
        need(
            self.state.get() != State::Poisoned && (!self.serial_held.get() || serial_staging),
            "OCCURRENCE_STORE_POISONED",
            "an uncertain or inconsistent store cannot authorize another operation",
        )?;
        for directory in &self.directories {
            directory.verify()?;
        }
        check_ancestor_roles(&self.directories[0].path, true)?;
        let root_held = self.root_record.file.metadata().map_err(io_error)?;
        need(
            Stamp::from(&root_held) == self.root_record.stamp,
            "OCCURRENCE_STORE_INTEGRITY",
            "held qualification-root reservation no longer matches",
        )?;
        check_record(&self.directories[0], &self.root_record)?;
        for index in 0..self.directories.len() - 1 {
            check_inventory(
                &self.directories[index],
                &container_entries(&self.directories, index),
            )?;
        }
        let held = self.owner.file.metadata().map_err(io_error)?;
        need(
            Stamp::from(&held) == self.owner.stamp,
            "OCCURRENCE_STORE_INTEGRITY",
            "held ownership file no longer matches",
        )?;
        check_record(self.directory(), &self.owner)?;
        check_record(self.directory(), &self.registration)?;
        let mut expected = BTreeSet::from([OWNER_FILE.to_owned(), REGISTRATION_FILE.to_owned()]);
        if let Some(begin) = &self.begin {
            check_record(self.directory(), begin)?;
            expected.insert(begin.name.clone());
        }
        self.commitment
            .verify_records(self.path())
            .map_err(|e| OccurrenceError::new(e.code, e.message))?;
        expected.extend(self.commitment.expected_names());
        self.consumers
            .verify_records(self.path())
            .map_err(|e| OccurrenceError::new(e.code, e.message))?;
        expected.extend(self.consumers.expected_names());
        for frame in &self.serial_frames {
            if let Some(begin) = &frame.begin {
                check_record(self.directory(), begin)?;
                expected.insert(begin.name.clone());
            }
            frame
                .commitment
                .verify_records(self.path())
                .map_err(|e| OccurrenceError::new(e.code, e.message))?;
            expected.extend(frame.commitment.expected_names());
            frame
                .consumers
                .verify_records(self.path())
                .map_err(|e| OccurrenceError::new(e.code, e.message))?;
            expected.extend(frame.consumers.expected_names());
        }
        for record in self.serial_records.values() {
            check_record(self.directory(), record)?;
            expected.insert(record.name.clone());
        }
        check_inventory(self.directory(), &expected)
    }
    fn checked_live(&self) -> Result<()> {
        self.verify_live().map_err(|e| {
            self.serial_hold(e.code);
            self.bind_invocation_error(e.store(true))
        })
    }
    pub fn audit_json(&self) -> Result<String> {
        self.checked_live()?;
        let mut fields = vec![
            ("schema", Json::string("SimLang-Occurrence-LiveAudit-v1")),
            ("status", Json::string("VerifiedLiveCut")),
            ("registration_identity", Json::string(&self.registration_id)),
            (
                "root_reservation_identity",
                Json::string(&self.root_identity),
            ),
            (
                "container_inventories",
                container_evidence(&self.directories),
            ),
            (
                "state",
                Json::string(match self.state.get() {
                    State::Open => "OpenAttempt",
                    State::Committed => "GeneratorTaskCommitted",
                    State::Registered => "Registered",
                    State::Poisoned => unreachable!("checked_live refuses a held store"),
                }),
            ),
            (
                "begin_records",
                Json::number(usize::from(self.begin.is_some())),
            ),
            ("store_accessed", Json::Bool(true)),
            ("resume_authorized", Json::Bool(false)),
            ("runtime_ready", Json::Bool(false)),
            ("dispatch_authorized", Json::Bool(false)),
            ("scientific_admission", self.commitment.admission_json()),
            ("scientific_units_committed", Json::number(0)),
            (
                "primitive_words_consumed",
                self.invocation_progress.words_json(),
            ),
        ];
        if self.invocation_progress.issued() {
            fields.push(("invocation_progress", self.invocation_progress.json()));
        }
        if self.commitment.started() {
            let progress = self.commitment.json();
            for key in [
                "scientific_admissions",
                "scientific_commits",
                "committed_task_versions",
                "attempt_unresolved",
            ] {
                fields.push((key, progress.get(key).cloned().unwrap_or(Json::Null)));
            }
            fields.push(("commitment_progress", progress));
            fields.push(("scientific_units_completed", Json::number(0)));
        }
        if self.consumers.started() {
            let consumers = self.consumers.json();
            let count = consumers
                .get("committed_task_versions")
                .and_then(Json::as_number)
                .unwrap_or(0);
            let unconfirmed = consumers.get("publication_unconfirmed") == Some(&Json::Bool(true));
            for (name, value) in &mut fields {
                match *name {
                    "scientific_admissions" | "scientific_commits" | "committed_task_versions" => {
                        *value = if unconfirmed {
                            Json::Null
                        } else {
                            Json::number(1 + count)
                        };
                    }
                    "begin_records" => {
                        *value = Json::number(
                            1 + consumers
                                .get("begin_records")
                                .and_then(Json::as_number)
                                .unwrap_or(0),
                        );
                    }
                    "attempt_unresolved" => {
                        *value = consumers
                            .get("attempt_unresolved")
                            .cloned()
                            .unwrap_or(Json::Null);
                    }
                    "state" => {
                        *value = Json::string(
                            if consumers.get("attempt_unresolved") == Some(&Json::Bool(true)) {
                                "ConsumerAttemptOpen"
                            } else {
                                "ConsumerTasksCommitted"
                            },
                        );
                    }
                    _ => {}
                }
            }
            fields.push((
                "acknowledged_committed_task_versions",
                Json::number(1 + count),
            ));
            fields.push(("consumer_progress", consumers));
        }
        Ok(Json::object(fields).render())
    }
    pub fn begin(&mut self, task_identity: &str) -> Result<DurableBegin> {
        self.begin_inner(task_identity, 0)
            .map_err(|e| self.bind_invocation_error(e))
    }
    fn begin_inner(&mut self, task_identity: &str, fault_stage: u8) -> Result<DurableBegin> {
        self.checked_live()?;
        need(self.state.get() != State::Committed,
             "OCCURRENCE_FURTHER_DISPATCH_UNAVAILABLE",
             "the generator task is committed; further task dispatch is outside this bounded component")
            .map_err(|e| e.store(true))?;
        need(
            self.state.get() == State::Registered,
            "OCCURRENCE_OPEN_ATTEMPT",
            "the existing BEGIN remains open; retry or a second active attempt is not qualified",
        )
        .map_err(|e| e.store(true))?;
        let task = self
            .prepared
            .tasks
            .iter()
            .find(|task| task.identity == task_identity)
            .ok_or_else(|| {
                OccurrenceError::new(
                    "OCCURRENCE_TASK_UNKNOWN",
                    "exact task identity is not in this occurrence",
                )
                .store(false)
            })?;
        need(task.eligible,"OCCURRENCE_TASK_DEPENDENCY","only registered generator tasks with exact declaration inputs are eligible; admitted parents for other tasks are unavailable").map_err(|e|e.store(false))?;
        need(
            self.serial_context
                .as_ref()
                .is_none_or(|c| c.generator == task_identity),
            "SERIAL_TASK_ORDER",
            "only the current scheduled generator may begin",
        )?;
        let begin_name = format!(
            "{}{}",
            self.serial_context
                .as_ref()
                .map_or("", |c| c.prefix.as_str()),
            BEGIN_FILE
        );
        let event = self.begin_evidence(task)?;
        let bytes = bounded_json(&event, MAX_BEGIN_BYTES)?;
        let event_identity = text(&event, "identity")?.to_owned();
        // Once file creation is attempted, every error is conservatively held
        // as indeterminate. Neither the lock nor partial bytes are removed.
        self.state.set(State::Poisoned);
        let result = (|| -> Result<Record> {
            let mut file = create_file(&self.path().join(&begin_name))?;
            fault(fault_stage, 1)?;
            file.write_all(bytes.as_bytes()).map_err(io_error)?;
            fault(fault_stage, 2)?;
            file.sync_all().map_err(io_error)?;
            fault(fault_stage, 3)?;
            self.directory().sync()?;
            fault(fault_stage, 4)?;
            let meta = file.metadata().map_err(io_error)?;
            check_regular(&meta)?;
            let record = Record {
                name: begin_name.clone(),
                bytes: bytes.clone(),
                stamp: Stamp::from(&meta),
                file,
            };
            for directory in &self.directories {
                directory.verify()?;
            }
            check_record(self.directory(), &record)?;
            Ok(record)
        })();
        let record = result.map_err(|error| OccurrenceError {
            code: "OCCURRENCE_BEGIN_INDETERMINATE",
            message: format!("BEGIN publication was not acknowledged: {error}"),
            store_accessed: true,
            begin_may_exist: true,
            invocation_progress: None,
            commitment_progress: None,
        })?;
        self.begin = Some(record);
        self.state.set(State::Open);
        Ok(DurableBegin {
            identity: event_identity,
            evidence: event,
            registration: self.registration_id.clone(),
        })
    }
    fn begin_evidence(&self, task: &RegisteredTask) -> Result<Json> {
        let mut descriptor = Json::object(vec![
            ("schema", Json::string("SimLang-Occurrence-BEGIN-v1")),
            ("event", Json::string("BEGIN")),
            ("profile", Json::string(PROFILE_ID)),
            ("registration_identity", Json::string(&self.registration_id)),
            (
                "preparation_identity",
                Json::string(&self.prepared.identity),
            ),
            (
                "occurrence_label",
                Json::string(&self.prepared.options.occurrence_id),
            ),
            ("generation", Json::number(1)),
            ("epoch", Json::number(1)),
            (
                "event_ordinal",
                Json::number(self.serial_context.as_ref().map_or(1, |c| c.begin_ordinal)),
            ),
            ("attempt", Json::number(1)),
            ("task_identity", Json::string(&task.identity)),
            ("task", task.evidence.clone()),
            ("status", Json::string("Open")),
            ("durability_profile", Json::string(STORE_PROFILE)),
            (
                "acknowledgement_contract",
                Json::string("complete_file_sync_then_directory_sync_then_live_handle"),
            ),
            ("runtime_ready", Json::Bool(false)),
            ("dispatch_authorized", Json::Bool(false)),
            ("invocation_authorized", Json::Bool(false)),
            ("scientific_admission", Json::Bool(false)),
            ("scientific_units_committed", Json::number(0)),
            ("primitive_words_consumed", Json::number(0)),
            ("numeric_candidates", Json::number(0)),
            ("public_release_authorized", Json::Bool(false)),
        ]);
        if let (Some(context), Json::Object(fields)) = (&self.serial_context, &mut descriptor) {
            fields.push(("serial_context".to_owned(), context.binding.clone()));
        }
        envelope("simlang/occurrence/begin/v1", descriptor)
    }

    pub(crate) fn retain_original_event(&mut self, name: &str, limit: usize) -> Result<()> {
        let (record, _) =
            read_recovery_record(&self.directories[0], self.directory(), name, limit)?;
        self.serial_records.insert(name.to_owned(), record);
        Ok(())
    }

    pub(crate) fn retained_record_bytes(&self, name: &str) -> Result<&str> {
        self.serial_records
            .get(name)
            .map(|r| r.bytes.as_str())
            .ok_or_else(|| {
                OccurrenceError::new(
                    "RECOVERY_ORIGINAL_RECORD",
                    format!("missing original {name}"),
                )
            })
    }

    pub(crate) fn take_retained_record(&mut self, name: &str) -> Result<Record> {
        self.serial_records.remove(name).ok_or_else(|| {
            OccurrenceError::new(
                "RECOVERY_ORIGINAL_RECORD",
                format!("missing original {name}"),
            )
        })
    }

    pub(crate) fn restore_original_begin(&mut self, task_identity: &str) -> Result<DurableBegin> {
        let context = self.serial_context.as_ref().ok_or_else(|| {
            OccurrenceError::new(
                "RECOVERY_GENERATOR_FRAME",
                "original serial generator frame is required",
            )
        })?;
        need(
            self.state.get() == State::Registered
                && self.begin.is_none()
                && context.generator == task_identity,
            "RECOVERY_GENERATOR_FRAME",
            "original generator does not match the current reconstructed frame",
        )?;
        let task = self
            .prepared
            .tasks
            .iter()
            .find(|task| task.identity == task_identity && task.eligible)
            .ok_or_else(|| {
                OccurrenceError::new(
                    "RECOVERY_TASK",
                    "original generator is outside the checked roster",
                )
            })?;
        let evidence = self.begin_evidence(task)?;
        let name = format!("{}{}", context.prefix, BEGIN_FILE);
        need(
            self.retained_record_bytes(&name)? == evidence.render(),
            "RECOVERY_BEGIN_BINDING",
            "original generator BEGIN differs from the source-bound frame",
        )?;
        self.begin = Some(self.take_retained_record(&name)?);
        self.state.set(State::Open);
        Ok(DurableBegin {
            identity: text(&evidence, "identity")?.to_owned(),
            evidence,
            registration: self.registration_id.clone(),
        })
    }

    pub(crate) fn preload_recovery_pair(&mut self, ordinal: usize) -> Result<bool> {
        let mut retained = false;
        for name in [
            format!("RECOVERY-{:06}-INTENT.json", ordinal + 1),
            format!("RECOVERY-{:06}-COMMIT.json", ordinal + 2),
        ] {
            match fs::symlink_metadata(self.path().join(&name)) {
                Ok(_) => {
                    self.retain_original_event(&name, 16_384)?;
                    retained = true;
                }
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => return Err(io_error(error)),
            }
        }
        Ok(retained)
    }

    pub(crate) fn has_preloaded_recovery_pair(&self, ordinal: usize) -> bool {
        self.serial_records
            .contains_key(&format!("RECOVERY-{:06}-INTENT.json", ordinal + 1))
            || self
                .serial_records
                .contains_key(&format!("RECOVERY-{:06}-COMMIT.json", ordinal + 2))
    }

    pub(crate) fn verify_recovery_predecessor(&self, ordinal: usize, tip: &str) -> Result<String> {
        let recovery = RecoveryTransition::new(self, ordinal, tip)?;
        need(
            self.retained_record_bytes(&recovery.intent_name)? == recovery.intent.render()
                && self.retained_record_bytes(&recovery.commit_name)? == recovery.commit.render(),
            "RECOVERY_PREDECESSOR",
            "earlier recovery event pair differs from the original frontier",
        )?;
        Ok(text(&recovery.commit, "identity")?.to_owned())
    }

    pub(crate) fn activate_reconciled_recovery(
        &mut self,
        source: &Path,
        study: Option<&str>,
        ordinal: usize,
        tip: &str,
    ) -> Result<(usize, RecoveryReceipt)> {
        self.verify_recovery_source(source, study)?;
        let transition = RecoveryTransition::new(self, ordinal, tip)?;
        transition.retain_pair(self)?;
        self.checked_live()?;
        let receipt = transition.publish(self, 0, 0)?;
        self.recovery_source = Some((source.to_owned(), study.map(str::to_owned)));
        Ok((
            number(field(&transition.commit, "descriptor")?, "event_ordinal")?,
            receipt,
        ))
    }
}

/// Acknowledged BEGIN evidence from the live writer. This is deliberately not
/// Clone and cannot be imported. A separate live-store gate consumes this handle
/// to issue the bounded scoped invocation; the evidence alone grants no authority.
#[derive(Debug)]
pub struct DurableBegin {
    identity: String,
    evidence: Json,
    registration: String,
}
impl DurableBegin {
    pub fn identity(&self) -> &str {
        &self.identity
    }
    pub fn registration_identity(&self) -> &str {
        &self.registration
    }
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
}
fn serial_metadata_fault(selected: u8, point: u8) -> Result<()> {
    #[cfg(test)]
    if selected == point {
        return Err(OccurrenceError::new(
            "SERIAL_METADATA_TEST_FAULT",
            "test-only interruption of serial metadata publication",
        ));
    }
    let _ = (selected, point);
    Ok(())
}

fn fault(selected: u8, point: u8) -> Result<()> {
    #[cfg(test)]
    if selected == point {
        return Err(OccurrenceError::new(
            "QUALIFICATION_FAULT",
            "test-only interruption of BEGIN publication",
        ));
    }
    #[cfg(not(test))]
    let _ = (selected, point);
    Ok(())
}
fn root_owner_descriptor(prepared: &PreparedOccurrence, root: &Directory) -> Result<Json> {
    Ok(Json::object(vec![
        ("schema", Json::string("SimLang-Occurrence-RootOwner-v1")),
        ("preparation_identity", Json::string(&prepared.identity)),
        (
            "source_execution_request",
            field(
                field(&prepared.evidence, "descriptor")?,
                "execution_request",
            )?
            .clone(),
        ),
        ("source_store_request", Json::string(&prepared.source_store)),
        (
            "qualification_root",
            Json::string(root.path.to_str().expect("validated UTF-8 root")),
        ),
        ("root_identity", root.stamp.json()),
        ("mapping", Json::string(STORE_MAPPING)),
        ("profile", Json::string(STORE_PROFILE)),
        (
            "ownership_scope",
            Json::string("one_occurrence_per_fresh_qualification_root"),
        ),
        (
            "ownership",
            Json::string("create_new_root_reservation_and_kernel_lock"),
        ),
        ("record_state", Json::string("ReservedForFreshOccurrence")),
        ("generation", Json::number(1)),
        ("existing_root_must_be_empty", Json::Bool(true)),
        ("stale_marker_reuse", Json::Bool(false)),
        ("resume_authorized", Json::Bool(false)),
        ("production_dispatch_authorized", Json::Bool(false)),
    ]))
}

fn store_scope_descriptor(
    prepared: &PreparedOccurrence,
    root: &Directory,
    store_stamp: Stamp,
    root_reservation_identity: &str,
    root_file_stamp: Stamp,
    containers: Json,
) -> Json {
    let target = root.path.join(&prepared.source_store);
    Json::object(vec![
        ("mapping", Json::string(STORE_MAPPING)),
        ("purpose", Json::string("qualification_only")),
        (
            "qualification_root",
            Json::string(root.path.to_str().expect("validated UTF-8 root")),
        ),
        ("source_store_request", Json::string(&prepared.source_store)),
        (
            "resolved_store",
            Json::string(target.to_str().expect("validated UTF-8 target")),
        ),
        ("root_identity", root.stamp.json()),
        (
            "root_reservation_identity",
            Json::string(root_reservation_identity),
        ),
        ("root_reservation_file_identity", root_file_stamp.json()),
        ("container_chain", containers),
        ("store_identity", store_stamp.json()),
        ("profile", Json::string(STORE_PROFILE)),
        ("hostile_path_races_supported", Json::Bool(false)),
        ("power_loss_qualified", Json::Bool(false)),
        ("resume_authorized", Json::Bool(false)),
    ])
}

fn owner_descriptor(prepared: &PreparedOccurrence, store_scope: &Json) -> Json {
    Json::object(vec![
        ("schema", Json::string("SimLang-Occurrence-Owner-v1")),
        ("preparation_identity", Json::string(&prepared.identity)),
        ("store", store_scope.clone()),
        ("generation", Json::number(1)),
        (
            "ownership",
            Json::string("fresh_directory_exclusive_live_handle_and_kernel_lock"),
        ),
    ])
}

fn registration_descriptor(
    prepared: &PreparedOccurrence,
    store_scope: Json,
    root_reservation: Json,
    owner_identity: &str,
    owner_stamp: Stamp,
) -> Json {
    Json::object(vec![
        ("schema", Json::string("SimLang-Occurrence-Registration-v1")),
        ("profile", Json::string(PROFILE_ID)),
        ("preparation", prepared.evidence.clone()),
        ("store", store_scope),
        ("root_reservation", root_reservation),
        ("owner_identity", Json::string(owner_identity)),
        ("owner_file_identity", owner_stamp.json()),
        ("epoch", Json::number(1)),
        ("generation", Json::number(1)),
        ("event_ordinal", Json::number(0)),
        ("status", Json::string("RegisteredNoAttempt")),
        ("begin_binding_verified", Json::Bool(true)),
        ("runtime_binding_verified", Json::Bool(false)),
        ("runtime_ready", Json::Bool(false)),
        ("dispatch_authorized", Json::Bool(false)),
        ("invocation_authorized", Json::Bool(false)),
        ("scientific_admission", Json::Bool(false)),
        ("scientific_units_committed", Json::number(0)),
        ("store_accessed", Json::Bool(true)),
        ("primitive_words_consumed", Json::number(0)),
        ("numeric_candidates", Json::number(0)),
        ("public_release_authorized", Json::Bool(false)),
    ])
}

/// Size-only envelope. Maximum-width future inode/device strings and a fixed-
/// width identity are used internally; this value is never evidence or authority.
fn size_envelope(domain: &str, descriptor: Json) -> Result<Json> {
    identity::canonical_bytes(domain, &canonical(&descriptor))
        .map_err(|e| OccurrenceError::new(e.code, e.message))?;
    Ok(Json::object(vec![
        ("identity", Json::string("0".repeat(64))),
        ("descriptor", descriptor),
    ]))
}

fn create_store(prepared: PreparedOccurrence, root: &Path) -> Result<OccurrenceStore> {
    create_store_inner(prepared, root, 0)
}

fn root_fault(selected: u8, point: u8) -> Result<()> {
    #[cfg(test)]
    if selected == point {
        return Err(OccurrenceError::new(
            "OCCURRENCE_ROOT_INDETERMINATE",
            "test-only interruption after the root reservation was created; retained state cannot reopen",
        ).store(false));
    }
    #[cfg(not(test))]
    let _ = (selected, point);
    Ok(())
}

fn checked_root(root: &Path, source_store: &str) -> Result<(Directory, PathBuf)> {
    need(
        root.is_absolute()
            && root.to_str().is_some_and(|s| s.len() <= MAX_PATH_BYTES)
            && root
                .components()
                .all(|c| matches!(c, Component::RootDir | Component::Normal(_))),
        "OCCURRENCE_STORE_ROOT",
        "an absolute normal-component qualification root is required",
    )?;
    let mut ancestor = PathBuf::new();
    for part in root.components() {
        ancestor.push(part);
        let meta = fs::symlink_metadata(&ancestor).map_err(io_error)?;
        need(
            meta.is_dir() && !meta.file_type().is_symlink(),
            "OCCURRENCE_STORE_ROOT",
            "qualification root ancestry must contain no symlink",
        )?;
    }
    need(
        root.as_os_str() == fs::canonicalize(root).map_err(io_error)?.as_os_str(),
        "OCCURRENCE_STORE_ROOT",
        "qualification root must use its exact canonical pathname without aliases",
    )?;
    let root_directory = checked_directory(root, true)?;
    let target = root.join(source_store);
    need(
        target.to_str().is_some_and(|s| s.len() <= MAX_PATH_BYTES),
        "OCCURRENCE_STORE_PATH",
        "resolved store path exceeds its byte limit",
    )?;

    Ok((root_directory, target))
}

fn create_store_inner(
    prepared: PreparedOccurrence,
    root: &Path,
    fault_stage: u8,
) -> Result<OccurrenceStore> {
    let (root_directory, target) = checked_root(root, &prepared.source_store)?;

    // An existing exact source store keeps its historical refusal. No record is
    // opened for authority and no root reservation is created on this path.
    match fs::symlink_metadata(&target) {
        Ok(_) => {
            return Err(OccurrenceError::new(
                "OCCURRENCE_STORE_EXISTS",
                "the exact source store already exists; reopen and resume are not qualified",
            )
            .store(false));
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => return Err(io_error(e).store(false)),
    }
    check_ancestor_roles(root, false).map_err(|e| e.store(false))?;
    let mut root_entries = fs::read_dir(root).map_err(|e| io_error(e).store(false))?;
    need(
        root_entries
            .next()
            .transpose()
            .map_err(|e| io_error(e).store(false))?
            .is_none(),
        "OCCURRENCE_ROOT_NOT_EMPTY",
        "one occurrence requires a fresh empty qualification root",
    )
    .map_err(|e| e.store(false))?;
    root_directory.verify().map_err(|e| e.store(false))?;

    // Every published record is bounded before the first filesystem mutation.
    // The same descriptor builders are used below with actual inode identities.
    let root_json = envelope(
        "simlang/occurrence/root-owner/v1",
        root_owner_descriptor(&prepared, &root_directory)?,
    )?;
    let root_identity = text(&root_json, "identity")?.to_owned();
    let root_bytes = bounded_json(&root_json, 16_384)?;
    let maximum_stamp = Stamp {
        device: u64::MAX,
        inode: u64::MAX,
        bytes: MAX_REGISTRATION_BYTES as u64,
    };
    let scope_bound = store_scope_descriptor(
        &prepared,
        &root_directory,
        maximum_stamp,
        &root_identity,
        maximum_stamp,
        bounded_container_template(&prepared.source_store, root_directory.stamp, maximum_stamp),
    );
    let owner_bound = size_envelope(
        "simlang/occurrence/owner/v1",
        owner_descriptor(&prepared, &scope_bound),
    )?;
    bounded_json(&owner_bound, 16_384)?;
    let registration_bound = size_envelope(
        "simlang/occurrence/registration/v1",
        registration_descriptor(
            &prepared,
            scope_bound,
            root_json.clone(),
            &"0".repeat(64),
            maximum_stamp,
        ),
    )?;
    bounded_json(&registration_bound, MAX_REGISTRATION_BYTES)?;

    // create_new is the single root claim even if two cooperating processes both
    // observed an empty root. The loser cannot create any source-store directory.
    let mut root_file = OpenOptions::new()
        .read(true)
        .write(true)
        .create_new(true)
        .mode(0o600)
        .open(root.join(ROOT_FILE))
        .map_err(|e| {
            if e.kind() == std::io::ErrorKind::AlreadyExists {
                OccurrenceError::new(
                    "OCCURRENCE_ROOT_OWNERSHIP",
                    "qualification root was concurrently reserved",
                )
                .store(false)
            } else {
                io_error(e).store(false)
            }
        })?;
    root_fault(fault_stage, 1)?;
    root_file.try_lock().map_err(|e| {
        OccurrenceError::new("OCCURRENCE_ROOT_OWNERSHIP", e.to_string()).store(false)
    })?;
    root_file
        .write_all(root_bytes.as_bytes())
        .map_err(|e| io_error(e).store(false))?;
    root_file.sync_all().map_err(|e| io_error(e).store(false))?;
    root_directory.sync().map_err(|e| e.store(false))?;
    root_fault(fault_stage, 2)?;
    let root_stamp = Stamp::from(&root_file.metadata().map_err(|e| io_error(e).store(false))?);
    let root_record = Record {
        name: ROOT_FILE.to_owned(),
        bytes: root_bytes,
        stamp: root_stamp,
        file: root_file,
    };
    check_record(&root_directory, &root_record).map_err(|e| e.store(false))?;
    root_directory.verify().map_err(|e| e.store(false))?;
    check_ancestor_roles(root, true).map_err(|e| e.store(false))?;
    check_inventory(&root_directory, &BTreeSet::from([ROOT_FILE.to_owned()]))
        .map_err(|e| e.store(false))?;

    let mut directories = vec![root_directory];
    let mut path = root.to_owned();
    for part in Path::new(&prepared.source_store).components() {
        path.push(part);
        DirBuilder::new().mode(0o700).create(&path).map_err(|e| {
            if e.kind() == std::io::ErrorKind::AlreadyExists {
                OccurrenceError::new(
                    "OCCURRENCE_STORE_EXISTS",
                    "every source-store component must be newly created by the reserved owner",
                )
                .store(false)
            } else {
                io_error(e).store(false)
            }
        })?;
        let directory = checked_directory(&path, true).map_err(|e| e.store(false))?;
        directory.sync().map_err(|e| e.store(false))?;
        directories
            .last()
            .expect("root retained")
            .sync()
            .map_err(|e| e.store(false))?;
        directories.push(directory);
    }
    root_fault(fault_stage, 3)?;
    let directory = directories.last().expect("store component required");
    for item in &directories {
        item.verify().map_err(|e| e.store(false))?;
    }
    check_ancestor_roles(root, true).map_err(|e| e.store(false))?;
    for index in 0..directories.len() - 1 {
        check_inventory(&directories[index], &container_entries(&directories, index))
            .map_err(|e| e.store(false))?;
    }
    let store_scope = store_scope_descriptor(
        &prepared,
        &directories[0],
        directory.stamp,
        &root_identity,
        root_stamp,
        container_evidence(&directories),
    );
    let owner_json = envelope(
        "simlang/occurrence/owner/v1",
        owner_descriptor(&prepared, &store_scope),
    )
    .map_err(|e| e.store(false))?;
    let owner_bytes = bounded_json(&owner_json, 16_384).map_err(|e| e.store(false))?;
    let mut owner_file = create_file(&target.join(OWNER_FILE)).map_err(|e| e.store(false))?;
    owner_file.try_lock().map_err(|e| {
        OccurrenceError::new("OCCURRENCE_STORE_OWNERSHIP", e.to_string()).store(false)
    })?;
    owner_file
        .write_all(owner_bytes.as_bytes())
        .map_err(|e| io_error(e).store(false))?;
    owner_file
        .sync_all()
        .map_err(|e| io_error(e).store(false))?;
    directory.sync().map_err(|e| e.store(false))?;
    let owner_stamp = Stamp::from(
        &owner_file
            .metadata()
            .map_err(|e| io_error(e).store(false))?,
    );
    let owner = Record {
        name: OWNER_FILE.to_owned(),
        bytes: owner_bytes,
        stamp: owner_stamp,
        file: owner_file,
    };
    check_record(directory, &owner).map_err(|e| e.store(false))?;
    let descriptor = registration_descriptor(
        &prepared,
        store_scope,
        root_json,
        text(&owner_json, "identity")?,
        owner_stamp,
    );
    let registration_json =
        envelope("simlang/occurrence/registration/v1", descriptor).map_err(|e| e.store(false))?;
    let registration_id = text(&registration_json, "identity")?.to_owned();
    let registration_bytes =
        bounded_json(&registration_json, MAX_REGISTRATION_BYTES).map_err(|e| e.store(false))?;
    let registration = write_record(directory, REGISTRATION_FILE, registration_bytes)
        .map_err(|e| e.store(false))?;
    let store = OriginalRegistration {
        directories,
        root_record,
        root_identity,
        owner,
        registration,
        registration_id,
        retained_metadata: BTreeMap::new(),
    }
    .into_store(prepared);
    store.checked_live()?;
    Ok(store)
}

pub(crate) struct OriginalRegistration {
    directories: Vec<Directory>,
    root_record: Record,
    root_identity: String,
    owner: Record,
    registration: Record,
    registration_id: String,
    retained_metadata: BTreeMap<String, Record>,
}

impl OriginalRegistration {
    pub(crate) fn registration_identity(&self) -> &str {
        &self.registration_id
    }

    pub(crate) fn root_identity(&self) -> &str {
        &self.root_identity
    }

    pub(crate) fn contains_original_name(&self, name: &str) -> Result<bool> {
        let path = self
            .directories
            .last()
            .expect("store directory")
            .path
            .join(name);
        match fs::symlink_metadata(path) {
            Ok(_) => Ok(true),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(false),
            Err(error) => Err(io_error(error)),
        }
    }

    pub(crate) fn retain_metadata(&mut self, name: &str) -> Result<Json> {
        let (record, evidence) = read_recovery_metadata(
            &self.directories[0],
            self.directories.last().expect("store directory"),
            name,
        )?;
        self.retained_metadata.insert(name.to_owned(), record);
        Ok(evidence)
    }

    pub(crate) fn into_store(self, prepared: PreparedOccurrence) -> OccurrenceStore {
        OccurrenceStore {
            prepared,
            directories: self.directories,
            root_record: self.root_record,
            root_identity: self.root_identity,
            owner: self.owner,
            registration: self.registration,
            registration_id: self.registration_id,
            begin: None,
            state: Cell::new(State::Registered),
            invocation_progress: invocation::Progress::default(),
            commitment: commitment::State::default(),
            consumers: crate::consumers::State::default(),
            serial_context: None,
            serial_frames: Vec::new(),
            serial_records: self.retained_metadata,
            serial_held: Cell::new(false),
            recovery_source: None,
        }
    }
}

/// Exclusive custody of an exact registered occurrence at the no-attempt cut.
/// Retains both original kernel locks. This interface has no dispatch methods.
#[derive(Debug)]
pub struct RegisteredOccurrenceCustody {
    store: OccurrenceStore,
    source: PathBuf,
    study: Option<String>,
    transition: RecoveryTransition,
}

impl RegisteredOccurrenceCustody {
    pub fn verify(&self) -> Result<()> {
        self.store.checked_live()?;
        self.store
            .verify_recovery_source(&self.source, self.study.as_deref())
    }

    pub fn registration_identity(&self) -> &str {
        self.store.serial_registration_identity()
    }

    /// Commit the association between the reacquired owner and the verified
    /// original no-attempt cut. Repeated publication acknowledges the same cut.
    pub fn record_recovery(&mut self) -> Result<RecoveryReceipt> {
        self.record_recovery_at_fault(0, 0)
    }

    fn record_recovery_at_fault(
        &mut self,
        intent_fault: u8,
        commit_fault: u8,
    ) -> Result<RecoveryReceipt> {
        self.verify()?;
        self.transition
            .publish(&mut self.store, intent_fault, commit_fault)
    }
}

/// The immutable native transition receipt is descriptive evidence. It confers
/// no dispatch authority and has no importer.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RecoveryReceipt {
    identity: String,
    bytes: String,
}

impl RecoveryReceipt {
    pub fn identity(&self) -> &str {
        &self.identity
    }

    pub fn to_json(&self) -> &str {
        &self.bytes
    }
}

/// Recheck the original on-disk source and authenticate a registration at the
/// no-attempt cut, including any previously retained recovery transition.
pub fn reopen_registered_occurrence(
    source: &Path,
    root: &Path,
    study: Option<&str>,
    options: OccurrenceOptions,
) -> Result<RegisteredOccurrenceCustody> {
    let document = checked_recovery_source(source, study)?;
    let prepared = prepare_occurrence(&document, options)?;
    let mut store = reopen_registration(&prepared, root)?.into_store(prepared);
    let original = store.registration_id.clone();
    let transition = RecoveryTransition::new(&store, 0, &original)?;
    transition.retain(&mut store)?;
    let custody = RegisteredOccurrenceCustody {
        store,
        source: source.to_owned(),
        study: study.map(str::to_owned),
        transition,
    };
    custody.verify()?;
    Ok(custody)
}

#[derive(Debug)]
struct RecoveryTransition {
    intent: Json,
    commit: Json,
    intent_name: String,
    commit_name: String,
}

impl RecoveryTransition {
    fn new(store: &OccurrenceStore, original_ordinal: usize, original_tip: &str) -> Result<Self> {
        let intent_ordinal = original_ordinal.checked_add(1).ok_or_else(|| {
            OccurrenceError::new("RECOVERY_ORDINAL", "recovery intent ordinal overflow")
        })?;
        let commit_ordinal = intent_ordinal.checked_add(1).ok_or_else(|| {
            OccurrenceError::new("RECOVERY_ORDINAL", "recovery commit ordinal overflow")
        })?;
        let binding = Json::object(vec![
            (
                "registration_identity",
                Json::string(&store.registration_id),
            ),
            (
                "root_reservation_identity",
                Json::string(&store.root_identity),
            ),
            (
                "source_binding_identity",
                Json::string(store.prepared.document.binding_identity()),
            ),
            ("engine_build", Json::string(BUILD_COMMIT)),
            ("original_frontier_ordinal", Json::number(original_ordinal)),
            ("original_frontier_identity", Json::string(original_tip)),
        ]);
        let attempt = identify("simlang/recovery/attempt/v1", &binding)?;
        let intent = envelope(
            "simlang/recovery/intent/v1",
            Json::object(vec![
                ("schema", Json::string("SimLang-Recovery-Intent-v1")),
                ("event_ordinal", Json::number(intent_ordinal)),
                ("predecessor", Json::string(original_tip)),
                ("attempt_identity", Json::string(&attempt)),
                ("binding", binding.clone()),
            ]),
        )?;
        let commit = envelope(
            "simlang/recovery/commit/v1",
            Json::object(vec![
                ("schema", Json::string("SimLang-Recovery-Commit-v1")),
                ("event_ordinal", Json::number(commit_ordinal)),
                ("predecessor", field(&intent, "identity")?.clone()),
                ("attempt_identity", Json::string(&attempt)),
                ("binding", binding),
                ("status", Json::string("OriginalCustodyReacquired")),
                ("scientific_attempts", Json::number(0)),
                ("primitive_words_consumed", Json::number(0)),
            ]),
        )?;
        Ok(Self {
            intent,
            commit,
            intent_name: format!("RECOVERY-{intent_ordinal:06}-INTENT.json"),
            commit_name: format!("RECOVERY-{commit_ordinal:06}-COMMIT.json"),
        })
    }

    fn retain(&self, store: &mut OccurrenceStore) -> Result<()> {
        for entry in fs::read_dir(store.path()).map_err(io_error)? {
            let entry = entry.map_err(io_error)?;
            let name = entry.file_name();
            let name = name.to_str().ok_or_else(|| {
                OccurrenceError::new("RECOVERY_INVENTORY", "nontext recovery store entry")
            })?;
            if name.ends_with(".pending.json") {
                return Err(OccurrenceError::new("RECOVERY_PUBLICATION_UNCERTAIN", name));
            }
            if name.ends_with("BEGIN.json") || name.ends_with("CANDIDATE.json") {
                return Err(OccurrenceError::new("RECOVERY_ORIGINAL_ATTEMPT", name));
            }
            need(
                [
                    OWNER_FILE,
                    REGISTRATION_FILE,
                    &self.intent_name,
                    &self.commit_name,
                ]
                .contains(&name)
                    || store.serial_records.contains_key(name),
                "RECOVERY_INVENTORY",
                "entry is outside the verified registration-only cut",
            )?;
        }
        self.retain_pair(store)
    }

    fn retain_pair(&self, store: &mut OccurrenceStore) -> Result<()> {
        let local = RecoveryMount::for_root(&store.directories[0].file)?;
        for (name, evidence) in [
            (&self.intent_name, &self.intent),
            (&self.commit_name, &self.commit),
        ] {
            match fs::symlink_metadata(store.path().join(name)) {
                Ok(_) => {
                    let record = reopen_exact_record(
                        store.directory(),
                        name,
                        evidence,
                        16_384,
                        &local,
                        false,
                    )?;
                    store.serial_records.insert(name.clone(), record);
                }
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => return Err(io_error(error)),
            }
        }
        need(
            !store.serial_records.contains_key(&self.commit_name)
                || store.serial_records.contains_key(&self.intent_name),
            "RECOVERY_PREDECESSOR",
            "recovery commit requires its exact original intent",
        )
    }

    fn publish(
        &self,
        store: &mut OccurrenceStore,
        intent_fault: u8,
        commit_fault: u8,
    ) -> Result<RecoveryReceipt> {
        // Each retained final transition record has an exact cut and no scientific
        // effects. Sync it before relying on it after an interrupted acknowledgement.
        for (name, evidence, fault) in [
            (&self.intent_name, &self.intent, intent_fault),
            (&self.commit_name, &self.commit, commit_fault),
        ] {
            if let Some(record) = store.serial_records.get(name) {
                record.file.sync_all().map_err(io_error)?;
                store.directory().sync()?;
            } else {
                store.serial_publish_at_fault(name, evidence.render(), fault)?;
            }
            store.checked_live()?;
        }
        Ok(RecoveryReceipt {
            identity: text(&self.commit, "identity")?.to_owned(),
            bytes: self.commit.render(),
        })
    }
}

pub(crate) fn checked_recovery_source(
    source: &Path,
    study: Option<&str>,
) -> Result<VerifiedDocument> {
    need(
        cfg!(all(target_os = "linux", target_arch = "x86_64")),
        "RECOVERY_PLATFORM",
        "original native recovery requires Linux x86_64",
    )?;
    need(
        BUILD_COMMIT.len() == 40
            && BUILD_COMMIT
                .bytes()
                .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b)),
        "RECOVERY_BUILD",
        "original native recovery requires an explicit build revision",
    )?;
    let locator = source
        .to_str()
        .ok_or_else(|| OccurrenceError::new("RECOVERY_SOURCE", "source locator must be UTF-8"))?;
    need(
        source.is_absolute()
            && source.as_os_str() == fs::canonicalize(source).map_err(io_error)?.as_os_str(),
        "RECOVERY_SOURCE",
        "the exact canonical absolute source locator is required",
    )?;
    let before = fs::symlink_metadata(source).map_err(io_error)?;
    let limit = crate::frontend::MAX_SOURCE_BYTES as u64;
    need(
        before.is_file() && before.len() <= limit,
        "RECOVERY_SOURCE",
        "bounded regular source required",
    )?;
    let file = File::open(source).map_err(io_error)?;
    let stamp = Stamp::from(&before);
    need(
        Stamp::from(&file.metadata().map_err(io_error)?) == stamp,
        "RECOVERY_SOURCE",
        "source changed while opening",
    )?;
    let mut bytes = Vec::new();
    (&file)
        .take(limit + 1)
        .read_to_end(&mut bytes)
        .map_err(io_error)?;
    need(
        bytes.len() as u64 == stamp.bytes
            && Stamp::from(&fs::symlink_metadata(source).map_err(io_error)?) == stamp,
        "RECOVERY_SOURCE",
        "source binding changed while reading",
    )?;
    crate::checked::check_and_plan(&bytes, locator, study)
        .map_err(|e| OccurrenceError::new("RECOVERY_SOURCE", e.to_string()))
}

pub(crate) fn reopen_registration(
    prepared: &PreparedOccurrence,
    root: &Path,
) -> Result<OriginalRegistration> {
    let (root_directory, target) = checked_root(root, &prepared.source_store)?;
    check_ancestor_roles(root, true)?;
    let local = RecoveryMount::for_root(&root_directory.file)?;
    let root_json = envelope(
        "simlang/occurrence/root-owner/v1",
        root_owner_descriptor(prepared, &root_directory)?,
    )?;
    let root_record =
        reopen_exact_record(&root_directory, ROOT_FILE, &root_json, 16_384, &local, true)?;
    let root_identity = text(&root_json, "identity")?.to_owned();

    let mut directories = vec![root_directory];
    let mut path = root.to_owned();
    for part in Path::new(&prepared.source_store).components() {
        path.push(part);
        let directory = checked_directory(&path, true)?;
        local.verify(&directory.file)?;
        directories.push(directory);
    }
    for index in 0..directories.len() - 1 {
        check_inventory(&directories[index], &container_entries(&directories, index))?;
    }
    let directory = directories.last().expect("source store has a component");
    debug_assert_eq!(directory.path, target);
    let store_scope = store_scope_descriptor(
        prepared,
        &directories[0],
        directory.stamp,
        &root_identity,
        root_record.stamp,
        container_evidence(&directories),
    );
    let owner_json = envelope(
        "simlang/occurrence/owner/v1",
        owner_descriptor(prepared, &store_scope),
    )?;
    let owner = reopen_exact_record(directory, OWNER_FILE, &owner_json, 16_384, &local, true)?;
    let registration_json = envelope(
        "simlang/occurrence/registration/v1",
        registration_descriptor(
            prepared,
            store_scope,
            root_json,
            text(&owner_json, "identity")?,
            owner.stamp,
        ),
    )?;
    let registration = reopen_exact_record(
        directory,
        REGISTRATION_FILE,
        &registration_json,
        MAX_REGISTRATION_BYTES,
        &local,
        false,
    )?;
    Ok(OriginalRegistration {
        directories,
        root_record,
        root_identity,
        owner,
        registration,
        registration_id: text(&registration_json, "identity")?.to_owned(),
        retained_metadata: BTreeMap::new(),
    })
}

fn read_recovery_metadata(
    root: &Directory,
    directory: &Directory,
    name: &str,
) -> Result<(Record, Json)> {
    read_recovery_record(root, directory, name, MAX_REGISTRATION_BYTES)
}

fn read_recovery_record(
    root: &Directory,
    directory: &Directory,
    name: &str,
    limit: usize,
) -> Result<(Record, Json)> {
    let local = RecoveryMount::for_root(&root.file)?;
    let path = directory.path.join(name);
    let before = fs::symlink_metadata(&path).map_err(io_error)?;
    check_regular(&before)?;
    let stamp = Stamp::from(&before);
    need(
        stamp.bytes <= limit as u64,
        "RECOVERY_RECORD_LIMIT",
        "retained metadata exceeds its original bound",
    )?;
    let file = File::open(path).map_err(io_error)?;
    local.verify(&file)?;
    let mut bytes = String::new();
    (&file)
        .take(stamp.bytes + 1)
        .read_to_string(&mut bytes)
        .map_err(io_error)?;
    let record = Record {
        name: name.to_owned(),
        bytes,
        stamp,
        file,
    };
    check_record(directory, &record)?;
    let evidence = crate::recovery::decode_record(&record.bytes).ok_or_else(|| {
        OccurrenceError::new(
            "RECOVERY_RECORD_SYNTAX",
            "original metadata must use the native canonical record encoding",
        )
    })?;
    Ok((record, evidence))
}

fn reopen_exact_record(
    directory: &Directory,
    name: &str,
    expected: &Json,
    limit: usize,
    local: &RecoveryMount,
    lock: bool,
) -> Result<Record> {
    let path = directory.path.join(name);
    let before = fs::symlink_metadata(&path).map_err(io_error)?;
    check_regular(&before)?;
    let file = File::open(&path).map_err(io_error)?;
    local.verify(&file)?;
    if lock {
        file.try_lock()
            .map_err(|e| OccurrenceError::new("RECOVERY_LIVE_OWNER", format!("{name}: {e}")))?;
    }
    let record = Record {
        name: name.to_owned(),
        bytes: bounded_json(expected, limit)?,
        stamp: Stamp::from(&before),
        file,
    };
    check_record(directory, &record)?;
    Ok(record)
}

/// Require one explicitly supported local mount. The mount ID is read from the
/// open object, including for a bind mount, rather than inferred from its path.
struct RecoveryMount {
    id: u64,
    uid: u32,
}

impl RecoveryMount {
    fn for_root(root: &File) -> Result<Self> {
        let id = Self::mount_id(root)?;
        let status = fs::read_to_string("/proc/self/status").map_err(io_error)?;
        let uid = status
            .lines()
            .find_map(|line| {
                line.strip_prefix("Uid:")?
                    .split_whitespace()
                    .nth(1)?
                    .parse()
                    .ok()
            })
            .ok_or_else(Self::unsupported)?;
        let mounts = fs::read_to_string("/proc/self/mountinfo").map_err(io_error)?;
        let filesystem = mounts.lines().find_map(|line| {
            let (fields, details) = line.split_once(" - ")?;
            (fields.split_whitespace().next()?.parse::<u64>().ok()? == id)
                .then(|| details.split_whitespace().next())
                .flatten()
        });
        need(
            matches!(filesystem, Some("ext4" | "xfs" | "btrfs" | "tmpfs")),
            "RECOVERY_STORE_PROFILE",
            "original store requires an admitted local filesystem",
        )?;
        let mount = Self { id, uid };
        mount.verify(root)?;
        Ok(mount)
    }

    fn unsupported() -> OccurrenceError {
        OccurrenceError::new(
            "RECOVERY_STORE_PROFILE",
            "local mount or effective owner is unverifiable",
        )
    }

    fn mount_id(file: &File) -> Result<u64> {
        use std::os::fd::AsRawFd;
        let info = fs::read_to_string(format!("/proc/self/fdinfo/{}", file.as_raw_fd()))
            .map_err(io_error)?;
        info.lines()
            .find_map(|line| line.strip_prefix("mnt_id:")?.trim().parse().ok())
            .ok_or_else(Self::unsupported)
    }

    fn verify(&self, file: &File) -> Result<()> {
        need(
            file.metadata().map_err(io_error)?.uid() == self.uid
                && Self::mount_id(file)? == self.id,
            "RECOVERY_STORE_PROFILE",
            "all original store objects must share the effective owner and local mount",
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checked::check_and_plan;
    use std::os::unix::fs::{PermissionsExt, symlink};
    use std::sync::atomic::{AtomicU64, Ordering};

    const MEAN: &str = include_str!("../../../examples/SampleMeanDemo.sl");
    const BOTH: &str = include_str!("../../../examples/NormalLocationAndVariance.sl");
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    struct PrivateRoot(PathBuf);
    impl PrivateRoot {
        fn new() -> Self {
            let path = std::env::temp_dir().join(format!(
                "simlang-begin-{}-{}",
                std::process::id(),
                COUNTER.fetch_add(1, Ordering::Relaxed)
            ));
            DirBuilder::new().mode(0o700).create(&path).unwrap();
            Self(path)
        }
    }
    impl Drop for PrivateRoot {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    fn prepare(source: &str) -> PreparedOccurrence {
        prepare_occurrence(
            &check_and_plan(source.as_bytes(), "fixture.sl", None).unwrap(),
            OccurrenceOptions::new("native-qualification"),
        )
        .unwrap()
    }
    fn generator(prepared: &PreparedOccurrence) -> String {
        prepared
            .tasks()
            .iter()
            .find(|t| t.begin_eligible())
            .unwrap()
            .identity()
            .to_owned()
    }
    fn store(root: &PrivateRoot) -> (OccurrenceStore, String) {
        let prepared = prepare(MEAN);
        let id = generator(&prepared);
        (prepared.create_under_root(&root.0).unwrap(), id)
    }
    fn retained_tree(root: &Path) -> BTreeMap<PathBuf, Option<Vec<u8>>> {
        fn visit(root: &Path, current: &Path, records: &mut BTreeMap<PathBuf, Option<Vec<u8>>>) {
            for entry in fs::read_dir(current).unwrap() {
                let path = entry.unwrap().path();
                let meta = fs::symlink_metadata(&path).unwrap();
                let relative = path.strip_prefix(root).unwrap().to_owned();
                if meta.is_dir() {
                    records.insert(relative, None);
                    visit(root, &path, records);
                } else {
                    assert!(meta.is_file());
                    records.insert(relative, Some(fs::read(path).unwrap()));
                }
            }
        }
        let mut records = BTreeMap::new();
        visit(root, root, &mut records);
        records
    }
    fn recovery_fixture() -> (PrivateRoot, PrivateRoot, PathBuf, OccurrenceStore) {
        let source_root = PrivateRoot::new();
        let source = source_root.0.join("original.sl");
        fs::write(&source, MEAN).unwrap();
        let document = check_and_plan(MEAN.as_bytes(), source.to_str().unwrap(), None).unwrap();
        let root = PrivateRoot::new();
        let store = prepare_occurrence(&document, OccurrenceOptions::new("recovery"))
            .unwrap()
            .create_under_root(&root.0)
            .unwrap();
        (source_root, root, source, store)
    }

    fn reopen(source: &Path, root: &Path) -> Result<RegisteredOccurrenceCustody> {
        reopen_registered_occurrence(source, root, None, OccurrenceOptions::new("recovery"))
    }

    #[test]
    fn original_registration_custody_reacquires_both_locks_without_writing() {
        let (_source_root, root, source, original) = recovery_fixture();
        let registration_id = original.serial_registration_identity().to_owned();
        let before = retained_tree(&root.0);
        assert_eq!(
            reopen(&source, &root.0).unwrap_err().code,
            "RECOVERY_LIVE_OWNER"
        );
        drop(original);
        let recovered = reopen(&source, &root.0).unwrap();
        assert_eq!(recovered.registration_identity(), registration_id);
        recovered.verify().unwrap();
        for path in [
            root.0.join(ROOT_FILE),
            recovered.store.path().join(OWNER_FILE),
        ] {
            assert!(File::open(path).unwrap().try_lock().is_err());
        }
        assert_eq!(
            reopen(&source, &root.0).unwrap_err().code,
            "RECOVERY_LIVE_OWNER"
        );
        assert_eq!(before, retained_tree(&root.0));
        drop(recovered);
        assert_eq!(
            reopen(&source, &root.0).unwrap().registration_identity(),
            registration_id
        );
    }

    #[test]
    fn recovery_transition_keeps_the_original_files_and_acknowledges_one_cut() {
        let (_source_root, root, source, original) = recovery_fixture();
        let before = retained_tree(&root.0);
        drop(original);
        let mut reopened = reopen(&source, &root.0).unwrap();
        let accepted = reopened.record_recovery().unwrap();
        let after = retained_tree(&root.0);
        assert_eq!(after.len(), before.len() + 2);
        for (path, bytes) in &before {
            assert_eq!(&after[path], bytes);
        }
        assert_eq!(reopened.record_recovery().unwrap(), accepted);
        drop(reopened);
        let mut repeated = reopen(&source, &root.0).unwrap();
        assert_eq!(repeated.record_recovery().unwrap(), accepted);
        assert_eq!(retained_tree(&root.0), after);
        assert_eq!(
            repeated.store.invocation_progress.words_json(),
            Json::number(0)
        );
        assert!(!repeated.store.invocation_progress.issued());
    }

    #[test]
    fn recovery_transition_resumes_only_exact_published_metadata() {
        for (intent_fault, commit_fault, can_resume) in [
            (1, 0, false),
            (2, 0, true),
            (0, 1, false),
            (0, 2, true),
            (0, 3, true),
        ] {
            let (_source_root, root, source, original) = recovery_fixture();
            let before = retained_tree(&root.0);
            drop(original);
            let mut reopened = reopen(&source, &root.0).unwrap();
            assert!(
                reopened
                    .record_recovery_at_fault(intent_fault, commit_fault)
                    .is_err()
            );
            drop(reopened);
            let interrupted = retained_tree(&root.0);
            for (path, bytes) in &before {
                assert_eq!(&interrupted[path], bytes);
            }
            if can_resume {
                let mut recovered = reopen(&source, &root.0).unwrap();
                recovered.record_recovery().unwrap();
                assert_eq!(retained_tree(&root.0).len(), before.len() + 2);
            } else {
                assert_eq!(
                    reopen(&source, &root.0).unwrap_err().code,
                    "RECOVERY_PUBLICATION_UNCERTAIN"
                );
                assert_eq!(retained_tree(&root.0), interrupted);
            }
        }
    }

    #[test]
    fn recovery_transition_refuses_missing_intent_and_coherently_rehashed_wrong_predecessor() {
        let (_source_root, root, source, original) = recovery_fixture();
        drop(original);
        let mut reopened = reopen(&source, &root.0).unwrap();
        reopened.record_recovery().unwrap();
        let intent_path = reopened.store.path().join(&reopened.transition.intent_name);
        let commit_path = reopened.store.path().join(&reopened.transition.commit_name);
        let mut descriptor = field(&reopened.transition.commit, "descriptor")
            .unwrap()
            .clone();
        let Json::Object(fields) = &mut descriptor else {
            panic!("object descriptor required")
        };
        fields
            .iter_mut()
            .find(|(key, _)| key == "predecessor")
            .unwrap()
            .1 = Json::string("0".repeat(64));
        let forged = envelope("simlang/recovery/commit/v1", descriptor)
            .unwrap()
            .render();
        drop(reopened);
        let intent = fs::read(&intent_path).unwrap();
        fs::remove_file(&intent_path).unwrap();
        assert_eq!(
            reopen(&source, &root.0).unwrap_err().code,
            "RECOVERY_PREDECESSOR"
        );
        create_file(&intent_path)
            .unwrap()
            .write_all(&intent)
            .unwrap();
        fs::write(&commit_path, forged).unwrap();
        let before = retained_tree(&root.0);
        assert!(reopen(&source, &root.0).is_err());
        assert_eq!(retained_tree(&root.0), before);
    }

    #[test]
    fn recovery_transition_refuses_an_original_durable_uncommitted_begin() {
        let (_source_root, root, source, mut original) = recovery_fixture();
        let task = generator(&original.prepared);
        original.begin(&task).unwrap();
        drop(original);
        let before = retained_tree(&root.0);
        assert_eq!(
            reopen(&source, &root.0).unwrap_err().code,
            "RECOVERY_ORIGINAL_ATTEMPT"
        );
        assert_eq!(retained_tree(&root.0), before);
    }

    #[test]
    fn recovery_refuses_an_open_begin_after_an_actual_process_kill() {
        use std::os::unix::process::ExitStatusExt;
        use std::process::{Command, Stdio};
        use std::time::{Duration, Instant};

        const CHILD_ROOT: &str = "SIMLANG_R2B_KILL_TEST_ROOT";
        if let Some(parent) = std::env::var_os(CHILD_ROOT).map(PathBuf::from) {
            let source = parent.join("original.sl");
            let document = checked_recovery_source(&source, None).unwrap();
            let mut store = prepare_occurrence(&document, OccurrenceOptions::new("recovery"))
                .unwrap()
                .create_under_root(&parent.join("store-root"))
                .unwrap();
            let task = generator(&store.prepared);
            store.begin(&task).unwrap();
            fs::write(parent.join("begin-acknowledged"), b"no invocation issued").unwrap();
            std::thread::park_timeout(Duration::from_secs(60));
            std::process::exit(1);
        }

        let parent = PrivateRoot::new();
        let source = parent.0.join("original.sl");
        let root = parent.0.join("store-root");
        fs::write(&source, MEAN).unwrap();
        DirBuilder::new().mode(0o700).create(&root).unwrap();
        let mut child = Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "occurrence::tests::recovery_refuses_an_open_begin_after_an_actual_process_kill",
            ])
            .env(CHILD_ROOT, &parent.0)
            .stdout(Stdio::null())
            .spawn()
            .unwrap();
        let deadline = Instant::now() + Duration::from_secs(30);
        let ready = parent.0.join("begin-acknowledged");
        while !ready.exists() && Instant::now() < deadline {
            assert!(child.try_wait().unwrap().is_none());
            std::thread::sleep(Duration::from_millis(10));
        }
        let before = retained_tree(&root);
        let collision = reopen(&source, &root).unwrap_err().code;
        child.kill().unwrap();
        assert_eq!(child.wait().unwrap().signal(), Some(9));
        assert_eq!(fs::read(ready).unwrap(), b"no invocation issued");
        assert_eq!(collision, "RECOVERY_LIVE_OWNER");
        assert_eq!(
            reopen(&source, &root).unwrap_err().code,
            "RECOVERY_ORIGINAL_ATTEMPT"
        );
        assert_eq!(retained_tree(&root), before);
    }

    #[test]
    fn original_registration_refuses_an_exact_copy_and_an_unsupported_mount() {
        assert_eq!(
            RecoveryMount::for_root(&File::open("/proc").unwrap())
                .err()
                .unwrap()
                .code,
            "RECOVERY_STORE_PROFILE",
        );
        let (_source_root, root, source, original) = recovery_fixture();
        drop(original);
        let before = retained_tree(&root.0);
        let copied = PrivateRoot::new();
        for (path, bytes) in &before {
            let target = copied.0.join(path);
            if let Some(bytes) = bytes {
                create_file(&target).unwrap().write_all(bytes).unwrap();
            } else {
                DirBuilder::new().mode(0o700).create(&target).unwrap();
            }
        }
        assert_eq!(retained_tree(&copied.0), before);
        assert!(reopen(&source, &copied.0).is_err());
        assert_eq!(retained_tree(&root.0), before);
        assert_eq!(retained_tree(&copied.0), before);
    }

    #[test]
    fn original_registration_custody_refuses_source_locator_study_and_byte_drift() {
        let (source_root, root, source, original) = recovery_fixture();
        drop(original);
        let before = retained_tree(&root.0);
        let other_locator = source_root.0.join("same-bytes.sl");
        fs::copy(&source, &other_locator).unwrap();
        assert!(reopen(&other_locator, &root.0).is_err());
        assert!(
            reopen_registered_occurrence(
                &source,
                &root.0,
                Some("DifferentStudy"),
                OccurrenceOptions::new("recovery")
            )
            .is_err()
        );
        fs::write(&source, format!("{MEAN}\n")).unwrap();
        assert!(reopen(&source, &root.0).is_err());
        assert_eq!(before, retained_tree(&root.0));
    }

    #[test]
    fn original_registration_custody_refuses_moved_root_and_equivalent_owner_replacement() {
        let (_source_root, root, source, original) = recovery_fixture();
        let owner_path = original.path().join(OWNER_FILE);
        drop(original);
        let before = retained_tree(&root.0);
        let parent = PrivateRoot::new();
        let moved = parent.0.join("moved");
        fs::rename(&root.0, &moved).unwrap();
        assert!(reopen(&source, &moved).is_err());
        assert_eq!(retained_tree(&moved), before);
        fs::rename(&moved, &root.0).unwrap();
        let held = File::open(&owner_path).unwrap();
        let bytes = fs::read(&owner_path).unwrap();
        fs::remove_file(&owner_path).unwrap();
        create_file(&owner_path).unwrap().write_all(&bytes).unwrap();
        assert_ne!(
            held.metadata().unwrap().ino(),
            fs::metadata(&owner_path).unwrap().ino()
        );
        assert!(reopen(&source, &root.0).is_err());
        assert_eq!(before, retained_tree(&root.0));
    }

    #[test]
    fn original_registration_custody_refuses_owner_collision_and_unclassified_publications() {
        let (_source_root, root, source, original) = recovery_fixture();
        let store_path = original.path().to_owned();
        drop(original);
        let owner = File::open(store_path.join(OWNER_FILE)).unwrap();
        owner.try_lock().unwrap();
        assert_eq!(
            reopen(&source, &root.0).unwrap_err().code,
            "RECOVERY_LIVE_OWNER"
        );
        drop(owner);
        let key = store_path.join("UNCLASSIFIED.json");
        create_file(&key).unwrap();
        let before = retained_tree(&root.0);
        assert!(reopen(&source, &root.0).is_err());
        assert_eq!(before, retained_tree(&root.0));
        fs::remove_file(key).unwrap();
        assert!(reopen(&source, &root.0).is_ok());
    }

    #[test]
    fn registered_a4_inference_uses_existing_compact_registration_bounds() {
        let authority = include_str!("../../../../qualification/a4/A4_StatisticalInference.siml");
        let start = authority.find("    evaluate {").unwrap();
        let stop = authority.find("    replication {").unwrap();
        let fixture = format!(
            "{}    evaluate {{ WaldCoverage = coverage(Inference.wald_interval, uncertainty = none) }}\n{}",
            &authority[..start],
            &authority[stop..],
        );
        let start = fixture.find("    table(").unwrap();
        let fixture = format!("{}    table(WaldCoverage)\n}}", &fixture[..start]);
        for (reps, units) in [(1, 8), (4, 32)] {
            let fixture = fixture.replace("replicates = 4", &format!("replicates = {reps}"));
            let document = crate::source::check_and_plan(
                fixture.as_bytes(),
                "a4-compact-registration-fixture.sl",
                None,
            )
            .unwrap();
            let prepared = prepare_checked_occurrence(
                &document,
                OccurrenceOptions::new("a4-compact-registration-fixture"),
            )
            .unwrap();
            assert_eq!(prepared.document().plan().unit_count(), units);
            assert_eq!(
                text(field(prepared.evidence(), "descriptor").unwrap(), "profile").unwrap(),
                COMPACT_PROFILE,
            );
        }
    }

    #[test]
    fn frozen_a4_reports_admit_the_original_32_unit_compact_registration() {
        let authority = include_str!("../../../../qualification/a4/A4_StatisticalInference.siml");
        let document = crate::source::check_and_plan(
            authority.as_bytes(),
            "A4_StatisticalInference.siml",
            None,
        )
        .unwrap();
        let prepared = prepare_checked_occurrence(
            &document,
            OccurrenceOptions::new("frozen-a4-registration-preflight"),
        )
        .unwrap();
        assert_eq!(prepared.document().plan().unit_count(), 32);
        assert_eq!(
            prepared
                .tasks()
                .iter()
                .filter(|task| task.begin_eligible())
                .count(),
            32
        );
        let descriptor = field(prepared.evidence(), "descriptor").unwrap();
        assert_eq!(text(descriptor, "profile").unwrap(), COMPACT_PROFILE);
        assert_eq!(number(descriptor, "primitive_words_consumed").unwrap(), 0);
    }

    #[test]
    fn preparation_binds_complete_roster_without_draws_or_store() {
        for (source, units) in [(MEAN, 4), (BOTH, 8)] {
            let prepared = prepare(source);
            let descriptor = field(&prepared.evidence, "descriptor").unwrap();
            assert_eq!(number(descriptor, "unit_count").unwrap(), units);
            assert_eq!(
                number(descriptor, "registered_assignment_count").unwrap(),
                units
            );
            assert_eq!(
                prepared
                    .tasks()
                    .iter()
                    .filter(|t| t.begin_eligible())
                    .count(),
                units
            );
            assert_eq!(
                field(descriptor, "store_accessed").unwrap(),
                &Json::Bool(false)
            );
            assert_eq!(
                field(descriptor, "dispatch_authorized").unwrap(),
                &Json::Bool(false)
            );
            assert_eq!(number(descriptor, "primitive_words_consumed").unwrap(), 0);
            let identities: BTreeSet<_> = prepared
                .tasks()
                .iter()
                .map(RegisteredTask::identity)
                .collect();
            assert_eq!(identities.len(), prepared.tasks().len());
        }
    }
    #[test]
    fn source_declarations_and_grants_are_exact_readiness_witnesses() {
        let prepared = prepare(MEAN);
        let task = prepared
            .tasks()
            .iter()
            .find(|t| t.begin_eligible())
            .unwrap();
        let inputs = list(&task.evidence, "input_witnesses").unwrap();
        assert_eq!(inputs.len(), 3);
        let mut values = BTreeMap::new();
        for input in inputs {
            let descriptor = field(input, "descriptor").unwrap();
            let factor = field(descriptor, "factor").unwrap();
            assert_eq!(text(descriptor, "consumer_task").unwrap(), task.identity());
            assert_eq!(
                field(descriptor, "exact_value").unwrap(),
                field(factor, "value").unwrap()
            );
            assert_eq!(
                text(field(descriptor, "grant").unwrap(), "kind").unwrap(),
                "internal"
            );
            values.insert(
                text(factor, "name").unwrap(),
                text(factor, "value").unwrap(),
            );
        }
        assert_eq!(
            values,
            BTreeMap::from([("mu", "0/1"), ("n", "4/1"), ("v", "1/1")])
        );
    }
    #[test]
    fn literal_and_composite_generator_parameters_do_not_invent_dependencies() {
        let literal = prepare(&MEAN.replace("Normal(mu, v)", "Normal(0, 1)"));
        let task = literal.tasks().iter().find(|t| t.begin_eligible()).unwrap();
        assert_eq!(list(&task.evidence, "input_witnesses").unwrap().len(), 1);
        let composite = prepare(&MEAN.replace("Normal(mu, v)", "Normal(mu + 1, v * 2)"));
        let task = composite
            .tasks()
            .iter()
            .find(|t| t.begin_eligible())
            .unwrap();
        assert_eq!(list(&task.evidence, "input_witnesses").unwrap().len(), 3);
        let parameters = field(&task.evidence, "generator_parameters").unwrap();
        assert_eq!(text(parameters, "mean").unwrap(), "1/1");
        assert_eq!(text(parameters, "variance").unwrap(), "2/1");
    }
    #[test]
    fn unsupported_options_and_complete_population_refuse_before_store() {
        let document = check_and_plan(MEAN.as_bytes(), "fixture.sl", None).unwrap();
        for options in [
            OccurrenceOptions {
                workers: 2,
                ..OccurrenceOptions::new("x")
            },
            OccurrenceOptions {
                backend: "parallel".to_owned(),
                ..OccurrenceOptions::new("x")
            },
            OccurrenceOptions {
                epoch: 2,
                ..OccurrenceOptions::new("x")
            },
            OccurrenceOptions {
                generation: 2,
                ..OccurrenceOptions::new("x")
            },
            OccurrenceOptions::new(""),
            OccurrenceOptions::new(&"a".repeat(129)),
        ] {
            let error = prepare_occurrence(&document, options).unwrap_err();
            assert_eq!(error.code, "OCCURRENCE_OPTIONS");
            assert!(!error.store_accessed);
        }
        let source = MEAN.replace("replicates = 4", "replicates = 65");
        let document = check_and_plan(source.as_bytes(), "large.sl", None).unwrap();
        assert_eq!(
            prepare_occurrence(&document, OccurrenceOptions::new("large"))
                .unwrap_err()
                .code,
            "REALIZATION_RESOURCE_LIMIT"
        );
    }
    #[test]
    fn requested_store_paths_cannot_escape_or_alias_the_root() {
        for path in [
            "/absolute",
            "../escape",
            "a/../b",
            "a/./b",
            "a//b",
            ".",
            "a/",
        ] {
            let source = MEAN.replace("results/sample-mean-demo", path);
            let document = check_and_plan(source.as_bytes(), "path.sl", None).unwrap();
            let error = prepare_occurrence(&document, OccurrenceOptions::new("path")).unwrap_err();
            assert_eq!(error.code, "OCCURRENCE_STORE_PATH", "{path}");
            assert!(!error.store_accessed);
        }
    }
    #[test]
    fn source_change_changes_task_identity_and_wrong_task_is_refused() {
        let root = PrivateRoot::new();
        let changed = prepare(&MEAN.replace("v : ℝ₊ = 1", "v : ℝ₊ = 2"));
        let foreign = generator(&changed);
        let (mut occurrence, own) = store(&root);
        assert_ne!(own, foreign);
        assert_eq!(
            occurrence.begin(&foreign).unwrap_err().code,
            "OCCURRENCE_TASK_UNKNOWN"
        );
        assert!(!occurrence.path().join(BEGIN_FILE).exists());
        occurrence.begin(&own).unwrap();
    }
    #[test]
    fn fresh_store_resolves_exact_source_path_and_records_real_ownership() {
        let root = PrivateRoot::new();
        let (occurrence, _) = store(&root);
        assert_eq!(occurrence.path(), root.0.join("results/sample-mean-demo"));
        assert_eq!(
            fs::read_to_string(occurrence.path().join(REGISTRATION_FILE)).unwrap(),
            occurrence.registration_json()
        );
        assert_eq!(
            fs::symlink_metadata(occurrence.path()).unwrap().mode() & 0o777,
            0o700
        );
        let file = OpenOptions::new()
            .read(true)
            .write(true)
            .open(occurrence.path().join(OWNER_FILE))
            .unwrap();
        assert!(file.try_lock().is_err());
        let root_file = OpenOptions::new()
            .read(true)
            .write(true)
            .open(root.0.join(ROOT_FILE))
            .unwrap();
        assert!(root_file.try_lock().is_err());
        assert!(
            occurrence
                .audit_json()
                .unwrap()
                .contains("\"state\":\"Registered\"")
        );
    }
    #[test]
    fn begin_acknowledges_synced_exact_task_and_holds_open_attempt() {
        let root = PrivateRoot::new();
        let (mut occurrence, id) = store(&root);
        let begun = occurrence.begin(&id).unwrap();
        assert_eq!(
            fs::read_to_string(occurrence.path().join(BEGIN_FILE)).unwrap(),
            begun.to_json()
        );
        assert_eq!(begun.registration_identity(), occurrence.registration_id);
        assert!(begun.to_json().contains("\"invocation_authorized\":false"));
        assert!(begun.to_json().contains("\"primitive_words_consumed\":0"));
        drop(begun);
        let again = occurrence.begin(&id).unwrap_err();
        assert_eq!(again.code, "OCCURRENCE_OPEN_ATTEMPT");
        assert!(again.begin_may_exist);
        assert!(
            occurrence
                .audit_json()
                .unwrap()
                .contains("\"state\":\"OpenAttempt\"")
        );
    }
    #[test]
    fn another_generator_cannot_bypass_the_single_open_attempt() {
        let root = PrivateRoot::new();
        let prepared = prepare(MEAN);
        let ids: Vec<_> = prepared
            .tasks()
            .iter()
            .filter(|t| t.begin_eligible())
            .map(|t| t.identity().to_owned())
            .collect();
        let mut occurrence = prepared.create_under_root(&root.0).unwrap();
        occurrence.begin(&ids[0]).unwrap();
        assert_eq!(
            occurrence.begin(&ids[1]).unwrap_err().code,
            "OCCURRENCE_OPEN_ATTEMPT"
        );
    }
    #[test]
    fn dependent_projection_method_and_metric_tasks_refuse_without_writes() {
        let root = PrivateRoot::new();
        let prepared = prepare(MEAN);
        let blocked: Vec<_> = prepared
            .tasks()
            .iter()
            .filter(|t| !t.begin_eligible())
            .map(|t| t.identity().to_owned())
            .collect();
        let mut occurrence = prepared.create_under_root(&root.0).unwrap();
        let registration = occurrence.registration_json();
        for task in blocked {
            assert_eq!(
                occurrence.begin(&task).unwrap_err().code,
                "OCCURRENCE_TASK_DEPENDENCY"
            );
            assert!(!occurrence.path().join(BEGIN_FILE).exists());
        }
        assert_eq!(occurrence.registration_json(), registration);
        occurrence.audit_json().unwrap();
    }
    #[test]
    fn drop_and_existing_partial_stores_never_reopen_or_overwrite() {
        let root = PrivateRoot::new();
        let (mut occurrence, id) = store(&root);
        occurrence.begin(&id).unwrap();
        let path = occurrence.path().to_owned();
        let before = fs::read(path.join(BEGIN_FILE)).unwrap();
        drop(occurrence);
        assert_eq!(
            prepare(MEAN).create_under_root(&root.0).unwrap_err().code,
            "OCCURRENCE_STORE_EXISTS"
        );
        assert_eq!(fs::read(path.join(BEGIN_FILE)).unwrap(), before);
        let root = PrivateRoot::new();
        DirBuilder::new()
            .mode(0o700)
            .create(root.0.join("results"))
            .unwrap();
        DirBuilder::new()
            .mode(0o700)
            .create(root.0.join("results/sample-mean-demo"))
            .unwrap();
        fs::write(root.0.join("results/sample-mean-demo/partial"), b"retained").unwrap();
        assert_eq!(
            prepare(MEAN).create_under_root(&root.0).unwrap_err().code,
            "OCCURRENCE_STORE_EXISTS"
        );
        assert_eq!(
            fs::read(root.0.join("results/sample-mean-demo/partial")).unwrap(),
            b"retained"
        );
    }
    #[test]
    fn every_begin_publication_fault_preserves_uncertainty_and_poison() {
        for point in 1..=4 {
            let root = PrivateRoot::new();
            let (mut occurrence, id) = store(&root);
            let error = occurrence.begin_inner(&id, point).unwrap_err();
            assert_eq!(error.code, "OCCURRENCE_BEGIN_INDETERMINATE");
            assert!(error.begin_may_exist);
            let path = occurrence.path().join(BEGIN_FILE);
            assert!(path.exists());
            let bytes = fs::read(&path).unwrap();
            if point == 1 {
                assert!(bytes.is_empty());
            } else {
                assert!(!bytes.is_empty());
            }
            let next = occurrence.begin(&id).unwrap_err();
            assert_eq!(next.code, "OCCURRENCE_STORE_POISONED");
            assert!(next.begin_may_exist);
            let audit = occurrence.audit_json().unwrap_err();
            assert!(audit.begin_may_exist);
            assert_eq!(fs::read(&path).unwrap(), bytes);
        }
    }
    #[test]
    fn modified_registration_poison_cannot_be_cleared_by_restoring_bytes() {
        let root = PrivateRoot::new();
        let (mut occurrence, id) = store(&root);
        let path = occurrence.path().join(REGISTRATION_FILE);
        let bytes = fs::read(&path).unwrap();
        let mut altered = bytes.clone();
        altered[0] = b'[';
        fs::write(&path, altered).unwrap();
        assert_eq!(
            occurrence.audit_json().unwrap_err().code,
            "OCCURRENCE_STORE_INTEGRITY"
        );
        fs::write(&path, bytes).unwrap();
        assert_eq!(
            occurrence.begin(&id).unwrap_err().code,
            "OCCURRENCE_STORE_POISONED"
        );
        assert!(!occurrence.path().join(BEGIN_FILE).exists());
    }
    #[test]
    fn symlinks_hardlinks_and_directory_replacement_are_refused() {
        let root = PrivateRoot::new();
        let outside = PrivateRoot::new();
        symlink(&outside.0, root.0.join("results")).unwrap();
        assert_eq!(
            prepare(MEAN).create_under_root(&root.0).unwrap_err().code,
            "OCCURRENCE_ROOT_NOT_EMPTY"
        );
        let root = PrivateRoot::new();
        let (occurrence, _) = store(&root);
        fs::hard_link(
            occurrence.path().join(REGISTRATION_FILE),
            root.0.join("extra-link"),
        )
        .unwrap();
        assert_eq!(
            occurrence.audit_json().unwrap_err().code,
            "OCCURRENCE_STORE_INTEGRITY"
        );
        let root = PrivateRoot::new();
        let (occurrence, _) = store(&root);
        let replacement = root.0.join("moved");
        fs::rename(occurrence.path(), &replacement).unwrap();
        DirBuilder::new()
            .mode(0o700)
            .create(occurrence.path())
            .unwrap();
        assert_eq!(
            occurrence.audit_json().unwrap_err().code,
            "OCCURRENCE_STORE_INTEGRITY"
        );
    }
    #[test]
    fn nonprivate_root_and_extra_store_inventory_cannot_authorize_begin() {
        let root = PrivateRoot::new();
        fs::set_permissions(&root.0, fs::Permissions::from_mode(0o755)).unwrap();
        assert_eq!(
            prepare(MEAN).create_under_root(&root.0).unwrap_err().code,
            "OCCURRENCE_STORE_DIRECTORY"
        );
        assert!(!root.0.join("results").exists());
        let root = PrivateRoot::new();
        let (mut occurrence, id) = store(&root);
        fs::write(occurrence.path().join("unexpected"), b"x").unwrap();
        let error = occurrence.begin(&id).unwrap_err();
        assert_eq!(error.code, "OCCURRENCE_STORE_INTEGRITY");
        assert!(error.begin_may_exist);
        assert!(!occurrence.path().join(BEGIN_FILE).exists());
    }
    #[test]
    fn raw_root_aliases_are_refused_before_creating_the_source_store() {
        let root = PrivateRoot::new();
        let raw = root.0.to_str().unwrap();
        for alias in [
            format!("{raw}/."),
            format!("{raw}/"),
            format!(
                "{}//{}",
                root.0.parent().unwrap().display(),
                root.0.file_name().unwrap().to_str().unwrap()
            ),
        ] {
            assert_ne!(Path::new(&alias).as_os_str(), root.0.as_os_str());
            let error = prepare(MEAN)
                .create_under_root(Path::new(&alias))
                .unwrap_err();
            assert_eq!(error.code, "OCCURRENCE_STORE_ROOT");
            assert!(!root.0.join("results").exists());
        }
    }
    #[test]
    fn last_replicate_begin_uses_registered_slot_and_unconsumed_cursor() {
        let root = PrivateRoot::new();
        let prepared = prepare(MEAN);
        let task = prepared
            .tasks()
            .iter()
            .find(|t| t.begin_eligible() && t.replicate() == 4)
            .unwrap();
        let effect = field(field(&task.evidence, "effect").unwrap(), "descriptor").unwrap();
        assert_eq!(number(effect, "slot").unwrap(), 3);
        assert_eq!(number(effect, "cursor_used").unwrap(), 0);
        assert_eq!(number(effect, "budget").unwrap(), 8);
        assert_eq!(list(effect, "cursor_start").unwrap().len(), 6);
        let id = task.identity().to_owned();
        let mut occurrence = prepared.create_under_root(&root.0).unwrap();
        let begin = occurrence.begin(&id).unwrap();
        assert!(begin.to_json().contains("\"replicate\":4"));
    }

    #[test]
    fn nested_and_parent_store_requests_cannot_mutate_a_live_occurrence() {
        let root = PrivateRoot::new();
        let parent_source = MEAN.replace("results/sample-mean-demo", "results");
        let child_source = MEAN.replace("results/sample-mean-demo", "results/child");
        let parent = prepare(&parent_source);
        let id = generator(&parent);
        let mut occurrence = parent.create_under_root(&root.0).unwrap();
        occurrence.begin(&id).unwrap();
        let before = retained_tree(&root.0);
        for proposed_root in [&root.0, &occurrence.path().to_owned()] {
            let error = prepare(&child_source)
                .create_under_root(proposed_root)
                .unwrap_err();
            assert_eq!(error.code, "OCCURRENCE_ROOT_OVERLAP");
            assert_eq!(retained_tree(&root.0), before);
            occurrence.audit_json().unwrap();
        }
        let root = PrivateRoot::new();
        let child = prepare(&child_source).create_under_root(&root.0).unwrap();
        let before = retained_tree(&root.0);
        assert_eq!(
            prepare(&parent_source)
                .create_under_root(&root.0)
                .unwrap_err()
                .code,
            "OCCURRENCE_STORE_EXISTS"
        );
        assert_eq!(retained_tree(&root.0), before);
        child.audit_json().unwrap();
    }

    #[test]
    fn concurrent_distinct_creators_have_one_root_owner() {
        let root = PrivateRoot::new();
        let barrier = std::sync::Arc::new(std::sync::Barrier::new(2));
        let mut workers = Vec::new();
        for name in ["first", "second"] {
            let candidate = prepare(&MEAN.replace("results/sample-mean-demo", name));
            let path = root.0.clone();
            let barrier = barrier.clone();
            workers.push(std::thread::spawn(move || {
                barrier.wait();
                candidate.create_under_root(&path)
            }));
        }
        let mut accepted = Vec::new();
        let mut refused = Vec::new();
        for worker in workers {
            match worker.join().unwrap() {
                Ok(store) => accepted.push(store),
                Err(error) => refused.push(error),
            }
        }
        assert_eq!(accepted.len(), 1);
        assert_eq!(refused.len(), 1);
        assert!(matches!(
            refused[0].code,
            "OCCURRENCE_ROOT_OVERLAP" | "OCCURRENCE_ROOT_NOT_EMPTY" | "OCCURRENCE_ROOT_OWNERSHIP"
        ));
        accepted[0].audit_json().unwrap();
        assert_eq!(fs::read_dir(&root.0).unwrap().count(), 2);
    }

    #[test]
    fn failed_root_publication_preserves_reservation_and_refuses_reopen() {
        for point in 1..=3 {
            let root = PrivateRoot::new();
            let error = create_store_inner(prepare(MEAN), &root.0, point).unwrap_err();
            assert_eq!(error.code, "OCCURRENCE_ROOT_INDETERMINATE");
            assert!(error.store_accessed);
            assert!(!error.begin_may_exist);
            let retained = fs::read(root.0.join(ROOT_FILE)).unwrap();
            if point == 1 {
                assert!(retained.is_empty());
            } else {
                assert!(!retained.is_empty());
            }
            let before = retained_tree(&root.0);
            let retry = prepare(MEAN).create_under_root(&root.0).unwrap_err();
            assert!(matches!(
                retry.code,
                "OCCURRENCE_ROOT_OVERLAP" | "OCCURRENCE_STORE_EXISTS"
            ));
            assert_eq!(retained_tree(&root.0), before);
            let lock = OpenOptions::new()
                .read(true)
                .write(true)
                .open(root.0.join(ROOT_FILE))
                .unwrap();
            lock.try_lock().unwrap();
        }
    }

    #[test]
    fn root_and_container_inventories_are_part_of_the_live_cut() {
        for relative in ["extra", "results/extra"] {
            let root = PrivateRoot::new();
            let (mut occurrence, id) = store(&root);
            fs::write(root.0.join(relative), b"unexpected").unwrap();
            assert_eq!(
                occurrence.audit_json().unwrap_err().code,
                "OCCURRENCE_STORE_INTEGRITY"
            );
            fs::remove_file(root.0.join(relative)).unwrap();
            assert_eq!(
                occurrence.begin(&id).unwrap_err().code,
                "OCCURRENCE_STORE_POISONED"
            );
            assert!(!occurrence.path().join(BEGIN_FILE).exists());
        }
    }

    #[test]
    fn reserved_root_marker_and_excessive_depth_refuse_before_store() {
        for relative in [
            ROOT_FILE.to_owned(),
            format!("{ROOT_FILE}/child"),
            format!("container/{ROOT_FILE}"),
            vec!["part"; 33].join("/"),
        ] {
            let source = MEAN.replace("results/sample-mean-demo", &relative);
            let checked = check_and_plan(source.as_bytes(), "reserved.sl", None).unwrap();
            let error =
                prepare_occurrence(&checked, OccurrenceOptions::new("reserved")).unwrap_err();
            assert_eq!(error.code, "OCCURRENCE_STORE_PATH");
            assert!(!error.store_accessed);
        }
    }

    #[test]
    fn complete_mapping_record_bounds_are_checked_before_root_claim() {
        let root = PrivateRoot::new();
        let relative = vec!["a".repeat(90); 32].join("/");
        let source = MEAN.replace("results/sample-mean-demo", &relative);
        let prepared = prepare(&source);
        let error = prepared.create_under_root(&root.0).unwrap_err();
        assert_eq!(error.code, "OCCURRENCE_RESOURCE_LIMIT");
        assert!(!root.0.join(ROOT_FILE).exists());
        assert_eq!(fs::read_dir(&root.0).unwrap().count(), 0);
    }

    #[test]
    fn nonempty_qualification_root_refuses_without_reservation_or_mutation() {
        let root = PrivateRoot::new();
        fs::write(root.0.join("sentinel"), b"preserve").unwrap();
        let before = retained_tree(&root.0);
        assert_eq!(
            prepare(MEAN).create_under_root(&root.0).unwrap_err().code,
            "OCCURRENCE_ROOT_NOT_EMPTY"
        );
        assert_eq!(retained_tree(&root.0), before);
        assert!(!root.0.join(ROOT_FILE).exists());
    }
    #[test]
    fn retained_occurrence_handles_reject_equal_byte_recreation_without_erasing_committed_history()
    {
        for name in [ROOT_FILE, OWNER_FILE, REGISTRATION_FILE, BEGIN_FILE] {
            let root = PrivateRoot::new();
            let (mut occurrence, id) = store(&root);
            let begin = occurrence.begin(&id).unwrap();
            let candidate = occurrence
                .prepare_invocation(begin)
                .unwrap()
                .realize()
                .unwrap()
                .check_eligibility()
                .unwrap();
            let request = occurrence.prepare_commitment(candidate).unwrap();
            let accepted = occurrence.commit(&request).unwrap().to_json();
            let path = if name == ROOT_FILE {
                root.0.join(name)
            } else {
                occurrence.path().join(name)
            };
            let bytes = fs::read(&path).unwrap();
            let record = match name {
                ROOT_FILE => &occurrence.root_record,
                OWNER_FILE => &occurrence.owner,
                REGISTRATION_FILE => &occurrence.registration,
                _ => occurrence.begin.as_ref().unwrap(),
            };
            let original = record.stamp;
            assert_eq!(Stamp::from(&record.file.metadata().unwrap()), original);
            assert_eq!(record.file.metadata().unwrap().nlink(), 1);
            fs::remove_file(&path).unwrap();
            // The original record remains open and unlinked. No test-created
            // alternate handle or allocation trick keeps its inode alive.
            let unlinked = record.file.metadata().unwrap();
            assert_eq!(Stamp::from(&unlinked), original);
            assert_eq!(unlinked.nlink(), 0);
            let mut replacement = create_file(&path).unwrap();
            replacement.write_all(&bytes).unwrap();
            replacement.sync_all().unwrap();
            drop(replacement);
            assert_eq!(fs::read(&path).unwrap(), bytes);
            assert_eq!(fs::metadata(&path).unwrap().mode() & 0o777, 0o600);
            // Distinct identity follows from the implementation's retained
            // handle. The test does not force a different allocation.
            assert_ne!(Stamp::from(&fs::metadata(&path).unwrap()), original);
            assert_eq!(record.file.metadata().unwrap().nlink(), 0);
            let before = retained_tree(&root.0);
            let error = occurrence.resolve_commitment(&request).unwrap_err();
            assert_eq!(error.code, "OCCURRENCE_STORE_INTEGRITY");
            assert!(error.to_json().contains("\"scientific_commits\":1"));
            assert!(error.to_json().contains("\"attempt_unresolved\":false"));
            assert_eq!(
                occurrence.commitment.json().get("committed_task_versions"),
                Some(&Json::number(1))
            );
            assert_eq!(occurrence.invocation_progress.words_json(), Json::number(8));
            assert_eq!(retained_tree(&root.0), before);
            assert_eq!(
                fs::read_to_string(occurrence.path().join(crate::commitment::COMMIT_FILE)).unwrap(),
                accepted
            );
            assert!(occurrence.begin(&id).is_err());
        }
    }
}
