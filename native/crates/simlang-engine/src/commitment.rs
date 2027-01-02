//! One generator admission and atomic commitment under the original live owner.
//!
//! Candidate bytes are immutable payload, not acceptance. A complete cut is
//! staged and synced before its atomic rename; directory sync is the qualified
//! durable point. Only the same live writer can resolve its own known rename.
//! This module supplies no importer, reopened writer, scheduler or parent grant.

use crate::frontend::Json;
use crate::identity::{self, CanonicalValue};
use crate::invocation::{AdmissionWitness, EligibleGeneratorCandidate};
use crate::occurrence::{OccurrenceError, OccurrenceStore};
use std::cell::{Cell, RefCell};
use std::collections::BTreeSet;
use std::fs::{self, File, Metadata, OpenOptions};
use std::io::{Read, Write};
use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
use std::path::Path;

pub const PROFILE_ID: &str = "source-bound-generator-commitment-qualification-v1";
pub const PUBLICATION_PROFILE: &str = "single-live-owner-payload-then-atomic-cut-v1";
pub const CANDIDATE_FILE: &str = "CANDIDATE.json";
pub const PENDING_FILE: &str = "COMMIT.pending.json";
pub const COMMIT_FILE: &str = "COMMIT.json";
pub const MAX_PAYLOAD_BYTES: usize = crate::invocation::MAX_CANDIDATE_BYTES;
pub const MAX_REQUEST_BYTES: usize = 64 * 1024;
pub const MAX_RECEIPT_BYTES: usize = 512 * 1024;
pub const MAX_COMMIT_BYTES: usize = 2 * 1024 * 1024;
pub const MAX_DIAGNOSTIC_BYTES: usize = 12 * 1024 * 1024;

pub type Result<T> = std::result::Result<T, CommitmentError>;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CommitmentError {
    pub code: &'static str,
    pub message: String,
    invocation_progress: Json,
    commitment_progress: Json,
    retained_candidate: Option<Box<Json>>,
}
impl CommitmentError {
    fn new(code: &'static str, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
            invocation_progress: Json::Null,
            commitment_progress: Json::Null,
            retained_candidate: None,
        }
    }
    fn bind(mut self, store: &OccurrenceStore) -> Self {
        self.invocation_progress = store.invocation_progress.json();
        self.commitment_progress = store.commitment.json();
        if self.retained_candidate.is_none() {
            self.retained_candidate = store
                .commitment
                .intent
                .as_ref()
                .map(|i| Box::new(i.candidate.clone()));
        }
        self
    }
    fn candidate(mut self, candidate: &Json) -> Self {
        self.retained_candidate = Some(Box::new(candidate.clone()));
        self
    }
    pub fn to_json(&self) -> String {
        let count = |name| {
            self.commitment_progress
                .get(name)
                .cloned()
                .unwrap_or(Json::Null)
        };
        Json::object(vec![
            (
                "schema",
                Json::string("SimLang-Native-CommitmentDiagnostic-v1"),
            ),
            ("status", Json::string("Refused")),
            ("stage", Json::string("generator_admission_commitment")),
            ("code", Json::string(self.code)),
            ("message", Json::string(&self.message)),
            ("invocation_progress", self.invocation_progress.clone()),
            ("commitment_progress", self.commitment_progress.clone()),
            (
                "primitive_words_consumed",
                self.invocation_progress
                    .get("primitive_words_consumed")
                    .cloned()
                    .unwrap_or(Json::Null),
            ),
            ("scientific_admissions", count("scientific_admissions")),
            ("scientific_commits", count("scientific_commits")),
            ("committed_task_versions", count("committed_task_versions")),
            ("attempt_unresolved", count("attempt_unresolved")),
            (
                "retained_candidate",
                self.retained_candidate
                    .as_deref()
                    .cloned()
                    .unwrap_or(Json::Null),
            ),
            ("retained_candidate_is_diagnostic_only", Json::Bool(true)),
            ("current_access_authorized", Json::Bool(false)),
            ("scientific_units_committed", Json::number(0)),
            ("scientific_units_completed", Json::number(0)),
            ("production_dispatch_authorized", Json::Bool(false)),
            ("accepted_parent_authority", Json::Bool(false)),
            ("public_release_authorized", Json::Bool(false)),
            ("resume_authorized", Json::Bool(false)),
        ])
        .render()
    }
}
impl std::fmt::Display for CommitmentError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}
impl std::error::Error for CommitmentError {}
impl From<OccurrenceError> for CommitmentError {
    fn from(error: OccurrenceError) -> Self {
        Self::new(error.code, error.message)
    }
}
impl From<crate::invocation::InvocationError> for CommitmentError {
    fn from(error: crate::invocation::InvocationError) -> Self {
        Self::new(error.code, error.message)
    }
}
fn require(condition: bool, code: &'static str, message: &str) -> Result<()> {
    if condition {
        Ok(())
    } else {
        Err(CommitmentError::new(code, message))
    }
}
fn io(error: std::io::Error) -> CommitmentError {
    CommitmentError::new("COMMITMENT_STORE_IO", error.to_string())
}
fn field<'a>(value: &'a Json, name: &str) -> Result<&'a Json> {
    value
        .get(name)
        .ok_or_else(|| CommitmentError::new("COMMITMENT_DESCRIPTOR", format!("missing {name}")))
}
fn text<'a>(value: &'a Json, name: &str) -> Result<&'a str> {
    field(value, name)?.as_str().ok_or_else(|| {
        CommitmentError::new("COMMITMENT_DESCRIPTOR", format!("expected text {name}"))
    })
}
fn array<'a>(value: &'a Json, name: &str) -> Result<&'a [Json]> {
    field(value, name)?.as_array().ok_or_else(|| {
        CommitmentError::new("COMMITMENT_DESCRIPTOR", format!("expected array {name}"))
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
fn bounded(value: &Json, limit: usize) -> Result<String> {
    let bytes = value.render();
    require(
        bytes.len() <= limit,
        "COMMITMENT_RESOURCE_LIMIT",
        "complete commitment evidence exceeds its registered byte bound",
    )?;
    Ok(bytes)
}
fn envelope(domain: &str, descriptor: Json, limit: usize) -> Result<Json> {
    let identity = identity::identify(domain, &canonical(&descriptor))
        .map_err(|e| CommitmentError::new(e.code, e.message))?;
    let value = Json::object(vec![
        ("identity", Json::string(identity.sha256)),
        ("descriptor", descriptor),
    ]);
    bounded(&value, limit)?;
    Ok(value)
}

#[derive(Debug, Clone)]
struct Plan {
    request: Json,
    candidate: Json,
    payload_bytes: String,
    cut: Json,
    cut_bytes: String,
    port_available: bool,
}
fn build(witness: &AdmissionWitness, request_limit: usize) -> Result<Plan> {
    let source = witness.source();
    let candidate = witness.candidate();
    let c = field(candidate, "descriptor")?;
    let task = field(&source.task, "descriptor")?;
    let outputs = array(c, "outputs")?;
    require(
        outputs.len() == 1,
        "COMMITMENT_PORT",
        "exactly one declared generator output is required",
    )?;
    let port = field(&outputs[0], "descriptor")?;
    let status = text(port, "status")?;
    let available = status == "Available";
    require(
        available || status == "NumericalUnavailable",
        "COMMITMENT_PORT_STATUS",
        "only a completed available or numerically unavailable generator candidate can be admitted",
    )?;
    let payload_bytes = bounded(candidate, MAX_PAYLOAD_BYTES)?;
    let payload = Json::object(vec![
        (
            "file",
            Json::string(format!("{}{}", source.record_prefix, CANDIDATE_FILE)),
        ),
        ("candidate_identity", field(candidate, "identity")?.clone()),
        ("bytes", Json::number(payload_bytes.len())),
        (
            "sha256",
            Json::string(identity::sha256_hex(payload_bytes.as_bytes())),
        ),
        (
            "schema",
            Json::string("SimLang-GovernedGeneratorCandidate-v1"),
        ),
    ]);
    let request = envelope(
        "simlang/commitment/request/v1",
        Json::object(vec![
            ("schema", Json::string("SimLang-GeneratorCommitRequest-v1")),
            ("profile", Json::string(PROFILE_ID)),
            (
                "preparation_identity",
                field(&source.preparation, "identity")?.clone(),
            ),
            (
                "registration_identity",
                Json::string(&source.registration_identity),
            ),
            (
                "root_reservation_identity",
                Json::string(&source.root_identity),
            ),
            ("begin_identity", field(&source.begin, "identity")?.clone()),
            ("candidate_identity", field(candidate, "identity")?.clone()),
            (
                "eligibility_identity",
                field(witness.eligibility(), "identity")?.clone(),
            ),
            (
                "invocation_identity",
                field(c, "invocation_identity")?.clone(),
            ),
            ("task_identity", field(&source.task, "identity")?.clone()),
            ("task_revision", field(task, "revision")?.clone()),
            ("scientific_plan", field(task, "scientific_plan")?.clone()),
            ("scenario", field(task, "scenario")?.clone()),
            ("replicate", field(task, "replicate")?.clone()),
            ("logical_node", field(task, "logical_node")?.clone()),
            ("epoch", Json::number(1)),
            ("generation", Json::number(1)),
            ("attempt", Json::number(1)),
            ("expected_event_ordinal", Json::number(source.begin_ordinal)),
            (
                "expected_event_tip",
                field(&source.begin, "identity")?.clone(),
            ),
            ("payload", payload.clone()),
            ("requires_fresh_live_admission", Json::Bool(true)),
            ("exact_retransmission_only", Json::Bool(true)),
            ("scientific_admission", Json::Bool(false)),
            ("scientific_units_committed", Json::number(0)),
            ("production_dispatch_authorized", Json::Bool(false)),
            ("accepted_parent_authority", Json::Bool(false)),
            ("resume_authorized", Json::Bool(false)),
        ]),
        request_limit,
    )?;
    let request_id = field(&request, "identity")?.clone();
    let receipt = envelope(
        "simlang/commitment/admitted-receipt/v1",
        Json::object(vec![
            (
                "schema",
                Json::string("SimLang-AdmittedGeneratorReceipt-v1"),
            ),
            ("profile", Json::string(PROFILE_ID)),
            ("request_identity", request_id.clone()),
            (
                "registration_identity",
                Json::string(&source.registration_identity),
            ),
            ("begin_identity", field(&source.begin, "identity")?.clone()),
            ("task_identity", field(&source.task, "identity")?.clone()),
            ("task_revision", field(task, "revision")?.clone()),
            ("candidate_identity", field(candidate, "identity")?.clone()),
            ("payload", payload.clone()),
            ("outputs", Json::Array(outputs.to_vec())),
            ("port_status", Json::string(status)),
            ("available_operand", Json::Bool(available)),
            ("terminal_scientific_failure", Json::Bool(false)),
            ("scientific_admission", Json::Bool(true)),
            ("admitted_task_versions", Json::number(1)),
            ("scientific_units_completed", Json::number(0)),
            ("historical_receipt_only", Json::Bool(true)),
            ("consumer_use_requires_live_grant_check", Json::Bool(true)),
            ("accepted_parent_authority", Json::Bool(false)),
            ("public_release_authorized", Json::Bool(false)),
            ("production_dispatch_authorized", Json::Bool(false)),
        ]),
        MAX_RECEIPT_BYTES,
    )?;
    let receipt_id = field(&receipt, "identity")?.clone();
    let event = envelope(
        "simlang/commitment/event/v1",
        Json::object(vec![
            ("schema", Json::string("SimLang-GeneratorCommitEvent-v1")),
            ("event", Json::string("COMMIT")),
            ("profile", Json::string(PROFILE_ID)),
            ("event_ordinal", Json::number(source.begin_ordinal + 1)),
            ("predecessor", field(&source.begin, "identity")?.clone()),
            (
                "registration_identity",
                Json::string(&source.registration_identity),
            ),
            (
                "root_reservation_identity",
                Json::string(&source.root_identity),
            ),
            ("request_identity", request_id.clone()),
            ("receipt_identity", receipt_id.clone()),
            ("task_identity", field(&source.task, "identity")?.clone()),
            ("task_revision", field(task, "revision")?.clone()),
            ("disposition", Json::string("Accepted")),
            ("attempt_status", Json::string("Completed")),
            ("payload", payload.clone()),
        ]),
        MAX_REQUEST_BYTES,
    )?;
    let event_id = field(&event, "identity")?.clone();
    let cut = envelope(
        "simlang/commitment/cut/v1",
        Json::object(vec![
            ("schema", Json::string("SimLang-GeneratorCommitCut-v1")),
            ("profile", Json::string(PROFILE_ID)),
            ("status", Json::string("CommittedGeneratorTask")),
            ("publication_profile", Json::string(PUBLICATION_PROFILE)),
            (
                "durable_point",
                Json::string("synced_payload_then_synced_cut_atomic_rename_then_directory_sync"),
            ),
            (
                "authoritative_record",
                Json::string(format!("{}{}", source.record_prefix, COMMIT_FILE)),
            ),
            ("request", request.clone()),
            ("payload", payload),
            ("receipt", receipt),
            ("event", event),
            ("event_ordinal", Json::number(source.begin_ordinal + 1)),
            ("event_tip", event_id.clone()),
            ("predecessor", field(&source.begin, "identity")?.clone()),
            (
                "request_index",
                Json::Array(vec![Json::object(vec![
                    ("request_identity", request_id.clone()),
                    ("disposition", Json::string("Accepted")),
                    ("receipt_identity", receipt_id.clone()),
                    ("event_identity", event_id.clone()),
                ])]),
            ),
            (
                "accepted_index",
                Json::Array(vec![Json::object(vec![
                    ("task_identity", field(&source.task, "identity")?.clone()),
                    ("task_revision", field(task, "revision")?.clone()),
                    ("receipt_identity", receipt_id.clone()),
                    ("event_identity", event_id.clone()),
                ])]),
            ),
            (
                "applicability_index",
                Json::Array(vec![Json::object(vec![
                    ("task_identity", field(&source.task, "identity")?.clone()),
                    ("task_revision", field(task, "revision")?.clone()),
                    ("receipt_identity", receipt_id),
                    ("status", Json::string("AdmittedAtCommittedCut")),
                    ("port_status", Json::string(status)),
                    ("available_operand", Json::Bool(available)),
                    ("consumer_use_requires_live_grant_check", Json::Bool(true)),
                ])]),
            ),
            (
                "attempt",
                Json::object(vec![
                    ("begin_identity", field(&source.begin, "identity")?.clone()),
                    ("request_identity", request_id),
                    ("attempt", Json::number(1)),
                    ("status", Json::string("Completed")),
                    ("unresolved", Json::Bool(false)),
                ]),
            ),
            (
                "selection_materialization",
                Json::object(vec![
                    ("status", Json::string("NotMaterialized")),
                    (
                        "scope",
                        Json::string("all_downstream_evaluation_and_reports"),
                    ),
                    ("authoritative_hold", Json::Bool(true)),
                ]),
            ),
            ("scientific_admissions", Json::number(1)),
            ("scientific_commits", Json::number(1)),
            ("committed_task_versions", Json::number(1)),
            ("resolved_attempts", Json::number(1)),
            ("scientific_units_committed", Json::number(0)),
            ("scientific_units_completed", Json::number(0)),
            ("method_invocations", Json::number(0)),
            ("reports", Json::number(0)),
            ("recovered_executions", Json::number(0)),
            ("historical_disposition_only", Json::Bool(true)),
            ("current_applicability_authority", Json::Bool(false)),
            ("accepted_parent_authority", Json::Bool(false)),
            ("public_release_authorized", Json::Bool(false)),
            ("production_dispatch_authorized", Json::Bool(false)),
            ("resume_authorized", Json::Bool(false)),
        ]),
        MAX_COMMIT_BYTES,
    )?;
    let cut_bytes = bounded(&cut, MAX_COMMIT_BYTES)?;
    Ok(Plan {
        request,
        candidate: candidate.clone(),
        payload_bytes,
        cut,
        cut_bytes,
        port_available: available,
    })
}

/// Exact private request. Borrowing it again can only redeliver or resolve this
/// same request under the original live owner; printed JSON is not importable.
#[derive(Debug)]
pub struct CommitRequest {
    identity: String,
    evidence: Json,
    witness: AdmissionWitness,
    plan: Plan,
}
impl CommitRequest {
    pub fn identity(&self) -> &str {
        &self.identity
    }
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
}
/// Historical committed disposition. It is not a consumer, dispatch, current-cut
/// or recovery capability. Exact redelivery returns these same immutable bytes.
#[derive(Debug)]
pub struct CommitDisposition {
    identity: String,
    evidence: Json,
}
impl CommitDisposition {
    pub(crate) fn evidence(&self) -> &Json {
        &self.evidence
    }
    pub fn identity(&self) -> &str {
        &self.identity
    }
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Stamp {
    device: u64,
    inode: u64,
    bytes: u64,
}
impl Stamp {
    fn new(meta: &Metadata) -> Self {
        Self {
            device: meta.dev(),
            inode: meta.ino(),
            bytes: meta.len(),
        }
    }
}
#[derive(Debug)]
struct StoredRecord {
    name: String,
    bytes: String,
    stamp: Stamp,
    limit: usize,
    // Keep the original object pinned across pending-to-COMMIT publication.
    file: File,
}
impl StoredRecord {
    fn capture(path: &Path, name: &str, file: File, bytes: String, limit: usize) -> Result<Self> {
        require(
            bytes.len() <= limit,
            "COMMITMENT_RESOURCE_LIMIT",
            "record exceeds its own byte bound",
        )?;
        let meta = file.metadata().map_err(io)?;
        regular(&meta)?;
        let record = Self {
            name: name.to_owned(),
            bytes,
            stamp: Stamp::new(&meta),
            limit,
            file,
        };
        record.verify(path)?;
        Ok(record)
    }
    fn verify_held(&self) -> Result<()> {
        let held = self.file.metadata().map_err(io)?;
        regular(&held)?;
        require(
            Stamp::new(&held) == self.stamp,
            "COMMITMENT_RECORD_INTEGRITY",
            "held record identity, length, links or permissions changed",
        )
    }
    fn verify(&self, path: &Path) -> Result<()> {
        self.verify_held()?;
        let file_path = path.join(&self.name);
        let before = fs::symlink_metadata(&file_path).map_err(io)?;
        regular(&before)?;
        require(
            Stamp::new(&before) == self.stamp && before.len() <= self.limit as u64,
            "COMMITMENT_RECORD_INTEGRITY",
            "record identity, length or own byte bound changed",
        )?;
        let mut file = File::open(&file_path).map_err(io)?;
        let opened = file.metadata().map_err(io)?;
        regular(&opened)?;
        require(
            Stamp::new(&opened) == self.stamp,
            "COMMITMENT_RECORD_INTEGRITY",
            "record changed while opening",
        )?;
        let mut bytes = Vec::new();
        Read::by_ref(&mut file)
            .take(self.stamp.bytes + 1)
            .read_to_end(&mut bytes)
            .map_err(io)?;
        require(
            bytes == self.bytes.as_bytes(),
            "COMMITMENT_RECORD_INTEGRITY",
            "record differs from the live writer's exact immutable intent",
        )?;
        let after = file.metadata().map_err(io)?;
        let published = fs::symlink_metadata(&file_path).map_err(io)?;
        regular(&after)?;
        regular(&published)?;
        self.verify_held()?;
        require(
            Stamp::new(&after) == self.stamp && Stamp::new(&published) == self.stamp,
            "COMMITMENT_RECORD_INTEGRITY",
            "record changed during bounded verification",
        )
    }
}
fn regular(meta: &Metadata) -> Result<()> {
    require(
        meta.is_file()
            && !meta.file_type().is_symlink()
            && meta.nlink() == 1
            && meta.mode() & 0o777 == 0o600,
        "COMMITMENT_RECORD_INTEGRITY",
        "a single-link regular mode-0600 record is required",
    )
}
fn create(path: &Path) -> Result<File> {
    OpenOptions::new()
        .read(true)
        .write(true)
        .create_new(true)
        .mode(0o600)
        .open(path)
        .map_err(io)
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Phase {
    Dormant,
    Prepared,
    WritingPayload,
    PayloadDurable,
    WritingCut,
    CutStaged,
    RenameUnconfirmed,
    PublishedUnconfirmed,
    Committed,
    HeldUnpublished,
    HeldIndeterminate,
}
impl Phase {
    fn name(self) -> &'static str {
        match self {
            Self::Dormant => "NotPrepared",
            Self::Prepared => "RequestPrepared",
            Self::WritingPayload => "PayloadWriteStarted",
            Self::PayloadDurable => "PayloadDurableUncommitted",
            Self::WritingCut => "CutWriteStarted",
            Self::CutStaged => "CutStagedUncommitted",
            Self::RenameUnconfirmed => "RenameUnconfirmed",
            Self::PublishedUnconfirmed => "PublicationUnconfirmed",
            Self::Committed => "CommittedGeneratorTask",
            Self::HeldUnpublished => "UnpublishedHeld",
            Self::HeldIndeterminate => "PublicationIndeterminateHeld",
        }
    }
}
/// The exact live intent is never reconstructed from an archive. It survives
/// dropped request/disposition objects only while the original writer lives.
#[derive(Debug)]
pub(crate) struct State {
    prefix: String,
    phase: Cell<Phase>,
    intent: Option<Plan>,
    payload: Option<StoredRecord>,
    transition: Option<StoredRecord>,
    payload_attempted: bool,
    cut_attempted: bool,
    rename_attempted: bool,
    rename_completed: bool,
    rename_calls: usize,
    durable: Cell<bool>,
    integrity_lost: Cell<bool>,
    reason: RefCell<Option<String>>,
    commit_calls: usize,
    resolution_calls: usize,
    publication_attempts: usize,
    payload_syncs: usize,
    cut_syncs: usize,
    directory_sync_calls: usize,
    directory_syncs: usize,
}
impl Default for State {
    fn default() -> Self {
        Self {
            prefix: String::new(),
            phase: Cell::new(Phase::Dormant),
            intent: None,
            payload: None,
            transition: None,
            payload_attempted: false,
            cut_attempted: false,
            rename_attempted: false,
            rename_completed: false,
            rename_calls: 0,
            durable: Cell::new(false),
            integrity_lost: Cell::new(false),
            reason: RefCell::new(None),
            commit_calls: 0,
            resolution_calls: 0,
            publication_attempts: 0,
            payload_syncs: 0,
            cut_syncs: 0,
            directory_sync_calls: 0,
            directory_syncs: 0,
        }
    }
}
impl State {
    pub(crate) fn with_prefix(prefix: &str) -> Self {
        Self {
            prefix: prefix.to_owned(),
            ..Self::default()
        }
    }
    pub(crate) fn retained_bytes(&self) -> usize {
        self.payload.as_ref().map_or(0, |r| r.bytes.len())
            + self.transition.as_ref().map_or(0, |r| r.bytes.len())
    }
    pub(crate) fn is_durable(&self) -> bool {
        self.durable.get()
    }
    pub(crate) fn recorded_cut(&self) -> Option<&Json> {
        if self.durable.get() {
            self.intent.as_ref().map(|i| &i.cut)
        } else {
            None
        }
    }
    pub(crate) fn started(&self) -> bool {
        self.intent.is_some()
    }
    fn count(&self) -> Json {
        if self.durable.get() {
            Json::number(1)
        } else if self.rename_attempted {
            Json::Null
        } else {
            Json::number(0)
        }
    }
    pub(crate) fn admission_json(&self) -> Json {
        if self.durable.get() {
            Json::Bool(true)
        } else if self.rename_attempted {
            Json::Null
        } else {
            Json::Bool(false)
        }
    }
    fn identity(&self, field_name: &str) -> Json {
        self.intent
            .as_ref()
            .and_then(|i| i.request.get("descriptor"))
            .and_then(|d| d.get(field_name))
            .cloned()
            .unwrap_or(Json::Null)
    }
    pub(crate) fn json(&self) -> Json {
        let identity = self
            .intent
            .as_ref()
            .and_then(|i| i.request.get("identity"))
            .cloned()
            .unwrap_or(Json::Null);
        let proposed_cut = self
            .intent
            .as_ref()
            .and_then(|i| i.cut.get("identity"))
            .cloned()
            .unwrap_or(Json::Null);
        let count = self.count();
        let available = self.intent.as_ref().is_some_and(|i| i.port_available);
        let port_count = |selected: bool| {
            if self.durable.get() {
                Json::number(usize::from(selected))
            } else if self.rename_attempted {
                Json::Null
            } else {
                Json::number(0)
            }
        };
        Json::object(vec![
            ("schema", Json::string("SimLang-Commitment-Progress-v1")),
            (
                "phase",
                Json::string(if self.durable.get() && self.integrity_lost.get() {
                    "CommittedHistoryCurrentAccessHeld"
                } else {
                    self.phase.get().name()
                }),
            ),
            ("request_identity", identity),
            ("candidate_identity", self.identity("candidate_identity")),
            ("proposed_cut_identity", proposed_cut.clone()),
            (
                "recorded_cut_identity",
                if self.durable.get() {
                    proposed_cut
                } else {
                    Json::Null
                },
            ),
            (
                "requests_prepared",
                Json::number(usize::from(self.started())),
            ),
            ("commit_calls", Json::number(self.commit_calls)),
            ("resolution_calls", Json::number(self.resolution_calls)),
            (
                "publication_attempts",
                Json::number(self.publication_attempts),
            ),
            ("payload_records_synced", Json::number(self.payload_syncs)),
            ("cut_records_staged", Json::number(self.cut_syncs)),
            ("rename_calls", Json::number(self.rename_calls)),
            ("rename_completed", Json::Bool(self.rename_completed)),
            (
                "directory_sync_calls",
                Json::number(self.directory_sync_calls),
            ),
            (
                "directory_sync_completions",
                Json::number(self.directory_syncs),
            ),
            (
                "commitment_may_be_published",
                Json::Bool(self.rename_attempted),
            ),
            ("durable_point_established", Json::Bool(self.durable.get())),
            (
                "current_commitment_cut_verified",
                Json::Bool(self.durable.get() && !self.integrity_lost.get()),
            ),
            (
                "candidate_retained_in_live_intent",
                Json::Bool(self.intent.is_some()),
            ),
            ("scientific_admission", self.admission_json()),
            ("scientific_admissions", count.clone()),
            ("scientific_commits", count.clone()),
            ("committed_task_versions", count.clone()),
            ("resolved_attempts", count),
            ("available_ports_admitted", port_count(available)),
            ("unavailable_ports_admitted", port_count(!available)),
            ("attempt_unresolved", Json::Bool(!self.durable.get())),
            ("scientific_units_committed", Json::number(0)),
            ("scientific_units_completed", Json::number(0)),
            ("commitment_primitive_words_consumed", Json::number(0)),
            ("verification_primitive_steps", Json::number(0)),
            ("verification_transform_calls", Json::number(0)),
            ("method_invocations", Json::number(0)),
            ("reports", Json::number(0)),
            ("recovered_executions", Json::number(0)),
            (
                "hold_reason",
                if self.durable.get() && !self.integrity_lost.get() {
                    Json::Null
                } else {
                    self.reason
                        .borrow()
                        .as_ref()
                        .map_or(Json::Null, Json::string)
                },
            ),
            (
                "prior_publication_diagnostic",
                if self.durable.get() {
                    self.reason
                        .borrow()
                        .as_ref()
                        .map_or(Json::Null, Json::string)
                } else {
                    Json::Null
                },
            ),
            ("accepted_parent_authority", Json::Bool(false)),
            ("production_dispatch_authorized", Json::Bool(false)),
            ("public_release_authorized", Json::Bool(false)),
            ("resume_authorized", Json::Bool(false)),
        ])
    }
    pub(crate) fn hold_integrity(&self, reason: &str) {
        if self.started() {
            self.integrity_lost.set(true);
            if self.reason.borrow().is_none() {
                *self.reason.borrow_mut() = Some(reason.to_owned());
            }
        }
    }
    fn hold_publication(&self, reason: &str) {
        if self.durable.get() {
            return;
        }
        self.phase.set(if self.rename_attempted {
            Phase::HeldIndeterminate
        } else {
            Phase::HeldUnpublished
        });
        if self.reason.borrow().is_none() {
            *self.reason.borrow_mut() = Some(reason.to_owned());
        }
    }
    pub(crate) fn expected_names(&self) -> BTreeSet<String> {
        let mut result = BTreeSet::new();
        if self.payload_attempted {
            result.insert(format!("{}{}", self.prefix, CANDIDATE_FILE));
        }
        if self.cut_attempted {
            result.insert(format!(
                "{}{}",
                self.prefix,
                if self.rename_completed {
                    COMMIT_FILE
                } else {
                    PENDING_FILE
                }
            ));
        }
        result
    }
    pub(crate) fn verify_records(&self, path: &Path) -> Result<()> {
        require(
            !self.integrity_lost.get(),
            "COMMITMENT_CUSTODY_HELD",
            "previously detected inconsistent custody cannot be cleared by favorable bytes",
        )?;
        require(
            !self.rename_attempted || self.rename_completed,
            "COMMITMENT_RENAME_UNCONFIRMED",
            "an ambiguous rename cannot be resolved by discovering an apparently valid file",
        )?;
        if self.payload_attempted {
            self.payload
                .as_ref()
                .ok_or_else(|| {
                    CommitmentError::new(
                        "COMMITMENT_STAGING_HELD",
                        "payload write completion was not established",
                    )
                })?
                .verify(path)?;
        }
        if self.cut_attempted {
            self.transition
                .as_ref()
                .ok_or_else(|| {
                    CommitmentError::new(
                        "COMMITMENT_STAGING_HELD",
                        "complete cut staging was not established",
                    )
                })?
                .verify(path)?;
        }
        Ok(())
    }
}

pub(crate) fn prepare(
    store: &mut OccurrenceStore,
    candidate: EligibleGeneratorCandidate,
) -> Result<CommitRequest> {
    prepare_inner(store, candidate, MAX_REQUEST_BYTES)
}
fn prepare_inner(
    store: &mut OccurrenceStore,
    candidate: EligibleGeneratorCandidate,
    request_limit: usize,
) -> Result<CommitRequest> {
    let witness = candidate.into_admission_witness();
    let result: Result<(String, Plan)> = (|| {
        // This check precedes validation/build refusals as well as installation
        // of private intent. The opaque eligible constructor already bounds the
        // candidate to 4 MiB; the retained packet is a strict part of it. Even a
        // refusal duplicating both stays below 12 MiB with this metadata reserve.
        let diagnostic = CommitmentError::new("COMMITMENT_PREFLIGHT", "bounded diagnostic witness")
            .candidate(witness.candidate())
            .bind(store)
            .to_json();
        require(
            diagnostic.len() + 64 * 1024 <= MAX_DIAGNOSTIC_BYTES,
            "COMMITMENT_RESOURCE_LIMIT",
            "complete refusal evidence exceeds its registered bound",
        )?;
        require(
            !store.commitment.started(),
            "COMMITMENT_REQUEST_ALREADY_PREPARED",
            "only one exact commitment request is constructible for the original generator",
        )?;
        witness.validate(store, true)?;
        let plan = build(&witness, request_limit)?;
        let identity = text(&plan.request, "identity")?.to_owned();
        store.commitment.intent = Some(plan.clone());
        store.commitment.phase.set(Phase::Prepared);
        Ok((identity, plan))
    })();
    match result {
        Ok((identity, plan)) => Ok(CommitRequest {
            identity,
            evidence: plan.request.clone(),
            witness,
            plan,
        }),
        Err(error) => Err(error.candidate(witness.candidate()).bind(store)),
    }
}
fn verify_request(
    store: &OccurrenceStore,
    request: &CommitRequest,
    new_admission: bool,
) -> Result<()> {
    let intent = store.commitment.intent.as_ref().ok_or_else(|| {
        CommitmentError::new(
            "COMMITMENT_REQUEST_UNKNOWN",
            "this live store did not prepare that request",
        )
    })?;
    require(
        request.evidence == intent.request
            && request.plan.request == intent.request
            && request.identity == text(&intent.request, "identity")?
            && request.plan.payload_bytes == intent.payload_bytes
            && request.plan.candidate == intent.candidate
            && request.plan.cut == intent.cut
            && request.plan.cut_bytes == intent.cut_bytes,
        "COMMITMENT_REQUEST_BINDING",
        "exact request identity, descriptor, candidate and cut must match this live writer's private intent",
    )?;
    request.witness.validate(store, new_admission)?;
    let rebuilt = build(&request.witness, MAX_REQUEST_BYTES)?;
    require(
        rebuilt.request == intent.request
            && rebuilt.payload_bytes == intent.payload_bytes
            && rebuilt.candidate == intent.candidate
            && rebuilt.cut == intent.cut
            && rebuilt.cut_bytes == intent.cut_bytes
            && rebuilt.port_available == intent.port_available,
        "COMMITMENT_REQUEST_CORRESPONDENCE",
        "request and cut differ from the exact validated typed generator candidate",
    )
}
fn disposition(store: &OccurrenceStore) -> Result<CommitDisposition> {
    require(
        store.commitment.durable.get(),
        "COMMITMENT_DURABILITY_UNCONFIRMED",
        "the governing durable point has not been established",
    )?;
    let intent = store
        .commitment
        .intent
        .as_ref()
        .expect("a committed cut retains its private intent");
    Ok(CommitDisposition {
        identity: text(&intent.cut, "identity")?.to_owned(),
        evidence: intent.cut.clone(),
    })
}
fn sync_directory(store: &mut OccurrenceStore) -> Result<()> {
    store.commitment.directory_sync_calls += 1;
    store.sync_commitment_directory()?;
    store.commitment.directory_syncs += 1;
    Ok(())
}
fn mark_durable(store: &OccurrenceStore) {
    store.commitment.durable.set(true);
    store.commitment.phase.set(Phase::Committed);
    store.record_generator_commitment();
}
struct PublishGuard<'a> {
    store: &'a mut OccurrenceStore,
    returned: bool,
}
impl PublishGuard<'_> {
    fn hold(&self, reason: &str) {
        self.store.commitment.hold_publication(reason);
        if !self.store.commitment.durable.get() {
            self.store.invocation_progress.hold(reason);
        }
    }
}
impl Drop for PublishGuard<'_> {
    fn drop(&mut self) {
        if !self.returned {
            self.hold("CommitPublicationInterrupted");
        }
    }
}
fn publish(
    store: &mut OccurrenceStore,
    request: &CommitRequest,
    fault_stage: u8,
) -> Result<CommitDisposition> {
    let candidate_name = format!(
        "{}{}",
        request.witness.source().record_prefix,
        CANDIDATE_FILE
    );
    let pending_name = format!("{}{}", request.witness.source().record_prefix, PENDING_FILE);
    let commit_name = format!("{}{}", request.witness.source().record_prefix, COMMIT_FILE);
    store.commitment.publication_attempts += 1;
    store.commitment.phase.set(Phase::WritingPayload);
    store.commitment.payload_attempted = true;
    let mut payload = create(&store.path().join(&candidate_name))?;
    fault(fault_stage, 1)?;
    payload
        .write_all(request.plan.payload_bytes.as_bytes())
        .map_err(io)?;
    fault(fault_stage, 2)?;
    payload.sync_all().map_err(io)?;
    store.commitment.payload = Some(StoredRecord::capture(
        store.path(),
        &candidate_name,
        payload,
        request.plan.payload_bytes.clone(),
        MAX_PAYLOAD_BYTES,
    )?);
    fault(fault_stage, 3)?;
    sync_directory(store)?;
    store.commitment.payload_syncs = 1;
    store.commitment.phase.set(Phase::PayloadDurable);
    fault(fault_stage, 4)?;
    store.commitment.phase.set(Phase::WritingCut);
    store.commitment.cut_attempted = true;
    let mut pending = create(&store.path().join(&pending_name))?;
    fault(fault_stage, 5)?;
    pending
        .write_all(request.plan.cut_bytes.as_bytes())
        .map_err(io)?;
    fault(fault_stage, 6)?;
    pending.sync_all().map_err(io)?;
    store.commitment.transition = Some(StoredRecord::capture(
        store.path(),
        &pending_name,
        pending,
        request.plan.cut_bytes.clone(),
        MAX_COMMIT_BYTES,
    )?);
    sync_directory(store)?;
    store.commitment.cut_syncs = 1;
    store.commitment.phase.set(Phase::CutStaged);
    fault(fault_stage, 7)?;
    // Cooperating writers are serialized by the retained live ownership lock.
    // The qualified profile excludes a hostile replacement between this exact
    // inventory/absence check and rename. The protocol is not a generic CAS.
    verify_request(store, request, true)?;
    require(
        fs::symlink_metadata(store.path().join(&commit_name))
            .is_err_and(|e| e.kind() == std::io::ErrorKind::NotFound),
        "COMMITMENT_DESTINATION_EXISTS",
        "the authoritative destination must be absent under the held writer",
    )?;
    store.commitment.rename_attempted = true;
    store.commitment.phase.set(Phase::RenameUnconfirmed);
    store.invocation_progress.commitment_unconfirmed();
    // A real rename error remains ambiguous. Only recording its successful return
    // makes same-owner directory-sync resolution available. Native fault point
    // 10 is a conservative interruption before the call, not a failed syscall.
    fault(fault_stage, 10)?;
    store.commitment.rename_calls += 1;
    fs::rename(
        store.path().join(&pending_name),
        store.path().join(&commit_name),
    )
    .map_err(io)?;
    store.commitment.rename_completed = true;
    store
        .commitment
        .transition
        .as_mut()
        .expect("complete staged cut")
        .name = commit_name;
    store.commitment.phase.set(Phase::PublishedUnconfirmed);
    fault(fault_stage, 8)?;
    store.checked_commitment_live()?;
    sync_directory(store)?;
    // Nothing fallible intervenes between establishing the durable point and
    // retaining its accepted/history counters in the original live owner.
    mark_durable(store);
    fault(fault_stage, 9)?;
    store.checked_commitment_live()?;
    disposition(store)
}
fn commit_inner(
    store: &mut OccurrenceStore,
    request: &CommitRequest,
    fault_stage: u8,
) -> Result<CommitDisposition> {
    store.commitment.commit_calls += 1;
    let checked = verify_request(store, request, false);
    if let Err(error) = checked {
        return Err(error.bind(store));
    }
    if store.commitment.durable.get() {
        return disposition(store).map_err(|e| e.bind(store));
    }
    if store.commitment.rename_completed {
        return resolve_known(store, request).map_err(|e| e.bind(store));
    }
    if store.commitment.phase.get() != Phase::Prepared {
        return Err(CommitmentError::new(
            "COMMITMENT_HELD_UNPUBLISHED",
            "an interrupted publication cannot be restaged or republished by redelivery",
        )
        .bind(store));
    }
    if let Err(error) = verify_request(store, request, true) {
        return Err(error.bind(store));
    }
    let mut guard = PublishGuard {
        store,
        returned: false,
    };
    match publish(guard.store, request, fault_stage) {
        Ok(value) => {
            guard.returned = true;
            Ok(value)
        }
        Err(error) => {
            guard.hold(error.code);
            Err(error.bind(guard.store))
        }
    }
}
pub(crate) fn commit(
    store: &mut OccurrenceStore,
    request: &CommitRequest,
) -> Result<CommitDisposition> {
    commit_inner(store, request, 0)
}
#[cfg(test)]
pub(crate) fn stage_candidate_without_cut(
    store: &mut OccurrenceStore,
    request: &CommitRequest,
) -> Result<CommitDisposition> {
    commit_inner(store, request, 4)
}

fn resolve_known(
    store: &mut OccurrenceStore,
    request: &CommitRequest,
) -> Result<CommitDisposition> {
    require(
        store.commitment.rename_completed && !store.commitment.integrity_lost.get(),
        "COMMITMENT_RESOLUTION_UNAVAILABLE",
        "only this live writer's recorded successful rename can be resolved",
    )?;
    verify_request(store, request, false)?;
    store.checked_commitment_live()?;
    // Payload and complete final cut retain their exact original bytes/inodes;
    // no file, candidate, request, event or rename is created by resolution.
    sync_directory(store)?;
    mark_durable(store);
    store.checked_commitment_live()?;
    disposition(store)
}
pub(crate) fn resolve(
    store: &mut OccurrenceStore,
    request: &CommitRequest,
) -> Result<CommitDisposition> {
    store.commitment.resolution_calls += 1;
    let result = (|| {
        verify_request(store, request, false)?;
        if store.commitment.durable.get() {
            return disposition(store);
        }
        if store.commitment.rename_completed {
            return resolve_known(store, request);
        }
        if store.commitment.phase.get() == Phase::Prepared {
            return Err(CommitmentError::new(
                "COMMITMENT_REQUEST_PENDING",
                "the exact request is prepared but no publication has begun",
            ));
        }
        Err(CommitmentError::new(
            "COMMITMENT_HELD_UNPUBLISHED",
            "staged or indeterminate bytes do not establish a committed disposition",
        ))
    })();
    result.map_err(|e| e.bind(store))
}
fn fault(selected: u8, point: u8) -> Result<()> {
    #[cfg(test)]
    {
        if selected == point + 20 {
            panic!("test-only commitment interruption at point {point}");
        }
        if selected == point {
            return Err(CommitmentError::new(
                if point == 9 {
                    "COMMITMENT_ACKNOWLEDGEMENT_LOST"
                } else {
                    "COMMITMENT_INJECTED_INTERRUPTION"
                },
                format!("test-only commitment publication interruption at point {point}"),
            ));
        }
    }
    #[cfg(not(test))]
    let _ = (selected, point);
    Ok(())
}

/// Private exact parent proof for governed consumers. JSON remains historical only.
#[derive(Debug, Clone)]
pub(crate) struct ConsumerParent {
    pub(crate) witness: AdmissionWitness,
    pub(crate) request: Json,
    pub(crate) cut: Json,
}
pub(crate) fn consumer_parent(
    store: &OccurrenceStore,
    request: &CommitRequest,
) -> Result<ConsumerParent> {
    store.checked_commitment_live()?;
    require(
        store.commitment.durable.get(),
        "CONSUMER_PARENT_UNCOMMITTED",
        "a durably committed original generator is required",
    )?;
    verify_request(store, request, false)?;
    Ok(ConsumerParent {
        witness: request.witness.clone(),
        request: request.evidence.clone(),
        cut: request.plan.cut.clone(),
    })
}
pub(crate) fn recheck_consumer_parent(
    store: &OccurrenceStore,
    parent: &ConsumerParent,
) -> Result<()> {
    store.checked_commitment_live()?;
    require(
        store.commitment.durable.get() && !store.commitment.integrity_lost.get(),
        "CONSUMER_PARENT_UNCOMMITTED",
        "the exact generator must remain currently applicable",
    )?;
    let intent = store.commitment.intent.as_ref().ok_or_else(|| {
        CommitmentError::new(
            "CONSUMER_PARENT_UNCOMMITTED",
            "private committed intent missing",
        )
    })?;
    require(
        intent.request == parent.request
            && intent.cut == parent.cut
            && intent.candidate == *parent.witness.candidate(),
        "CONSUMER_PARENT_BINDING",
        "consumer parent differs from original committed generator",
    )?;
    parent.witness.validate(store, false)?;
    Ok(())
}

pub(crate) fn restore_reconciled_generator(
    store: &mut OccurrenceStore,
    begin: crate::occurrence::DurableBegin,
) -> Result<(CommitRequest, Json, String, String)> {
    let source = store.invocation_source(&begin)?;
    let payload_name = format!("{}{}", source.record_prefix, CANDIDATE_FILE);
    let cut_name = format!("{}{}", source.record_prefix, COMMIT_FILE);
    let retained = crate::recovery::decode_record(store.retained_record_bytes(&payload_name)?)
        .ok_or_else(|| {
            CommitmentError::new(
                "RECOVERY_GENERATOR_ENCODING",
                "invalid original generator candidate",
            )
        })?;
    let (witness, invocation, eligibility) =
        crate::invocation::restore_admitted(store, source, &retained)
            .map_err(|e| CommitmentError::new(e.code, e.message))?;
    let plan = build(&witness, MAX_REQUEST_BYTES)?;
    require(
        store.retained_record_bytes(&payload_name)? == plan.payload_bytes
            && store.retained_record_bytes(&cut_name)? == plan.cut_bytes,
        "RECOVERY_GENERATOR_CUT",
        "original generator payload or commit differs from the rebuilt native cut",
    )?;
    let payload = store.take_retained_record(&payload_name)?;
    let transition = store.take_retained_record(&cut_name)?;
    store.commitment.payload = Some(StoredRecord::capture(
        store.path(),
        &payload.name,
        payload.file,
        payload.bytes,
        MAX_PAYLOAD_BYTES,
    )?);
    store.commitment.transition = Some(StoredRecord::capture(
        store.path(),
        &transition.name,
        transition.file,
        transition.bytes,
        MAX_COMMIT_BYTES,
    )?);
    store.commitment.intent = Some(plan.clone());
    store.commitment.payload_attempted = true;
    store.commitment.cut_attempted = true;
    store.commitment.rename_attempted = true;
    store.commitment.rename_completed = true;
    mark_durable(store);
    let request = CommitRequest {
        identity: text(&plan.request, "identity")?.to_owned(),
        evidence: plan.request.clone(),
        witness,
        plan,
    };
    verify_request(store, &request, false)?;
    let cut = request.plan.cut.clone();
    Ok((request, cut, invocation, eligibility))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checked::check_and_plan;
    use crate::occurrence::{self, OccurrenceOptions};
    use std::collections::BTreeMap;
    use std::fs::{DirBuilder, Permissions};
    use std::os::fd::AsRawFd;
    use std::os::unix::fs::{DirBuilderExt, PermissionsExt, symlink};
    use std::path::PathBuf;
    use std::sync::atomic::{AtomicU64, Ordering};

    const MEAN: &str = include_str!("../../../examples/SampleMeanDemo.sl");
    const BOTH: &str = include_str!("../../../examples/NormalLocationAndVariance.sl");
    static COUNTER: AtomicU64 = AtomicU64::new(0);

    struct Root(PathBuf);
    impl Root {
        fn new() -> Self {
            let base = fs::canonicalize(std::env::temp_dir()).unwrap();
            let path = base.join(format!(
                "simlang-commitment-{}-{}",
                std::process::id(),
                COUNTER.fetch_add(1, Ordering::Relaxed)
            ));
            DirBuilder::new().mode(0o700).create(&path).unwrap();
            Self(path)
        }
    }
    impl Drop for Root {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    fn eligible(
        source: &str,
        last: bool,
    ) -> (Root, OccurrenceStore, EligibleGeneratorCandidate, String) {
        let document = check_and_plan(source.as_bytes(), "commitment.sl", None).unwrap();
        let prepared = occurrence::prepare_occurrence(
            &document,
            OccurrenceOptions::new("commitment-native-control"),
        )
        .unwrap();
        let tasks: Vec<_> = prepared
            .tasks()
            .iter()
            .filter(|task| task.begin_eligible())
            .collect();
        let task = if last {
            tasks.last().copied().unwrap()
        } else {
            tasks[0]
        }
        .identity()
        .to_owned();
        let root = Root::new();
        let mut store = prepared.create_under_root(&root.0).unwrap();
        let begin = store.begin(&task).unwrap();
        let candidate = store
            .prepare_invocation(begin)
            .unwrap()
            .realize()
            .unwrap()
            .check_eligibility()
            .unwrap();
        (root, store, candidate, task)
    }
    fn prepared(source: &str, last: bool) -> (Root, OccurrenceStore, CommitRequest, String) {
        let (root, mut store, candidate, task) = eligible(source, last);
        let request = store.prepare_commitment(candidate).unwrap();
        (root, store, request, task)
    }
    fn inventory(root: &Path) -> BTreeMap<PathBuf, Vec<u8>> {
        fn scan(root: &Path, path: &Path, out: &mut BTreeMap<PathBuf, Vec<u8>>) {
            for entry in fs::read_dir(path).unwrap() {
                let path = entry.unwrap().path();
                let meta = fs::symlink_metadata(&path).unwrap();
                if meta.is_dir() {
                    scan(root, &path, out);
                } else {
                    let bytes = if meta.file_type().is_symlink() {
                        fs::read_link(&path)
                            .unwrap()
                            .to_str()
                            .unwrap()
                            .as_bytes()
                            .to_vec()
                    } else {
                        fs::read(&path).unwrap()
                    };
                    out.insert(path.strip_prefix(root).unwrap().to_owned(), bytes);
                }
            }
        }
        let mut result = BTreeMap::new();
        scan(root, root, &mut result);
        result
    }
    fn set(value: &mut Json, name: &str, replacement: Json) {
        match value {
            Json::Object(fields) | Json::Node { fields, .. } => {
                fields.iter_mut().find(|(key, _)| key == name).unwrap().1 = replacement;
            }
            _ => panic!("record required"),
        }
    }
    fn get_mut<'a>(value: &'a mut Json, name: &str) -> &'a mut Json {
        match value {
            Json::Object(fields) | Json::Node { fields, .. } => {
                &mut fields.iter_mut().find(|(key, _)| key == name).unwrap().1
            }
            _ => panic!("record required"),
        }
    }
    fn assert_counts(store: &OccurrenceStore, admitted: Option<usize>, words: usize) {
        let expected = admitted.map_or(Json::Null, Json::number);
        let progress = store.commitment.json();
        for key in [
            "scientific_admissions",
            "scientific_commits",
            "committed_task_versions",
            "resolved_attempts",
        ] {
            assert_eq!(progress.get(key), Some(&expected), "{key}");
        }
        assert_eq!(
            progress.get("attempt_unresolved"),
            Some(&Json::Bool(admitted != Some(1)))
        );
        for key in [
            "scientific_units_committed",
            "scientific_units_completed",
            "commitment_primitive_words_consumed",
            "verification_primitive_steps",
            "verification_transform_calls",
            "method_invocations",
            "reports",
            "recovered_executions",
        ] {
            assert_eq!(progress.get(key), Some(&Json::number(0)), "{key}");
        }
        let invocation = store.invocation_progress.json();
        assert_eq!(
            invocation.get("primitive_words_consumed"),
            Some(&Json::number(words))
        );
        for key in ["scientific_admissions", "scientific_commits"] {
            assert_eq!(invocation.get(key), Some(&expected), "{key}");
        }
        assert_eq!(
            invocation.get("attempt_unresolved"),
            Some(&Json::Bool(admitted != Some(1)))
        );
        assert_eq!(
            invocation.get("verification_transform_calls"),
            Some(&Json::number(0))
        );
    }

    #[test]
    fn one_generator_commit_publishes_exact_payload_and_one_consistent_cut() {
        let (root, mut store, candidate, task) = eligible(MEAN, false);
        let eligibility_before = candidate.to_json();
        let before = inventory(&root.0);
        let request = store.prepare_commitment(candidate).unwrap();
        assert_eq!(inventory(&root.0), before);
        assert_counts(&store, Some(0), 8);
        let request_before = request.to_json();
        let result = store.commit(&request).unwrap();
        assert_eq!(request.to_json(), request_before);
        assert_eq!(request.witness.eligibility().render(), eligibility_before);
        assert_eq!(
            fs::read_to_string(store.path().join(CANDIDATE_FILE)).unwrap(),
            request.plan.payload_bytes
        );
        assert_eq!(
            fs::read_to_string(store.path().join(COMMIT_FILE)).unwrap(),
            result.to_json()
        );
        assert!(!store.path().join(PENDING_FILE).exists());
        for (name, bytes) in &before {
            assert_eq!(fs::read(root.0.join(name)).unwrap(), *bytes);
        }
        assert_eq!(inventory(&root.0).len(), before.len() + 2);
        let cut = field(&result.evidence, "descriptor").unwrap();
        let event = field(field(cut, "event").unwrap(), "descriptor").unwrap();
        let receipt = field(cut, "receipt").unwrap();
        let receipt_id = field(receipt, "identity").unwrap();
        let event_id = field(field(cut, "event").unwrap(), "identity").unwrap();
        assert_eq!(field(cut, "request").unwrap(), &request.evidence);
        assert_eq!(field(cut, "event_ordinal").unwrap(), &Json::number(2));
        assert_eq!(field(cut, "event_tip").unwrap(), event_id);
        assert_eq!(field(event, "event_ordinal").unwrap(), &Json::number(2));
        assert_eq!(
            field(event, "predecessor").unwrap(),
            field(&request.witness.source().begin, "identity").unwrap()
        );
        for key in ["request_index", "accepted_index", "applicability_index"] {
            let index = array(cut, key).unwrap();
            assert_eq!(index.len(), 1);
            assert_eq!(field(&index[0], "receipt_identity").unwrap(), receipt_id);
        }
        assert_eq!(
            field(&array(cut, "accepted_index").unwrap()[0], "task_identity").unwrap(),
            &Json::string(task)
        );
        assert_eq!(
            field(field(cut, "attempt").unwrap(), "unresolved").unwrap(),
            &Json::Bool(false)
        );
        assert_eq!(store.commitment.rename_calls, 1);
        assert_eq!(store.commitment.directory_sync_calls, 3);
        assert_eq!(store.commitment.directory_syncs, 3);
        assert_counts(&store, Some(1), 8);
        assert!(
            store
                .audit_json()
                .unwrap()
                .contains("\"state\":\"GeneratorTaskCommitted\"")
        );
    }

    #[test]
    fn exact_redelivery_and_resolution_are_byte_identical_without_new_effects() {
        let (root, mut store, request, _) = prepared(MEAN, false);
        let first = store.commit(&request).unwrap();
        let before = inventory(&root.0);
        let invocation_before = store.invocation_progress.json();
        let file_inodes = [
            fs::metadata(store.path().join(CANDIDATE_FILE))
                .unwrap()
                .ino(),
            fs::metadata(store.path().join(COMMIT_FILE)).unwrap().ino(),
        ];
        for _ in 0..3 {
            let repeated = store.commit(&request).unwrap();
            let resolved = store.resolve_commitment(&request).unwrap();
            assert_eq!(first.identity(), repeated.identity());
            assert_eq!(first.to_json(), repeated.to_json());
            assert_eq!(first.to_json(), resolved.to_json());
        }
        assert_eq!(inventory(&root.0), before);
        assert_eq!(store.invocation_progress.json(), invocation_before);
        assert_eq!(store.commitment.publication_attempts, 1);
        assert_eq!(store.commitment.rename_calls, 1);
        assert_eq!(store.commitment.directory_sync_calls, 3);
        assert_eq!(
            [
                fs::metadata(store.path().join(CANDIDATE_FILE))
                    .unwrap()
                    .ino(),
                fs::metadata(store.path().join(COMMIT_FILE)).unwrap().ino(),
            ],
            file_inodes
        );
        assert_counts(&store, Some(1), 8);
    }

    #[test]
    fn pending_resolution_refuses_without_poisoning_or_publishing() {
        let (root, mut store, request, task) = prepared(MEAN, false);
        let before = inventory(&root.0);
        let error = store.resolve_commitment(&request).unwrap_err();
        assert_eq!(error.code, "COMMITMENT_REQUEST_PENDING");
        assert_eq!(inventory(&root.0), before);
        assert_eq!(store.commitment.phase.get(), Phase::Prepared);
        assert_eq!(
            store.begin(&task).unwrap_err().code,
            "OCCURRENCE_OPEN_ATTEMPT"
        );
        assert_counts(&store, Some(0), 8);
        store.audit_json().unwrap();
        store.commit(&request).unwrap();
        assert_counts(&store, Some(1), 8);
    }

    #[test]
    fn dropped_request_retains_candidate_intent_but_confers_no_new_begin() {
        let (root, mut store, request, task) = prepared(MEAN, false);
        let candidate = request.plan.candidate.clone();
        let before = inventory(&root.0);
        drop(request);
        assert_eq!(
            store.commitment.intent.as_ref().unwrap().candidate,
            candidate
        );
        assert_eq!(inventory(&root.0), before);
        assert_eq!(
            store.begin(&task).unwrap_err().code,
            "OCCURRENCE_OPEN_ATTEMPT"
        );
        assert_counts(&store, Some(0), 8);
        store.audit_json().unwrap();
    }

    #[test]
    fn historical_dispositions_do_not_enable_a_second_task_or_reopen() {
        let (root, mut store, request, task) = prepared(MEAN, false);
        let result = store.commit(&request).unwrap();
        let before = inventory(&root.0);
        let error = store.begin(&task).unwrap_err();
        assert_eq!(error.code, "OCCURRENCE_FURTHER_DISPATCH_UNAVAILABLE");
        assert!(error.to_json().contains("\"scientific_admissions\":1"));
        assert!(error.to_json().contains("\"attempt_unresolved\":false"));
        let document = check_and_plan(MEAN.as_bytes(), "commitment.sl", None).unwrap();
        let another = occurrence::prepare_occurrence(
            &document,
            OccurrenceOptions::new("commitment-native-control"),
        )
        .unwrap();
        assert!(another.create_under_root(&root.0).is_err());
        drop(store);
        let another = occurrence::prepare_occurrence(
            &document,
            OccurrenceOptions::new("commitment-native-control"),
        )
        .unwrap();
        assert!(another.create_under_root(&root.0).is_err());
        assert_eq!(inventory(&root.0), before);
        let descriptor = field(&result.evidence, "descriptor").unwrap();
        for key in [
            "accepted_parent_authority",
            "production_dispatch_authorized",
            "public_release_authorized",
            "current_applicability_authority",
            "resume_authorized",
        ] {
            assert_eq!(field(descriptor, key).unwrap(), &Json::Bool(false));
        }
    }

    #[test]
    fn request_from_another_live_store_is_refused_without_overwriting_it() {
        let (_root1, mut store1, request1, _) = prepared(MEAN, false);
        let (root2, mut store2, request2, _) = prepared(MEAN, false);
        let before = inventory(&root2.0);
        assert_eq!(
            store2.commit(&request1).unwrap_err().code,
            "COMMITMENT_REQUEST_BINDING"
        );
        assert_eq!(
            store2.resolve_commitment(&request1).unwrap_err().code,
            "COMMITMENT_REQUEST_BINDING"
        );
        assert_eq!(inventory(&root2.0), before);
        assert_counts(&store2, Some(0), 8);
        store2.commit(&request2).unwrap();
        store1.commit(&request1).unwrap();
        assert_counts(&store1, Some(1), 8);
        assert_counts(&store2, Some(1), 8);
    }

    #[test]
    fn foreign_eligible_candidate_is_not_promoted_by_a_valid_store() {
        let (_root1, store1, foreign, _) = eligible(MEAN, false);
        let (root2, mut store2, own, _) = eligible(MEAN, false);
        let before = inventory(&root2.0);
        let foreign_bytes = foreign.to_json();
        let request_error = store2.prepare_commitment(foreign).unwrap_err();
        assert_eq!(request_error.code, "COMMITMENT_CANDIDATE_SEAL");
        assert_eq!(inventory(&root2.0), before);
        assert!(
            foreign_bytes.contains(&request_error.retained_candidate.as_ref().unwrap().render())
        );
        assert_counts(&store1, Some(0), 8);
        assert_counts(&store2, Some(0), 8);
        let request = store2.prepare_commitment(own).unwrap();
        store2.commit(&request).unwrap();
    }

    #[test]
    fn changed_request_identity_is_not_an_exact_retransmission() {
        let (root, mut store, mut request, _) = prepared(MEAN, false);
        let before = inventory(&root.0);
        request.identity = "0".repeat(64);
        assert_eq!(
            store.commit(&request).unwrap_err().code,
            "COMMITMENT_REQUEST_BINDING"
        );
        assert_eq!(inventory(&root.0), before);
        assert_counts(&store, Some(0), 8);
        assert_eq!(store.commitment.publication_attempts, 0);
    }

    #[test]
    fn validly_rehashed_changed_request_descriptor_still_lacks_live_intent() {
        let (root, mut store, mut request, _) = prepared(MEAN, false);
        let before = inventory(&root.0);
        let mut descriptor = field(&request.evidence, "descriptor").unwrap().clone();
        set(&mut descriptor, "task_revision", Json::number(99));
        request.evidence = envelope(
            "simlang/commitment/request/v1",
            descriptor,
            MAX_REQUEST_BYTES,
        )
        .unwrap();
        request.identity = text(&request.evidence, "identity").unwrap().to_owned();
        request.plan.request = request.evidence.clone();
        assert_eq!(
            store.commit(&request).unwrap_err().code,
            "COMMITMENT_REQUEST_BINDING"
        );
        assert_eq!(inventory(&root.0), before);
        assert_counts(&store, Some(0), 8);
    }

    #[test]
    fn altered_candidate_or_atomic_index_cannot_match_the_exact_request() {
        for change_candidate in [true, false] {
            let (root, mut store, mut request, _) = prepared(MEAN, false);
            let before = inventory(&root.0);
            if change_candidate {
                set(
                    get_mut(&mut request.plan.candidate, "descriptor"),
                    "scientific_admission",
                    Json::Bool(true),
                );
                request.plan.payload_bytes = request.plan.candidate.render();
            } else {
                set(
                    get_mut(&mut request.plan.cut, "descriptor"),
                    "accepted_index",
                    Json::Array(vec![]),
                );
                request.plan.cut_bytes = request.plan.cut.render();
            }
            assert_eq!(
                store.commit(&request).unwrap_err().code,
                "COMMITMENT_REQUEST_BINDING"
            );
            assert_eq!(inventory(&root.0), before);
            assert_counts(&store, Some(0), 8);
        }
    }

    #[test]
    fn changed_begin_before_admission_preserves_work_and_creates_no_new_files() {
        let (root, mut store, request, _) = prepared(MEAN, false);
        let path = store.path().join("BEGIN.json");
        let bytes = fs::read(&path).unwrap();
        let mut changed = bytes.clone();
        changed[0] ^= 1;
        fs::write(&path, changed).unwrap();
        let before = inventory(&root.0);
        let error = store.commit(&request).unwrap_err();
        assert!(error.code.contains("INTEGRITY"));
        assert_eq!(inventory(&root.0), before);
        assert_counts(&store, Some(0), 8);
        assert_eq!(store.commitment.publication_attempts, 0);
        fs::write(path, bytes).unwrap();
        assert!(store.commit(&request).is_err());
        assert!(store.audit_json().is_err());
    }

    #[test]
    fn preparation_byte_refusal_keeps_candidate_and_prior_work_before_writes() {
        let (root, mut store, candidate, _) = eligible(MEAN, false);
        let before = inventory(&root.0);
        let eligibility_before = candidate.to_json();
        let error = prepare_inner(&mut store, candidate, 0).unwrap_err();
        assert_eq!(error.code, "COMMITMENT_RESOURCE_LIMIT");
        let retained = error.retained_candidate.as_ref().unwrap();
        assert!(eligibility_before.contains(&retained.render()));
        assert!(error.to_json().len() < MAX_DIAGNOSTIC_BYTES);
        assert_eq!(inventory(&root.0), before);
        assert!(!store.commitment.started());
        assert_counts(&store, Some(0), 8);
        store.audit_json().unwrap();
    }

    #[test]
    fn every_prepublication_fault_preserves_staging_without_acceptance_or_retry() {
        for stage in 1..=7 {
            let (root, mut store, request, _) = prepared(MEAN, false);
            let error = commit_inner(&mut store, &request, stage).unwrap_err();
            assert_eq!(error.code, "COMMITMENT_INJECTED_INTERRUPTION");
            assert_counts(&store, Some(0), 8);
            assert_eq!(store.commitment.rename_calls, 0);
            assert!(!store.path().join(COMMIT_FILE).exists());
            assert_eq!(store.commitment.publication_attempts, 1);
            let preserved = inventory(&root.0);
            assert!(store.commit(&request).is_err(), "stage {stage}");
            assert!(store.resolve_commitment(&request).is_err(), "stage {stage}");
            assert_eq!(inventory(&root.0), preserved);
            assert_counts(&store, Some(0), 8);
            assert_eq!(store.commitment.publication_attempts, 1);
        }
    }

    #[test]
    fn a_complete_staged_cut_is_not_accepted_or_adopted_after_external_rename() {
        let (root, mut store, request, _) = prepared(MEAN, false);
        commit_inner(&mut store, &request, 7).unwrap_err();
        assert_eq!(
            fs::read_to_string(store.path().join(PENDING_FILE)).unwrap(),
            request.plan.cut_bytes
        );
        assert_counts(&store, Some(0), 8);
        store.audit_json().unwrap();
        fs::rename(
            store.path().join(PENDING_FILE),
            store.path().join(COMMIT_FILE),
        )
        .unwrap();
        let before = inventory(&root.0);
        assert!(store.resolve_commitment(&request).is_err());
        assert_eq!(inventory(&root.0), before);
        assert!(!store.commitment.rename_completed);
        assert_eq!(store.commitment.rename_calls, 0);
        assert_counts(&store, Some(0), 8);
    }

    #[test]
    fn known_rename_with_unconfirmed_sync_resolves_one_exact_original_cut() {
        let (root, mut store, request, _) = prepared(MEAN, false);
        let error = commit_inner(&mut store, &request, 8).unwrap_err();
        assert!(error.to_json().contains("\"scientific_commits\":null"));
        assert_counts(&store, None, 8);
        assert!(store.commitment.rename_completed);
        assert_eq!(store.commitment.rename_calls, 1);
        assert_eq!(store.commitment.directory_sync_calls, 2);
        let transition = store.commitment.transition.as_ref().unwrap();
        let held_fd = transition.file.as_raw_fd();
        let held_stamp = transition.stamp;
        assert_eq!(transition.name, COMMIT_FILE);
        assert_eq!(Stamp::new(&transition.file.metadata().unwrap()), held_stamp);
        assert!(!store.path().join(PENDING_FILE).exists());
        let before = inventory(&root.0);
        let resolved = store.resolve_commitment(&request).unwrap();
        assert_eq!(resolved.to_json(), request.plan.cut_bytes);
        let transition = store.commitment.transition.as_ref().unwrap();
        assert_eq!(transition.file.as_raw_fd(), held_fd);
        assert_eq!(Stamp::new(&transition.file.metadata().unwrap()), held_stamp);
        assert_eq!(transition.file.metadata().unwrap().nlink(), 1);
        assert_eq!(inventory(&root.0), before);
        assert_eq!(store.commitment.directory_sync_calls, 3);
        assert_eq!(store.commitment.rename_calls, 1);
        assert_eq!(store.commitment.publication_attempts, 1);
        assert_counts(&store, Some(1), 8);
        assert_eq!(
            store.commitment.json().get("hold_reason"),
            Some(&Json::Null)
        );
    }

    #[test]
    fn exact_redelivery_can_resolve_known_rename_without_republishing() {
        let (root, mut store, request, _) = prepared(MEAN, false);
        commit_inner(&mut store, &request, 8).unwrap_err();
        let before = inventory(&root.0);
        let repeated = store.commit(&request).unwrap();
        assert_eq!(repeated.to_json(), request.plan.cut_bytes);
        assert_eq!(inventory(&root.0), before);
        assert_eq!(store.commitment.publication_attempts, 1);
        assert_eq!(store.commitment.rename_calls, 1);
        assert_eq!(store.commitment.directory_sync_calls, 3);
        assert_counts(&store, Some(1), 8);
    }

    #[test]
    fn conservative_pre_call_publication_interruption_cannot_infer_a_commit() {
        let (root, mut store, request, _) = prepared(MEAN, false);
        commit_inner(&mut store, &request, 10).unwrap_err();
        assert_counts(&store, None, 8);
        assert_eq!(store.commitment.rename_calls, 0);
        assert!(!store.commitment.rename_completed);
        assert!(store.path().join(PENDING_FILE).exists());
        assert!(!store.path().join(COMMIT_FILE).exists());
        fs::rename(
            store.path().join(PENDING_FILE),
            store.path().join(COMMIT_FILE),
        )
        .unwrap();
        let before = inventory(&root.0);
        assert!(store.resolve_commitment(&request).is_err());
        assert!(store.commit(&request).is_err());
        assert_eq!(inventory(&root.0), before);
        assert_counts(&store, None, 8);
        assert_eq!(store.commitment.directory_sync_calls, 2);
        assert!(!store.commitment.durable.get());
    }

    #[test]
    fn lost_ack_after_durable_point_retains_acceptance_and_exact_resolution() {
        let (root, mut store, request, _) = prepared(MEAN, false);
        let error = commit_inner(&mut store, &request, 9).unwrap_err();
        assert_eq!(error.code, "COMMITMENT_ACKNOWLEDGEMENT_LOST");
        assert!(error.to_json().contains("\"scientific_commits\":1"));
        assert!(error.to_json().contains("\"attempt_unresolved\":false"));
        assert_counts(&store, Some(1), 8);
        let before = inventory(&root.0);
        let resolved = store.resolve_commitment(&request).unwrap();
        assert_eq!(resolved.to_json(), request.plan.cut_bytes);
        assert_eq!(
            store.commit(&request).unwrap().to_json(),
            resolved.to_json()
        );
        assert_eq!(inventory(&root.0), before);
        assert_eq!(store.commitment.directory_sync_calls, 3);
        assert_eq!(store.commitment.rename_calls, 1);
    }

    #[test]
    fn unwinds_before_publication_hold_work_without_an_acceptance() {
        for stage in [21, 22, 27] {
            let (root, mut store, request, _) = prepared(MEAN, false);
            let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                let _ = commit_inner(&mut store, &request, stage);
            }));
            assert!(result.is_err());
            assert_counts(&store, Some(0), 8);
            let before = inventory(&root.0);
            assert!(store.commit(&request).is_err());
            assert!(store.resolve_commitment(&request).is_err());
            assert_eq!(inventory(&root.0), before);
            assert_eq!(store.commitment.publication_attempts, 1);
        }
    }

    #[test]
    fn unwind_after_known_rename_can_only_resolve_the_original_cut() {
        let (root, mut store, request, _) = prepared(MEAN, false);
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _ = commit_inner(&mut store, &request, 28);
        }));
        assert!(result.is_err());
        assert_counts(&store, None, 8);
        let before = inventory(&root.0);
        assert_eq!(
            store.resolve_commitment(&request).unwrap().to_json(),
            request.plan.cut_bytes
        );
        assert_eq!(inventory(&root.0), before);
        assert_eq!(store.commitment.rename_calls, 1);
        assert_counts(&store, Some(1), 8);
    }

    #[test]
    fn unwind_after_durable_point_does_not_erase_accepted_counters() {
        let (_root, mut store, request, task) = prepared(MEAN, false);
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _ = commit_inner(&mut store, &request, 29);
        }));
        assert!(result.is_err());
        assert_counts(&store, Some(1), 8);
        assert_eq!(
            store.resolve_commitment(&request).unwrap().to_json(),
            request.plan.cut_bytes
        );
        assert_eq!(
            store.begin(&task).unwrap_err().code,
            "OCCURRENCE_FURTHER_DISPATCH_UNAVAILABLE"
        );
    }

    #[test]
    fn postcommit_corruption_holds_current_access_but_preserves_original_commit() {
        for file in [
            "OWNER.json",
            "REGISTRATION.json",
            "BEGIN.json",
            CANDIDATE_FILE,
            COMMIT_FILE,
        ] {
            let (root, mut store, request, task) = prepared(MEAN, false);
            let accepted = store.commit(&request).unwrap().to_json();
            let path = store.path().join(file);
            let bytes = fs::read(&path).unwrap();
            let mut changed = bytes.clone();
            changed[0] ^= 1;
            fs::write(&path, changed).unwrap();
            let before = inventory(&root.0);
            let error = store.resolve_commitment(&request).unwrap_err();
            assert!(error.to_json().contains("\"scientific_commits\":1"));
            assert!(error.to_json().contains("\"attempt_unresolved\":false"));
            assert!(
                error
                    .to_json()
                    .contains("CommittedHistoryCurrentAccessHeld")
            );
            assert_counts(&store, Some(1), 8);
            assert_eq!(
                store.commitment.intent.as_ref().unwrap().cut_bytes,
                accepted
            );
            assert_eq!(inventory(&root.0), before);
            fs::write(path, bytes).unwrap();
            assert!(store.commit(&request).is_err());
            assert!(store.begin(&task).is_err());
            assert!(store.audit_json().is_err());
            assert_counts(&store, Some(1), 8);
        }
    }

    #[test]
    fn altered_published_payload_refuses_same_owner_uncertain_resolution() {
        let (root, mut store, request, _) = prepared(MEAN, false);
        commit_inner(&mut store, &request, 8).unwrap_err();
        let path = store.path().join(CANDIDATE_FILE);
        let mut bytes = fs::read(&path).unwrap();
        bytes[0] ^= 1;
        fs::write(path, bytes).unwrap();
        let before = inventory(&root.0);
        assert!(store.resolve_commitment(&request).is_err());
        assert_eq!(inventory(&root.0), before);
        assert_counts(&store, None, 8);
        assert_eq!(store.commitment.directory_sync_calls, 2);
        assert!(!store.commitment.durable.get());
    }

    #[test]
    fn replaced_inode_or_linked_candidate_refuses_current_authority() {
        for kind in ["replacement", "symlink", "hardlink", "permissions"] {
            let (root, mut store, request, _) = prepared(MEAN, false);
            store.commit(&request).unwrap();
            let path = store.path().join(CANDIDATE_FILE);
            let bytes = fs::read(&path).unwrap();
            match kind {
                "replacement" => {
                    let replacement = store.path().join("replacement");
                    let mut file = create(&replacement).unwrap();
                    file.write_all(&bytes).unwrap();
                    file.sync_all().unwrap();
                    assert_ne!(
                        file.metadata().unwrap().ino(),
                        fs::metadata(&path).unwrap().ino()
                    );
                    fs::rename(replacement, &path).unwrap();
                }
                "symlink" => {
                    let copy = root.0.join("payload-copy");
                    fs::write(&copy, &bytes).unwrap();
                    fs::remove_file(&path).unwrap();
                    symlink(copy, &path).unwrap();
                }
                "hardlink" => {
                    fs::hard_link(&path, root.0.join("payload-link")).unwrap();
                }
                "permissions" => {
                    fs::set_permissions(&path, Permissions::from_mode(0o644)).unwrap();
                }
                _ => unreachable!(),
            }
            let before = inventory(&root.0);
            assert!(store.resolve_commitment(&request).is_err(), "{kind}");
            assert_eq!(inventory(&root.0), before);
            assert_counts(&store, Some(1), 8);
        }
    }

    #[test]
    fn record_specific_limits_keep_large_payloads_without_widening_legacy_records() {
        let root = Root::new();
        let bytes = "x".repeat(3 * 1024 * 1024);
        let path = root.0.join(CANDIDATE_FILE);
        let mut file = create(&path).unwrap();
        file.write_all(bytes.as_bytes()).unwrap();
        file.sync_all().unwrap();
        let record = StoredRecord::capture(
            &root.0,
            CANDIDATE_FILE,
            file,
            bytes.clone(),
            MAX_PAYLOAD_BYTES,
        )
        .unwrap();
        record.verify(&root.0).unwrap();
        assert_eq!(
            StoredRecord::capture(
                &root.0,
                CANDIDATE_FILE,
                record.file.try_clone().unwrap(),
                bytes,
                occurrence::MAX_REGISTRATION_BYTES,
            )
            .unwrap_err()
            .code,
            "COMMITMENT_RESOURCE_LIMIT"
        );
        assert_eq!(occurrence::MAX_REGISTRATION_BYTES, 2 * 1024 * 1024);
    }

    #[test]
    fn complete_serialized_bounds_refuse_without_truncating_payloads_or_indices() {
        for limit in [
            MAX_PAYLOAD_BYTES,
            MAX_REQUEST_BYTES,
            MAX_RECEIPT_BYTES,
            MAX_COMMIT_BYTES,
        ] {
            let exact = Json::string("x".repeat(limit - 2));
            assert_eq!(bounded(&exact, limit).unwrap().len(), limit);
            let oversized = Json::string("x".repeat(limit - 1));
            assert_eq!(
                bounded(&oversized, limit).unwrap_err().code,
                "COMMITMENT_RESOURCE_LIMIT"
            );
        }
        let (_root, mut store, request, _) = prepared(MEAN, false);
        let request_bound = request.plan.request.render().len();
        assert!(build(&request.witness, request_bound - 1).is_err());
        assert_eq!(
            build(&request.witness, request_bound).unwrap().cut,
            request.plan.cut
        );
        store.commit(&request).unwrap();
        assert_counts(&store, Some(1), 8);
    }

    #[test]
    fn refusal_envelope_has_room_for_maximum_candidate_and_duplicated_packet() {
        // Conservative envelope-bound control, not a produced scientific packet.
        let maximum = Json::string("x".repeat(MAX_PAYLOAD_BYTES - 2));
        let mut error = CommitmentError::new("COMMITMENT_RESOURCE_LIMIT", "x".repeat(8192));
        error.retained_candidate = Some(Box::new(maximum.clone()));
        error.invocation_progress = Json::object(vec![
            ("primitive_packet", maximum),
            ("primitive_words_consumed", Json::number(8192)),
        ]);
        error.commitment_progress = State::default().json();
        assert!(error.to_json().len() + 64 * 1024 < MAX_DIAGNOSTIC_BYTES);
        assert_eq!(
            error.retained_candidate.as_ref().unwrap().render().len(),
            MAX_PAYLOAD_BYTES
        );
    }

    #[test]
    fn maximum_source_draw_commit_and_pre_intent_refusal_retain_complete_work() {
        let source = MEAN
            .replace("n : ℕ₊ = 4", "n : ℕ₊ = 4096")
            .replace("replicates = 4", "replicates = 2");
        for refuse in [false, true] {
            let (root, mut store, candidate, _) = eligible(&source, false);
            let before = inventory(&root.0);
            assert_counts(&store, Some(0), 8192);
            assert_eq!(
                store
                    .invocation_progress
                    .json()
                    .get("normal_transform_calls"),
                Some(&Json::number(4096))
            );
            if refuse {
                let error = prepare_inner(&mut store, candidate, 0).unwrap_err();
                assert_eq!(error.code, "COMMITMENT_RESOURCE_LIMIT");
                assert!(error.to_json().len() < MAX_DIAGNOSTIC_BYTES);
                let retained = error.retained_candidate.as_ref().unwrap();
                assert!(retained.render().len() < MAX_PAYLOAD_BYTES);
                assert_eq!(inventory(&root.0), before);
                assert!(!store.commitment.started());
                assert_counts(&store, Some(0), 8192);
            } else {
                let request = store.prepare_commitment(candidate).unwrap();
                let result = store.commit(&request).unwrap();
                assert!(request.plan.payload_bytes.len() <= MAX_PAYLOAD_BYTES);
                assert!(request.to_json().len() <= MAX_REQUEST_BYTES);
                assert!(result.to_json().len() <= MAX_COMMIT_BYTES);
                assert_counts(&store, Some(1), 8192);
                assert_eq!(
                    fs::read_to_string(store.path().join(CANDIDATE_FILE)).unwrap(),
                    request.plan.payload_bytes
                );
            }
        }
    }

    #[test]
    fn nonfirst_scenario_generator_commits_its_own_exact_version() {
        let (_root, mut store, request, task) = prepared(BOTH, true);
        let descriptor = field(&request.evidence, "descriptor").unwrap();
        assert_eq!(field(descriptor, "replicate").unwrap(), &Json::number(4));
        assert_eq!(
            field(descriptor, "task_identity").unwrap(),
            &Json::string(task)
        );
        let result = store.commit(&request).unwrap();
        assert_eq!(result.to_json(), request.plan.cut_bytes);
        assert_counts(&store, Some(1), 16);
    }
    #[test]
    fn retained_generator_handles_reject_equal_byte_recreation_and_preserve_admission() {
        for name in [CANDIDATE_FILE, COMMIT_FILE] {
            let (root, mut store, request, _) = prepared(MEAN, false);
            let accepted = store.commit(&request).unwrap().to_json();
            let path = store.path().join(name);
            let bytes = fs::read(&path).unwrap();
            let record = if name == CANDIDATE_FILE {
                store.commitment.payload.as_ref().unwrap()
            } else {
                store.commitment.transition.as_ref().unwrap()
            };
            let original = record.stamp;
            assert_eq!(Stamp::new(&record.file.metadata().unwrap()), original);
            fs::remove_file(&path).unwrap();
            assert_eq!(record.file.metadata().unwrap().nlink(), 0);
            let mut replacement = create(&path).unwrap();
            replacement.write_all(&bytes).unwrap();
            replacement.sync_all().unwrap();
            drop(replacement);
            assert_eq!(fs::read(&path).unwrap(), bytes);
            assert_eq!(fs::metadata(&path).unwrap().mode() & 0o777, 0o600);
            assert_ne!(Stamp::new(&fs::metadata(&path).unwrap()), original);
            assert_eq!(Stamp::new(&record.file.metadata().unwrap()), original);
            assert_eq!(record.file.metadata().unwrap().nlink(), 0);
            let before = inventory(&root.0);
            let error = store.resolve_commitment(&request).unwrap_err();
            assert_eq!(error.code, "COMMITMENT_RECORD_INTEGRITY");
            assert_eq!(inventory(&root.0), before);
            assert_counts(&store, Some(1), 8);
            assert_eq!(
                store.commitment.intent.as_ref().unwrap().cut_bytes,
                accepted
            );
            assert!(error.to_json().contains("\"attempt_unresolved\":false"));
        }
    }
}
