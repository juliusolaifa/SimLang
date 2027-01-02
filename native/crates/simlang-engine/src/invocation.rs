//! One governed generator invocation after durable BEGIN. Consuming tokens keep
//! the live store borrowed through realization and submission. Eligibility is a
//! historical custody check, not admission, commitment or retry authority.

use crate::exact::Exact;
use crate::frontend::Json;
use crate::identity::{self, CanonicalValue};
use crate::occurrence::{DurableBegin, OccurrenceError, OccurrenceStore};
use crate::{BUILD_COMMIT, VERSION, numerics, ordered_rows, realization, rng};
use std::cell::{Cell, RefCell};

pub const PROFILE_ID: &str = "source-bound-generator-invocation-qualification-v1";
pub const MAX_INVOCATION_BYTES: usize = 2 * 1024 * 1024;
pub const MAX_CANDIDATE_BYTES: usize = 4 * 1024 * 1024;
pub const MAX_ELIGIBILITY_BYTES: usize = 4 * 1024 * 1024;
const TRANSFORM: &str = "normal-cosine-two-word-candidate-v1";

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Phase {
    Dormant,
    Issued,
    Running,
    PacketComplete,
    CandidateReturned,
    Eligible,
    CommitmentUnconfirmed,
    Committed,
    Held,
}
impl Phase {
    fn name(self) -> &'static str {
        match self {
            Self::Dormant => "NotIssued",
            Self::Issued => "InvocationIssued",
            Self::Running => "InvocationRunning",
            Self::PacketComplete => "PrimitivePacketComplete",
            Self::CandidateReturned => "CandidateReturned",
            Self::Eligible => "EligibilityChecked",
            Self::CommitmentUnconfirmed => "CommitmentPublicationUnconfirmed",
            Self::Committed => "GeneratorTaskCommitted",
            Self::Held => "HeldUnresolved",
        }
    }
}

/// Process-local progress never replaces durable attempt history. Before atomic
/// commitment, losing this progress leaves BEGIN unresolved. No progress snapshot
/// confers resumed cursor authority.
#[derive(Debug)]
pub(crate) struct Progress {
    phase: Cell<Phase>,
    words: Cell<Option<usize>>,
    invocations: Cell<usize>,
    transforms: Cell<usize>,
    poisson: Cell<bool>,
    scalar_law: Cell<Option<&'static str>>,
    candidates: Cell<usize>,
    verification_steps: Cell<usize>,
    committed: Cell<bool>,
    commitment_unconfirmed: Cell<bool>,
    invocation_identity: RefCell<Option<String>>,
    candidate_identity: RefCell<Option<String>>,
    packet: RefCell<Option<Json>>,
    reason: RefCell<Option<String>>,
}
impl Default for Progress {
    fn default() -> Self {
        Self {
            phase: Cell::new(Phase::Dormant),
            words: Cell::new(Some(0)),
            invocations: Cell::new(0),
            transforms: Cell::new(0),
            poisson: Cell::new(false),
            scalar_law: Cell::new(None),
            candidates: Cell::new(0),
            verification_steps: Cell::new(0),
            committed: Cell::new(false),
            commitment_unconfirmed: Cell::new(false),
            invocation_identity: RefCell::new(None),
            candidate_identity: RefCell::new(None),
            packet: RefCell::new(None),
            reason: RefCell::new(None),
        }
    }
}
impl Progress {
    pub(crate) fn issued(&self) -> bool {
        self.phase.get() != Phase::Dormant
    }
    pub(crate) fn words_json(&self) -> Json {
        self.words.get().map_or(Json::Null, Json::number)
    }
    pub(crate) fn hold(&self, reason: &str) {
        self.phase.set(Phase::Held);
        if self.reason.borrow().is_none() {
            *self.reason.borrow_mut() = Some(reason.to_owned());
        }
    }
    pub(crate) fn commitment_unconfirmed(&self) {
        self.commitment_unconfirmed.set(true);
        self.phase.set(Phase::CommitmentUnconfirmed);
    }
    pub(crate) fn commitment_recorded(&self) {
        self.committed.set(true);
        self.commitment_unconfirmed.set(false);
        self.phase.set(Phase::Committed);
    }
    fn commitment_count(&self) -> Json {
        if self.committed.get() {
            Json::number(1)
        } else if self.commitment_unconfirmed.get() {
            Json::Null
        } else {
            Json::number(0)
        }
    }
    pub(crate) fn json(&self) -> Json {
        let mut fields = vec![
            ("schema", Json::string("SimLang-Invocation-Progress-v1")),
            (
                "phase",
                Json::string(if self.phase.get() == Phase::Held && self.committed.get() {
                    "CommittedHistoryCurrentAccessHeld"
                } else if self.phase.get() == Phase::Held && self.commitment_unconfirmed.get() {
                    "CommitmentUnconfirmedHeld"
                } else {
                    self.phase.get().name()
                }),
            ),
            ("attempt_unresolved", Json::Bool(!self.committed.get())),
            ("progress_durable", Json::Bool(false)),
            (
                "invocations_issued",
                Json::number(usize::from(self.issued())),
            ),
            ("invocations_started", Json::number(self.invocations.get())),
            ("primitive_words_consumed", self.words_json()),
            (
                "primitive_consumption_known",
                Json::Bool(self.words.get().is_some()),
            ),
            (
                "primitive_words_may_have_been_consumed",
                Json::Bool(self.words.get() != Some(0)),
            ),
            (
                "normal_transform_calls",
                Json::number(if self.poisson.get() || self.scalar_law.get().is_some() {
                    0
                } else {
                    self.transforms.get()
                }),
            ),
            (
                "numeric_candidates_returned",
                Json::number(self.candidates.get()),
            ),
            (
                "verification_primitive_steps",
                Json::number(self.verification_steps.get()),
            ),
            ("verification_transform_calls", Json::number(0)),
            ("method_invocations", Json::number(0)),
            ("scientific_admissions", self.commitment_count()),
            ("scientific_commits", self.commitment_count()),
            ("reports", Json::number(0)),
            ("recovered_executions", Json::number(0)),
            (
                "invocation_identity",
                optional_text(self.invocation_identity.borrow().as_deref()),
            ),
            (
                "candidate_identity",
                optional_text(self.candidate_identity.borrow().as_deref()),
            ),
            (
                "primitive_packet",
                self.packet.borrow().clone().unwrap_or(Json::Null),
            ),
            (
                "hold_reason",
                optional_text(self.reason.borrow().as_deref()),
            ),
            ("production_dispatch_authorized", Json::Bool(false)),
            ("resume_authorized", Json::Bool(false)),
        ];
        if let Some(profile) = self.scalar_law.get() {
            fields.push(("scalar_sampler_profile", Json::string(profile)));
            fields.push((
                "scalar_transform_calls",
                Json::number(self.transforms.get()),
            ));
        }
        fields.push((
            "poisson_inverse_cdf_calls",
            Json::number(if self.poisson.get() {
                self.transforms.get()
            } else {
                0
            }),
        ));
        Json::object(fields)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvocationError {
    pub code: &'static str,
    pub message: String,
    progress: Json,
}
impl InvocationError {
    fn new(code: &'static str, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
            progress: Progress::default().json(),
        }
    }
    fn at(mut self, store: &OccurrenceStore) -> Self {
        self.progress = store.invocation_progress.json();
        self
    }
    pub fn to_json(&self) -> String {
        let scientific_admission = match self.progress.get("scientific_admissions") {
            Some(Json::Number(count)) => Json::Bool(*count > 0),
            _ => Json::Null,
        };
        Json::object(vec![
            (
                "schema",
                Json::string("SimLang-Native-InvocationDiagnostic-v1"),
            ),
            ("status", Json::string("Refused")),
            ("stage", Json::string("governed_generator_invocation")),
            ("code", Json::string(self.code)),
            ("message", Json::string(&self.message)),
            ("store_accessed", Json::Bool(true)),
            ("begin_may_exist", Json::Bool(true)),
            (
                "primitive_words_consumed",
                self.progress
                    .get("primitive_words_consumed")
                    .cloned()
                    .unwrap_or(Json::Null),
            ),
            ("invocation_progress", self.progress.clone()),
            ("scientific_admission", scientific_admission),
            ("scientific_units_committed", Json::number(0)),
            ("production_dispatch_authorized", Json::Bool(false)),
            ("resume_authorized", Json::Bool(false)),
        ])
        .render()
    }
}
impl std::fmt::Display for InvocationError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}
impl std::error::Error for InvocationError {}
impl From<OccurrenceError> for InvocationError {
    fn from(e: OccurrenceError) -> Self {
        Self::new(e.code, e.message)
    }
}
impl From<rng::RngError> for InvocationError {
    fn from(e: rng::RngError) -> Self {
        Self::new(e.code, e.message)
    }
}
impl From<crate::exact::ExactError> for InvocationError {
    fn from(e: crate::exact::ExactError) -> Self {
        Self::new(e.code, e.message)
    }
}
pub type Result<T> = std::result::Result<T, InvocationError>;

fn require(ok: bool, code: &'static str, message: &str) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(InvocationError::new(code, message))
    }
}
fn field<'a>(v: &'a Json, name: &str) -> Result<&'a Json> {
    v.get(name)
        .ok_or_else(|| InvocationError::new("INVOCATION_BINDING", format!("missing field {name}")))
}
fn text<'a>(v: &'a Json, name: &str) -> Result<&'a str> {
    field(v, name)?
        .as_str()
        .ok_or_else(|| InvocationError::new("INVOCATION_BINDING", format!("expected text {name}")))
}
fn count(v: &Json, name: &str) -> Result<usize> {
    field(v, name)?
        .as_number()
        .ok_or_else(|| InvocationError::new("INVOCATION_BINDING", format!("expected count {name}")))
}
fn array<'a>(v: &'a Json, name: &str) -> Result<&'a [Json]> {
    field(v, name)?
        .as_array()
        .ok_or_else(|| InvocationError::new("INVOCATION_BINDING", format!("expected array {name}")))
}
fn optional_text(v: Option<&str>) -> Json {
    v.map_or(Json::Null, Json::string)
}
fn word_array(v: &[u32]) -> Json {
    Json::Array(v.iter().map(|x| Json::number(*x as usize)).collect())
}
fn bits(v: f64) -> String {
    format!("{:016x}", v.to_bits())
}
fn bit_array(v: &[f64]) -> Json {
    Json::Array(v.iter().map(|x| Json::string(bits(*x))).collect())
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
fn envelope(domain: &str, descriptor: Json, limit: usize) -> Result<Json> {
    let id = identity::identify(domain, &canonical(&descriptor))
        .map_err(|e| InvocationError::new(e.code, e.message))?
        .sha256;
    let value = Json::object(vec![
        ("identity", Json::string(id)),
        ("descriptor", descriptor),
    ]);
    require(
        value.render().len() <= limit,
        "INVOCATION_RESOURCE_LIMIT",
        "complete invocation evidence exceeds its byte bound",
    )?;
    Ok(value)
}

/// Constructed only by the live occurrence gate, never by an evidence importer.
#[derive(Debug, Clone)]
pub(crate) struct Source {
    pub(crate) preparation: std::sync::Arc<Json>,
    pub(crate) registration_identity: String,
    pub(crate) root_identity: String,
    pub(crate) begin: Json,
    pub(crate) task: Json,
    pub(crate) registry: rng::Registry,
    pub(crate) begin_ordinal: usize,
    pub(crate) record_prefix: String,
    pub(crate) serial_context: Option<Json>,
}
#[derive(Debug, Clone, PartialEq, Eq)]
enum Sampling {
    Normal { mean: Exact, variance: Exact },
    Rows(ordered_rows::RowLaw),
    Scalar(crate::probability::ScalarLaw),
}

impl Sampling {
    fn words_per_row(&self) -> usize {
        match self {
            Self::Normal { .. } => 2,
            Self::Rows(law) => law.words_per_row(),
            Self::Scalar(law) => law.words_per_observation(),
        }
    }

    fn contract(&self) -> &'static str {
        match self {
            Self::Normal { .. } => TRANSFORM,
            Self::Rows(_) => ordered_rows::EFFECT,
            Self::Scalar(law) => law.contract(),
        }
    }

    fn profile(&self) -> (&'static str, &'static str) {
        match self {
            Self::Normal { .. } => ("normal_profile", numerics::NORMAL_PROFILE_ID),
            Self::Rows(_) => ("row_sampling_profile", ordered_rows::PROFILE),
            Self::Scalar(law) => ("scalar_sampling_profile", law.contract()),
        }
    }

    fn account_family(&self, progress: &Progress) {
        progress
            .poisson
            .set(matches!(self, Self::Rows(law) if law.words_per_row() == 1));
        progress.scalar_law.set(match self {
            Self::Scalar(law) => Some(law.contract()),
            _ => None,
        });
    }
    fn sample(
        &self,
        n: usize,
        row: usize,
        batch: &rng::PrimitiveBatch,
    ) -> std::result::Result<f64, &'static str> {
        let start = row * self.words_per_row();
        match self {
            Self::Normal { mean, variance } => numerics::normal(
                realization::exact_to_binary64(mean),
                realization::exact_to_binary64(variance),
                batch.uniforms[start],
                batch.uniforms[start + 1],
            )
            .map_err(|error| error.code),
            Self::Rows(law) => {
                law.sample(n, row, &batch.uniforms[start..], &batch.numerators[start..])
            }
            Self::Scalar(law) => {
                law.sample((self.words_per_row() != 0).then(|| batch.numerators[start]))
            }
        }
    }
}

#[derive(Debug, Clone)]
struct Context {
    source: Source,
    cursor: rng::Cursor,
    sampling: Sampling,
    count: usize,
    identity: String,
    evidence: Json,
}

fn context_fields(source: &Source) -> Result<(Json, rng::Cursor, Sampling, usize)> {
    let preparation = field(&source.preparation, "descriptor")?;
    let task = field(&source.task, "descriptor")?;
    let begin = field(&source.begin, "descriptor")?;
    let generator = field(&source.task, "generator_parameters")?;
    let effect = field(field(&source.task, "effect")?, "descriptor")?;
    let node = field(task, "node")?;
    let scalar = crate::probability::ScalarLaw::decode(generator);
    let operation = text(task, "operation")?;
    require(
        (matches!(
            (operation, text(generator, "law")?),
            ("Normal.sample", "Normal") | (ordered_rows::OPERATION, ordered_rows::LAW)
        ) || scalar
            .as_ref()
            .is_some_and(|law| law.family.operation() == operation))
            && field(&source.task, "begin_eligible")? == &Json::Bool(true),
        "INVOCATION_TASK_PROFILE",
        "only the exact registered and eligible generator is supported",
    )?;
    require(
        text(begin, "task_identity")? == text(&source.task, "identity")?
            && field(begin, "task")? == &source.task
            && text(begin, "registration_identity")? == source.registration_identity
            && text(begin, "preparation_identity")? == text(&source.preparation, "identity")?
            && count(begin, "epoch")? == 1
            && count(begin, "generation")? == 1
            && count(begin, "attempt")? == 1
            && count(begin, "event_ordinal")? == source.begin_ordinal
            && begin.get("serial_context") == source.serial_context.as_ref(),
        "INVOCATION_BEGIN_BINDING",
        "exact BEGIN task, registration and initial attempt must match",
    )?;
    require(
        text(preparation, "engine_build")? == BUILD_COMMIT
            && text(preparation, "engine_version")? == VERSION
            && text(preparation, "numerical_profile")? == realization::PROFILE_ID
            && text(preparation, "conversion_profile")? == realization::CONVERSION_PROFILE,
        "INVOCATION_PROFILE",
        "current qualified engine and numerical profiles must match",
    )?;
    let n = count(generator, "count")?;
    require(
        (1..=4096).contains(&n),
        "INVOCATION_RESOURCE_LIMIT",
        "generator extent must be in 1..4096",
    )?;
    let sampling = if text(generator, "law")? == ordered_rows::LAW {
        Sampling::Rows(ordered_rows::RowLaw::decode(generator).ok_or_else(|| {
            InvocationError::new(
                "INVOCATION_ROW_PROFILE",
                "ordered row parameters differ from the approved profile",
            )
        })?)
    } else if let Some(law) = scalar {
        Sampling::Scalar(law)
    } else {
        let mean = Exact::parse(text(generator, "mean")?)?;
        let variance = Exact::parse(text(generator, "variance")?)?;
        let m = realization::exact_to_binary64(&mean);
        let v = realization::exact_to_binary64(&variance);
        require(
            m.is_finite()
                && m.abs() <= numerics::NORMAL_MAX_ABS_MEAN
                && (numerics::NORMAL_MIN_VARIANCE..=numerics::NORMAL_MAX_VARIANCE).contains(&v),
            "INVOCATION_NORMAL_PROFILE",
            "source parameters exceed the qualified Normal profile",
        )?;
        Sampling::Normal { mean, variance }
    };
    let words = n * sampling.words_per_row();
    let contract = sampling.contract();
    let profile = sampling.profile();
    require(
        text(generator, "words_per_unit")? == words.to_string(),
        "INVOCATION_ASSIGNMENT",
        "primitive budget differs from the source word obligation",
    )?;
    let outputs = array(node, "outputs")?;
    require(
        outputs.len() == 1
            && text(&outputs[0], "name")? == text(generator, "name")?
            && text(task, "logical_node")? == text(generator, "producer")?,
        "INVOCATION_PORT",
        "exact registered generator output is required",
    )?;
    let ty = field(&outputs[0], "type")?;
    let domain = match &sampling {
        Sampling::Scalar(law) => law.family.result_domain(),
        _ => "Real",
    };
    let carrier = if domain == "Natural" {
        "exact_integer"
    } else {
        "real"
    };
    require(
        text(ty, "kind")? == "ordinary"
            && text(ty, "carrier")? == carrier
            && text(ty, "domain")? == domain
            && field(ty, "target")? == &Json::Null
            && field(ty, "shape")? == &Json::Array(vec![Json::number(n)]),
        "INVOCATION_PORT",
        "registered result must be the exact real-vector generator port",
    )?;
    let slot = count(effect, "slot")?;
    let record = source.registry.records.get(slot).ok_or_else(|| {
        InvocationError::new("INVOCATION_ASSIGNMENT", "registered slot is absent")
    })?;
    let cursor = rng::open(
        &source.registry,
        &record.request.address,
        &record.request.contract,
    )?;
    require(
        record.slot as usize == slot
            && record.request.budget as usize == words
            && record.request.contract == contract
            && text(effect, "contract")? == contract
            && count(effect, "budget")? == words
            && count(effect, "cursor_used")? == 0
            && count(effect, "primitive_words_consumed")? == 0
            && field(effect, "cursor_start")? == &word_array(&cursor.state.words)
            && text(effect, "address_token")? == record.request.address.token()?
            && text(effect, "namespace")? == source.registry.config.namespace
            && count(effect, "seed")? == source.registry.config.seed as usize
            && count(effect, "capacity")? == source.registry.config.capacity as usize
            && text(effect, "scenario")? == text(task, "scenario")?
            && text(effect, "scenario_name")? == record.request.address.scenario
            && count(effect, "replicate")? == count(task, "replicate")?
            && count(effect, "replicate")? == record.request.address.replicate as usize
            && text(effect, "role")? == "data"
            && record.request.address.role == "data"
            && text(effect, "component")? == record.request.address.component
            && array(effect, "path")?.is_empty()
            && record.request.address.path.is_empty()
            && text(effect, "backend")? == rng::REFERENCE_BACKEND
            && text(effect, "allocator")? == rng::REFERENCE_ALLOCATOR,
        "INVOCATION_ASSIGNMENT",
        "registered effect, logical address, primitive budget or initial cursor differs",
    )?;
    let mut fields = vec![
        (
            "schema",
            Json::string("SimLang-ScopedGeneratorInvocation-v1"),
        ),
        ("profile", Json::string(PROFILE_ID)),
        ("authority", Json::string("opaque_live_begin_consumption")),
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
        ("task_identity", field(&source.task, "identity")?.clone()),
        ("task", source.task.clone()),
        ("epoch", Json::number(1)),
        ("generation", Json::number(1)),
        ("attempt", Json::number(1)),
        ("begin_event_ordinal", Json::number(source.begin_ordinal)),
        ("result_port", outputs[0].clone()),
        ("primitive_budget", Json::number(words)),
        ("primitive_words_consumed", Json::number(0)),
        ("scientific_admission", Json::Bool(false)),
        ("scientific_units_committed", Json::number(0)),
        ("accepted_parent_authority", Json::Bool(false)),
        ("production_dispatch_authorized", Json::Bool(false)),
        ("resume_authorized", Json::Bool(false)),
    ];
    let provenance = match &sampling {
        Sampling::Normal { mean, variance } => vec![
            (
                "mean_binary64",
                Json::string(bits(realization::exact_to_binary64(mean))),
            ),
            (
                "variance_binary64",
                Json::string(bits(realization::exact_to_binary64(variance))),
            ),
            (profile.0, Json::string(profile.1)),
        ],
        Sampling::Rows(_) => vec![
            ("ordered_row_parameters", generator.clone()),
            (profile.0, Json::string(profile.1)),
        ],
        Sampling::Scalar(_) => vec![
            ("scalar_law_parameters", generator.clone()),
            (profile.0, Json::string(profile.1)),
        ],
    };
    let budget_position = fields
        .iter()
        .position(|(key, _)| *key == "primitive_budget")
        .expect("budget field");
    fields.splice(budget_position..budget_position, provenance);
    for name in [
        "source",
        "scientific_plan",
        "execution_request",
        "report_request",
        "source_inspection_binding",
        "occurrence_label",
        "engine_version",
        "engine_build",
        "reference_commit",
        "book_commit",
        "numerical_profile",
        "conversion_profile",
        "backend",
        "workers",
        "source_store_request",
        "store_mapping",
        "store_profile",
    ] {
        fields.push((name, field(preparation, name)?.clone()));
    }
    Ok((
        envelope(
            "simlang/invocation/scoped/v1",
            Json::object(fields),
            MAX_INVOCATION_BYTES,
        )?,
        cursor,
        sampling,
        n,
    ))
}
impl Context {
    fn words(&self) -> usize {
        self.count * self.sampling.words_per_row()
    }
    fn new(source: Source) -> Result<Self> {
        let (evidence, cursor, sampling, count) = context_fields(&source)?;
        let identity = text(&evidence, "identity")?.to_owned();
        Ok(Self {
            source,
            cursor,
            sampling,
            count,
            identity,
            evidence,
        })
    }
    fn validate(&self) -> Result<()> {
        let (evidence, cursor, sampling, count) = context_fields(&self.source)?;
        require(
            self.evidence == evidence
                && self.cursor == cursor
                && self.sampling == sampling
                && self.count == count
                && self.identity == text(&evidence, "identity")?,
            "INVOCATION_SNAPSHOT",
            "immutable invocation snapshot does not match trusted source and assignment",
        )
    }
}

fn packet(context: &Context, batch: &rng::PrimitiveBatch) -> Result<Json> {
    let effect = field(&context.source.task, "effect")?;
    envelope(
        "simlang/invocation/primitive-packet/v1",
        Json::object(vec![
            (
                "schema",
                Json::string("SimLang-Invocation-PrimitivePacket-v1"),
            ),
            ("invocation_identity", Json::string(&context.identity)),
            ("effect_identity", field(effect, "identity")?.clone()),
            (
                "task_identity",
                field(&context.source.task, "identity")?.clone(),
            ),
            (
                "begin_identity",
                field(&context.source.begin, "identity")?.clone(),
            ),
            (
                "address_token",
                Json::string(context.cursor.record.request.address.token()?),
            ),
            ("slot", Json::number(context.cursor.record.slot as usize)),
            ("seed", Json::number(context.cursor.config.seed as usize)),
            (
                "budget",
                Json::number(context.cursor.record.request.budget as usize),
            ),
            ("contract", Json::string(context.sampling.contract())),
            ("backend", Json::string(rng::REFERENCE_BACKEND)),
            ("allocator", Json::string(rng::REFERENCE_ALLOCATOR)),
            ("start", word_array(&context.cursor.state.words)),
            ("end", word_array(&batch.cursor.state.words)),
            ("numerators", word_array(&batch.numerators)),
            ("uniform_bits", bit_array(&batch.uniforms)),
            ("steps", Json::number(batch.primitive_steps as usize)),
            ("offset_start", Json::number(context.cursor.used as usize)),
            ("offset_end", Json::number(batch.cursor.used as usize)),
            ("complete", Json::Bool(true)),
            ("production_cursor_ownership", Json::Bool(false)),
        ]),
        MAX_CANDIDATE_BYTES,
    )
}
#[derive(Debug, Clone)]
struct Payload {
    batch: rng::PrimitiveBatch,
    sample: std::result::Result<Vec<f64>, String>,
}
fn candidate_evidence(
    context: &Context,
    primitive: Json,
    value_bits: Json,
    code: Json,
    available: bool,
) -> Result<Json> {
    let task = field(&context.source.task, "descriptor")?;
    let declared = &array(field(task, "node")?, "outputs")?[0];
    let output = envelope(
        "simlang/invocation/result-port/v1",
        Json::object(vec![
            ("schema", Json::string("SimLang-GeneratorCandidate-Port-v1")),
            (
                "task_identity",
                field(&context.source.task, "identity")?.clone(),
            ),
            ("producer", field(task, "logical_node")?.clone()),
            ("name", field(declared, "name")?.clone()),
            ("type", field(declared, "type")?.clone()),
            ("count", Json::number(context.count)),
            (
                "status",
                Json::string(if available {
                    "Available"
                } else {
                    "NumericalUnavailable"
                }),
            ),
            ("code", code),
            ("value_bits", value_bits),
            ("primitive_identity", field(&primitive, "identity")?.clone()),
            (
                context.sampling.profile().0,
                Json::string(context.sampling.profile().1),
            ),
            (
                "transformation_profile",
                Json::string(context.sampling.contract()),
            ),
            (
                "source_generator_type",
                field(field(&context.source.task, "generator_parameters")?, "type")?.clone(),
            ),
            ("origin", Json::string("governed_generator_invocation")),
            ("observed_projection", Json::Bool(false)),
            ("accepted_parent_authority", Json::Bool(false)),
        ]),
        MAX_CANDIDATE_BYTES,
    )?;
    envelope(
        "simlang/invocation/generator-candidate/v1",
        Json::object(vec![
            (
                "schema",
                Json::string("SimLang-GovernedGeneratorCandidate-v1"),
            ),
            ("profile", Json::string(PROFILE_ID)),
            ("invocation_identity", Json::string(&context.identity)),
            ("invocation", context.evidence.clone()),
            (
                "begin_identity",
                field(&context.source.begin, "identity")?.clone(),
            ),
            (
                "registration_identity",
                Json::string(&context.source.registration_identity),
            ),
            (
                "task_identity",
                field(&context.source.task, "identity")?.clone(),
            ),
            ("primitive_packet", primitive),
            ("outputs", Json::Array(vec![output])),
            ("primitive_words_consumed", Json::number(context.words())),
            ("numeric_candidates", Json::number(1)),
            ("method_invocations", Json::number(0)),
            ("scientific_admission", Json::Bool(false)),
            ("scientific_units_committed", Json::number(0)),
            ("production_dispatch_authorized", Json::Bool(false)),
            ("accepted_parent_authority", Json::Bool(false)),
            ("public_release_authorized", Json::Bool(false)),
            ("attempt_unresolved", Json::Bool(true)),
        ]),
        MAX_CANDIDATE_BYTES,
    )
}
fn make_candidate(context: &Context, payload: &Payload) -> Result<Json> {
    let batch = &payload.batch;
    require(
        batch.primitive_steps as usize == context.words()
            && batch.numerators.len() == context.words()
            && batch.uniforms.len() == context.words()
            && batch.cursor.used as usize == context.words()
            && batch.cursor.record == context.cursor.record
            && batch.cursor.config == context.cursor.config
            && batch.cursor.reference_backend == context.cursor.reference_backend,
        "INVOCATION_PACKET",
        "returned typed primitive packet has an incompatible extent or successor",
    )?;
    if let Ok(sample) = &payload.sample {
        require(
            sample.len() == context.count
                && sample
                    .iter()
                    .all(|x| x.is_finite() && x.to_bits() != (-0.0_f64).to_bits()),
            "INVOCATION_PORT",
            "available result must match the exact finite real-vector output type",
        )?;
    }
    candidate_evidence(
        context,
        packet(context, batch)?,
        payload.sample.as_ref().map_or(Json::Null, |x| bit_array(x)),
        payload
            .sample
            .as_ref()
            .err()
            .map_or(Json::Null, Json::string),
        payload.sample.is_ok(),
    )
}
fn eligibility_evidence(context: &Context, candidate: Json) -> Result<Json> {
    envelope(
        "simlang/invocation/eligibility/v1",
        Json::object(vec![
            (
                "schema",
                Json::string("SimLang-GeneratorCandidateEligibility-v1"),
            ),
            ("status", Json::string("EligibleCandidateAtCheckedLiveCut")),
            ("profile", Json::string(PROFILE_ID)),
            ("candidate_identity", field(&candidate, "identity")?.clone()),
            ("candidate", candidate),
            ("invocation_identity", Json::string(&context.identity)),
            (
                "begin_identity",
                field(&context.source.begin, "identity")?.clone(),
            ),
            (
                "registration_identity",
                Json::string(&context.source.registration_identity),
            ),
            (
                "root_reservation_identity",
                Json::string(&context.source.root_identity),
            ),
            (
                "checked_event_ordinal",
                Json::number(context.source.begin_ordinal),
            ),
            (
                "eligibility_basis",
                Json::string(
                    "qualified_internal_construction_private_candidate_seal_and_exact_live_context",
                ),
            ),
            ("historical_snapshot_only", Json::Bool(true)),
            ("current_applicability_authority", Json::Bool(false)),
            ("independent_numerical_verification", Json::Bool(false)),
            ("verification_primitive_steps", Json::number(0)),
            ("verification_transform_calls", Json::number(0)),
            ("scientific_admission", Json::Bool(false)),
            ("scientific_units_committed", Json::number(0)),
            ("accepted_parent_authority", Json::Bool(false)),
            ("production_dispatch_authorized", Json::Bool(false)),
            ("public_release_authorized", Json::Bool(false)),
            ("resume_authorized", Json::Bool(false)),
            ("attempt_unresolved", Json::Bool(true)),
            ("eligibility_receipt_durable", Json::Bool(false)),
        ]),
        MAX_ELIGIBILITY_BYTES,
    )
}
fn preflight(context: &Context) -> Result<()> {
    let count = context.words();
    let mut successor = context.cursor.clone();
    successor.used = count as u32;
    // Maximum-width byte templates only: never sent to RNG or numerical code.
    successor.state.words = [u32::MAX; 6];
    let batch = rng::PrimitiveBatch {
        numerators: vec![u32::MAX; count],
        uniforms: vec![f64::MAX; count],
        primitive_steps: count as u32,
        cursor: successor,
    };
    let primitive = packet(context, &batch)?;
    let values = Json::Array(vec![Json::string("ffffffffffffffff"); context.count]);
    let candidate = candidate_evidence(
        context,
        primitive,
        values,
        Json::string("X".repeat(128)),
        false,
    )?;
    eligibility_evidence(context, candidate)?;
    Ok(())
}

/// The live owner remains borrowed until this token is consumed or abandoned.
#[derive(Debug)]
pub struct ScopedInvocation<'a> {
    store: Option<&'a mut OccurrenceStore>,
    context: Option<Context>,
}
impl ScopedInvocation<'_> {
    pub fn identity(&self) -> &str {
        &self.context.as_ref().expect("live token").identity
    }
    pub fn to_json(&self) -> String {
        self.context.as_ref().expect("live token").evidence.render()
    }
    pub fn audit_json(&self) -> std::result::Result<String, OccurrenceError> {
        self.store.as_ref().expect("live token").audit_json()
    }
}
impl Drop for ScopedInvocation<'_> {
    fn drop(&mut self) {
        if let Some(s) = &self.store {
            s.invocation_progress
                .hold("InvocationDroppedBeforeRealization");
        }
    }
}
pub(crate) fn prepare(
    store: &mut OccurrenceStore,
    begin: DurableBegin,
) -> Result<ScopedInvocation<'_>> {
    let result = (|| {
        require(
            !store.invocation_progress.issued(),
            "INVOCATION_ALREADY_ISSUED",
            "the attempt already issued its single invocation",
        )?;
        let context = Context::new(store.invocation_source(&begin)?)?;
        preflight(&context)?;
        store.recheck_invocation(&context.source)?;
        Ok(context)
    })();
    let context = result.map_err(|e: InvocationError| e.at(store))?;
    store.invocation_progress.phase.set(Phase::Issued);
    *store.invocation_progress.invocation_identity.borrow_mut() = Some(context.identity.clone());
    Ok(ScopedInvocation {
        store: Some(store),
        context: Some(context),
    })
}
struct RunGuard<'a> {
    store: Option<&'a mut OccurrenceStore>,
}
impl<'a> RunGuard<'a> {
    fn new(store: &'a mut OccurrenceStore) -> Self {
        Self { store: Some(store) }
    }
    fn store(&self) -> &OccurrenceStore {
        self.store.as_ref().expect("live guard")
    }
    fn release(mut self) -> &'a mut OccurrenceStore {
        self.store.take().expect("live guard")
    }
    fn refuse(&self, e: InvocationError) -> InvocationError {
        self.store().invocation_progress.hold(e.code);
        e.at(self.store())
    }
}
impl Drop for RunGuard<'_> {
    fn drop(&mut self) {
        if let Some(s) = &self.store {
            s.invocation_progress.hold("InvocationInterruptedOrUnwound");
        }
    }
}
impl<'a> ScopedInvocation<'a> {
    pub fn realize(self) -> Result<GeneratorCandidate<'a>> {
        self.realize_inner(0)
    }
    fn realize_inner(mut self, fault_stage: u8) -> Result<GeneratorCandidate<'a>> {
        let context = self.context.take().expect("live token");
        let guard = RunGuard::new(self.store.take().expect("live token"));
        let result = (|| {
            require(
                guard.store().invocation_progress.phase.get() == Phase::Issued
                    && guard
                        .store()
                        .invocation_progress
                        .invocation_identity
                        .borrow()
                        .as_deref()
                        == Some(&context.identity),
                "INVOCATION_STATE",
                "live single-use invocation is not eligible to run",
            )?;
            guard.store().recheck_invocation(&context.source)?;
            context.validate()?;
            rng::check_cursor(&context.source.registry, &context.cursor)?;
            require(
                context.cursor.used == 0
                    && context.cursor.record.request.budget as usize == context.words(),
                "INVOCATION_BUDGET",
                "complete initial primitive reservation is required",
            )?;
            fault(fault_stage, 1)?;
            let progress = &guard.store().invocation_progress;
            // Irreversible entry precedes every possible scientific primitive.
            progress.phase.set(Phase::Running);
            progress.invocations.set(1);
            context.sampling.account_family(progress);
            progress.words.set((context.words() == 0).then_some(0));
            fault(fault_stage, 2)?;
            let batch = rng::draw(
                &context.source.registry,
                &context.cursor,
                context.cursor.record.request.budget,
            )?;
            progress.words.set(Some(batch.primitive_steps as usize));
            progress.phase.set(Phase::PacketComplete);
            *progress.packet.borrow_mut() = Some(packet(&context, &batch)?);
            fault(fault_stage, 3)?;
            let mut values = Vec::with_capacity(context.count);
            let mut failure = None;
            for row in 0..context.count {
                #[cfg(test)]
                if fault_stage == 5 && progress.transforms.get() == 1 {
                    failure = Some("TEST_ONLY_NUMERICAL_UNAVAILABILITY".to_owned());
                    break;
                }
                progress.transforms.set(progress.transforms.get() + 1);
                match context.sampling.sample(context.count, row, &batch) {
                    Ok(value) => values.push(value),
                    Err(code) => {
                        failure = Some(code.to_owned());
                        break;
                    }
                }
            }
            let payload = Payload {
                batch,
                sample: failure.map_or(Ok(values), Err),
            };
            let evidence = make_candidate(&context, &payload)?;
            let identity = text(&evidence, "identity")?.to_owned();
            *progress.candidate_identity.borrow_mut() = Some(identity.clone());
            fault(fault_stage, 4)?;
            progress.candidates.set(1);
            progress.phase.set(Phase::CandidateReturned);
            Ok((payload, evidence, identity))
        })();
        let (payload, evidence, identity) = result.map_err(|e| guard.refuse(e))?;
        Ok(GeneratorCandidate {
            store: Some(guard.release()),
            context: Some(context),
            payload,
            evidence,
            identity,
        })
    }
}
fn fault(selected: u8, point: u8) -> Result<()> {
    #[cfg(test)]
    if selected == point {
        if selected == 2 {
            panic!("test-only interruption at unconfirmed primitive consumption");
        }
        return Err(InvocationError::new(
            "INVOCATION_INJECTED_INTERRUPTION",
            "test-only bounded invocation interruption",
        ));
    }
    #[cfg(not(test))]
    let _ = (selected, point);
    Ok(())
}

/// Typed, internally created candidate. No constructor, importer or Clone lets
/// external data acquire a candidate's private production seal.
#[derive(Debug)]
pub struct GeneratorCandidate<'a> {
    store: Option<&'a mut OccurrenceStore>,
    context: Option<Context>,
    payload: Payload,
    evidence: Json,
    identity: String,
}
impl GeneratorCandidate<'_> {
    pub fn identity(&self) -> &str {
        &self.identity
    }
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
    pub fn audit_json(&self) -> std::result::Result<String, OccurrenceError> {
        self.store.as_ref().expect("live candidate").audit_json()
    }
    pub fn check_eligibility(mut self) -> Result<EligibleGeneratorCandidate> {
        let guard = RunGuard::new(self.store.take().expect("live candidate"));
        let context = self.context.as_ref().expect("live candidate");
        let result = (|| {
            let p = &guard.store().invocation_progress;
            require(
                p.phase.get() == Phase::CandidateReturned
                    && p.invocation_identity.borrow().as_deref() == Some(&context.identity)
                    && p.candidate_identity.borrow().as_deref() == Some(&self.identity),
                "INVOCATION_CANDIDATE_SEAL",
                "candidate does not match the private in-process production seal",
            )?;
            guard.store().recheck_invocation(&context.source)?;
            context.validate()?;
            let expected = make_candidate(context, &self.payload)?;
            require(
                expected == self.evidence
                    && text(&expected, "identity")? == self.identity
                    && p.packet.borrow().as_ref()
                        == Some(field(field(&expected, "descriptor")?, "primitive_packet")?)
                    && p.words.get() == Some(context.words())
                    && p.invocations.get() == 1
                    && p.candidates.get() == 1,
                "INVOCATION_CANDIDATE_CORRESPONDENCE",
                "candidate packet, payload, type or bound context differs from trusted construction",
            )?;
            let evidence = eligibility_evidence(context, self.evidence.clone())?;
            let identity = text(&evidence, "identity")?.to_owned();
            p.phase.set(Phase::Eligible);
            Ok(EligibleGeneratorCandidate {
                identity,
                evidence,
                context: context.clone(),
                payload: self.payload.clone(),
                candidate: self.evidence.clone(),
            })
        })();
        let eligible = result.map_err(|e| guard.refuse(e))?;
        let _ = guard.release();
        Ok(eligible)
    }
}
impl Drop for GeneratorCandidate<'_> {
    fn drop(&mut self) {
        if let Some(s) = &self.store {
            s.invocation_progress
                .hold("CandidateDroppedBeforeEligibility");
        }
    }
}
/// Historical evidence of scoped custody eligibility at the checked BEGIN cut.
/// It supplies no accepted parent, admission, commitment or current-cut promise.
#[derive(Debug)]
pub struct EligibleGeneratorCandidate {
    identity: String,
    evidence: Json,
    context: Context,
    payload: Payload,
    candidate: Json,
}
impl EligibleGeneratorCandidate {
    pub fn identity(&self) -> &str {
        &self.identity
    }
    pub fn to_json(&self) -> String {
        self.evidence.render()
    }
    pub(crate) fn into_admission_witness(self) -> AdmissionWitness {
        AdmissionWitness {
            context: self.context,
            payload: self.payload,
            candidate: self.candidate,
            eligibility: self.evidence,
        }
    }
}

/// Private typed construction retained across the historical eligibility boundary.
/// Only the commitment service can use this witness, after a fresh live check.
#[derive(Debug, Clone)]
pub(crate) struct AdmissionWitness {
    context: Context,
    payload: Payload,
    candidate: Json,
    eligibility: Json,
}
impl AdmissionWitness {
    pub(crate) fn sample(&self) -> std::result::Result<Vec<f64>, String> {
        self.payload.sample.clone()
    }
    pub(crate) fn candidate(&self) -> &Json {
        &self.candidate
    }
    pub(crate) fn eligibility(&self) -> &Json {
        &self.eligibility
    }
    pub(crate) fn source(&self) -> &Source {
        &self.context.source
    }
    pub(crate) fn validate(&self, store: &OccurrenceStore, new_admission: bool) -> Result<()> {
        let progress = &store.invocation_progress;
        require(
            (!new_admission || progress.phase.get() == Phase::Eligible)
                && progress.invocation_identity.borrow().as_deref() == Some(&self.context.identity)
                && progress.candidate_identity.borrow().as_deref()
                    == Some(text(&self.candidate, "identity")?),
            "COMMITMENT_CANDIDATE_SEAL",
            "commitment must retain the exact private generator construction seal",
        )?;
        store.recheck_commitment_source(&self.context.source)?;
        self.context.validate()?;
        require(
            make_candidate(&self.context, &self.payload)? == self.candidate
                && eligibility_evidence(&self.context, self.candidate.clone())? == self.eligibility
                && progress.words.get() == Some(self.context.words())
                && progress.invocations.get() == 1
                && progress.candidates.get() == 1
                && progress.packet.borrow().as_ref()
                    == Some(field(
                        field(&self.candidate, "descriptor")?,
                        "primitive_packet",
                    )?),
            "COMMITMENT_CANDIDATE_CORRESPONDENCE",
            "retained candidate, typed payload, packet or eligibility differs from trusted construction",
        )?;
        if let Err(reason) = &self.payload.sample {
            require(
                !reason.is_empty(),
                "COMMITMENT_UNAVAILABLE_REASON",
                "an admitted unavailable port requires its actual numerical reason",
            )?;
        }
        Ok(())
    }
}

pub(crate) fn restore_admitted(
    store: &mut OccurrenceStore,
    source: Source,
    retained: &Json,
) -> Result<(AdmissionWitness, String, String)> {
    let context = Context::new(source)?;
    let descriptor = field(retained, "descriptor")?;
    let packet = field(descriptor, "primitive_packet")?;
    let pd = field(packet, "descriptor")?;
    let numerators: Vec<u32> = array(pd, "numerators")?
        .iter()
        .map(|x| {
            x.as_number()
                .and_then(|n| u32::try_from(n).ok())
                .filter(|n| *n > 0 && *n <= rng::MODULI[0])
                .ok_or_else(|| {
                    InvocationError::new(
                        "RECOVERY_PRIMITIVE_PACKET",
                        "invalid retained primitive numerator",
                    )
                })
        })
        .collect::<Result<_>>()?;
    let uniforms = numerators
        .iter()
        .map(|n| f64::from(*n) * f64::from_bits(rng::UNIFORM_MULTIPLIER_BITS))
        .collect();
    let steps = (context.words()) as u32;
    let cursor = rng::cursor_at(
        &context.source.registry,
        &context.cursor.record.request.address,
        &context.cursor.record.request.contract,
        steps,
    )?;
    // Pure verification of retained numerator evidence. No stream is
    // dispatched or advanced in the recovered execution owner.
    let mut state = context.cursor.state.clone();
    for numerator in &numerators {
        let evidence = rng::step(&state)?;
        require(
            evidence.numerator == *numerator,
            "RECOVERY_PRIMITIVE_PACKET",
            "retained primitive numerator is inconsistent with the registered stream",
        )?;
        state = evidence.state;
    }
    require(
        state == cursor.state,
        "RECOVERY_PRIMITIVE_PACKET",
        "retained primitive terminal state differs from the registered successor",
    )?;
    let outputs = array(descriptor, "outputs")?;
    require(
        outputs.len() == 1,
        "RECOVERY_GENERATOR_OUTPUT",
        "expected one retained generator output",
    )?;
    let output = field(&outputs[0], "descriptor")?;
    require(
        text(output, "status")? == "Available",
        "RECOVERY_GENERATOR_OUTPUT",
        "unavailable generator output does not establish this recovered producer cut",
    )?;
    let sample = array(output, "value_bits")?
        .iter()
        .map(|value| {
            crate::recovery::decode_binary64(value).ok_or_else(|| {
                InvocationError::new(
                    "RECOVERY_GENERATOR_OUTPUT",
                    "invalid retained generator value",
                )
            })
        })
        .collect::<Result<Vec<_>>>()?;
    if let Sampling::Scalar(law) = &context.sampling {
        require(
            sample.iter().enumerate().all(|(index, value)| {
                law.sample(numerators.get(index).copied())
                    .is_ok_and(|expected| value.to_bits() == expected.to_bits())
            }),
            "RECOVERY_GENERATOR_CORRESPONDENCE",
            "retained scalar sample differs from the registered atom or original grid decision",
        )?;
    }
    let payload = Payload {
        batch: rng::PrimitiveBatch {
            numerators,
            uniforms,
            primitive_steps: steps,
            cursor,
        },
        sample: Ok(sample),
    };
    let candidate = make_candidate(&context, &payload)?;
    require(
        candidate.render() == retained.render(),
        "RECOVERY_GENERATOR_CORRESPONDENCE",
        "retained generator evidence differs from its checked source and original stream packet",
    )?;
    let eligibility = eligibility_evidence(&context, candidate.clone())?;
    let invocation_json = context.evidence.render();
    let eligibility_json = eligibility.render();
    let progress = &store.invocation_progress;
    progress.phase.set(Phase::Eligible);
    progress.invocations.set(1);
    progress.candidates.set(1);
    progress.words.set(Some(steps as usize));
    progress.transforms.set(context.count);
    context.sampling.account_family(progress);
    progress.verification_steps.set(steps as usize);
    *progress.invocation_identity.borrow_mut() = Some(context.identity.clone());
    *progress.candidate_identity.borrow_mut() = Some(text(&candidate, "identity")?.to_owned());
    *progress.packet.borrow_mut() = Some(packet.clone());
    Ok((
        AdmissionWitness {
            context,
            payload,
            candidate,
            eligibility,
        },
        invocation_json,
        eligibility_json,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checked::check_and_plan;
    use crate::occurrence::{self, OccurrenceOptions};
    use std::collections::BTreeMap;
    use std::fs::{self, DirBuilder, OpenOptions};
    use std::io::Write;
    use std::os::unix::fs::DirBuilderExt;
    use std::path::{Path, PathBuf};
    use std::sync::atomic::{AtomicU64, Ordering};

    const MEAN: &str = include_str!("../../../examples/SampleMeanDemo.sl");
    const BOTH: &str = include_str!("../../../examples/NormalLocationAndVariance.sl");
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    struct Root(PathBuf);
    impl Root {
        fn new() -> Self {
            let base = fs::canonicalize(std::env::temp_dir()).unwrap();
            let path = base.join(format!(
                "simlang-invocation-{}-{}",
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
    fn fresh(source: &str, last: bool) -> (Root, OccurrenceStore, DurableBegin, String) {
        let document = check_and_plan(source.as_bytes(), "invocation.sl", None).unwrap();
        let prepared = occurrence::prepare_occurrence(
            &document,
            OccurrenceOptions::new("invocation-native-control"),
        )
        .unwrap();
        let tasks: Vec<_> = prepared
            .tasks()
            .iter()
            .filter(|t| t.begin_eligible())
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
        (root, store, begin, task)
    }
    fn inventory(root: &Path) -> BTreeMap<PathBuf, Vec<u8>> {
        fn scan(root: &Path, path: &Path, out: &mut BTreeMap<PathBuf, Vec<u8>>) {
            for entry in fs::read_dir(path).unwrap() {
                let path = entry.unwrap().path();
                if path.is_dir() {
                    scan(root, &path, out);
                } else {
                    out.insert(
                        path.strip_prefix(root).unwrap().to_owned(),
                        fs::read(path).unwrap(),
                    );
                }
            }
        }
        let mut out = BTreeMap::new();
        scan(root, root, &mut out);
        out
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
    fn assert_held(store: &OccurrenceStore, words: Option<usize>) {
        assert_eq!(store.invocation_progress.phase.get(), Phase::Held);
        assert_eq!(store.invocation_progress.words.get(), words);
        assert!(
            store
                .audit_json()
                .unwrap()
                .contains("\"state\":\"OpenAttempt\"")
        );
    }
    fn rehash_candidate(candidate: &mut GeneratorCandidate<'_>) {
        candidate.evidence =
            make_candidate(candidate.context.as_ref().unwrap(), &candidate.payload).unwrap();
        candidate.identity = text(&candidate.evidence, "identity").unwrap().to_owned();
    }

    #[test]
    fn one_registered_generator_produces_only_its_exact_private_port() {
        let (root, mut store, begin, task) = fresh(MEAN, false);
        let before = inventory(&root.0);
        assert!(!store.audit_json().unwrap().contains("invocation_progress"));
        let invocation = store.prepare_invocation(begin).unwrap();
        assert!(invocation.to_json().contains("\"primitive_budget\":8"));
        let candidate = invocation.realize().unwrap();
        assert_eq!(candidate.payload.batch.primitive_steps, 8);
        assert_eq!(candidate.payload.sample.as_ref().unwrap().len(), 4);
        let descriptor = field(&candidate.evidence, "descriptor").unwrap();
        assert_eq!(text(descriptor, "task_identity").unwrap(), task);
        let output = field(&array(descriptor, "outputs").unwrap()[0], "descriptor").unwrap();
        assert_eq!(text(output, "name").unwrap(), "X");
        assert_eq!(
            text(field(output, "type").unwrap(), "kind").unwrap(),
            "ordinary"
        );
        assert_eq!(
            field(output, "observed_projection").unwrap(),
            &Json::Bool(false)
        );
        let eligible = candidate.check_eligibility().unwrap();
        assert!(
            eligible
                .to_json()
                .contains("\"historical_snapshot_only\":true")
        );
        assert_eq!(store.invocation_progress.phase.get(), Phase::Eligible);
        assert_eq!(store.invocation_progress.words.get(), Some(8));
        assert_eq!(store.invocation_progress.transforms.get(), 4);
        assert_eq!(inventory(&root.0), before);
        assert_eq!(before.len(), 4);
    }
    #[test]
    fn last_scenario_and_replicate_use_the_registered_nonzero_slot() {
        let (_root, mut store, begin, _) = fresh(BOTH, true);
        let invocation = store.prepare_invocation(begin).unwrap();
        let context = invocation.context.as_ref().unwrap();
        assert_eq!(context.cursor.record.slot, 7);
        assert_eq!(context.cursor.record.request.address.replicate, 4);
        let expected = rng::draw(
            &context.source.registry,
            &context.cursor,
            context.cursor.record.request.budget,
        )
        .unwrap();
        let candidate = invocation.realize().unwrap();
        assert_eq!(candidate.payload.batch, expected);
        assert_eq!(
            candidate.payload.sample.as_ref().unwrap().len(),
            candidate.context.as_ref().unwrap().count
        );
        candidate.check_eligibility().unwrap();
        assert_eq!(store.invocation_progress.invocations.get(), 1);
    }
    #[test]
    fn renamed_and_composite_parameters_keep_actual_source_witnesses() {
        let source = MEAN
            .replace("mu", "center")
            .replace("v :", "scale :")
            .replace("Normal(center, v)", "Normal(center + 1, scale * 2)");
        let (_root, mut store, begin, _) = fresh(&source, false);
        let invocation = store.prepare_invocation(begin).unwrap();
        let c = invocation.context.as_ref().unwrap();
        assert_eq!(
            c.sampling,
            Sampling::Normal {
                mean: Exact::integer(1).unwrap(),
                variance: Exact::integer(2).unwrap(),
            }
        );
        assert!(invocation.to_json().contains("center"));
        let candidate = invocation.realize().unwrap();
        candidate.check_eligibility().unwrap();
    }
    #[test]
    fn literal_parameters_do_not_invent_declaration_reads() {
        let source = MEAN.replace("Normal(mu, v) : n", "Normal(2, 3) : 4");
        let (_root, mut store, begin, _) = fresh(&source, false);
        let invocation = store.prepare_invocation(begin).unwrap();
        assert!(
            array(
                &invocation.context.as_ref().unwrap().source.task,
                "input_witnesses"
            )
            .unwrap()
            .is_empty()
        );
        invocation.realize().unwrap().check_eligibility().unwrap();
    }
    #[test]
    fn foreign_live_begin_cannot_authorize_this_occurrence() {
        let (_a, mut first, first_begin, _) = fresh(MEAN, false);
        let (_b, mut second, second_begin, _) = fresh(MEAN, false);
        let error = second.prepare_invocation(first_begin).unwrap_err();
        assert_eq!(error.code, "INVOCATION_BEGIN_BINDING");
        assert_eq!(second.invocation_progress.words.get(), Some(0));
        assert!(!second.invocation_progress.issued());
        assert!(first.prepare_invocation(second_begin).is_err());
    }
    #[test]
    fn invocation_drop_permanently_holds_the_open_attempt_without_draws() {
        let (_root, mut store, begin, task) = fresh(MEAN, false);
        drop(store.prepare_invocation(begin).unwrap());
        assert_held(&store, Some(0));
        let error = store.begin(&task).unwrap_err();
        assert_eq!(error.code, "OCCURRENCE_OPEN_ATTEMPT");
        assert!(error.to_json().contains("\"primitive_words_consumed\":0"));
        assert!(error.to_json().contains("HeldUnresolved"));
    }
    #[test]
    fn candidate_drop_retains_consumed_packet_and_blocks_further_begin() {
        let (_root, mut store, begin, task) = fresh(MEAN, false);
        drop(store.prepare_invocation(begin).unwrap().realize().unwrap());
        assert_held(&store, Some(8));
        assert!(store.invocation_progress.packet.borrow().is_some());
        let error = store.begin(&task).unwrap_err();
        assert!(error.to_json().contains("\"primitive_words_consumed\":8"));
        assert!(error.to_json().contains("\"normal_transform_calls\":4"));
    }
    #[test]
    fn historical_eligibility_does_not_resolve_or_authorize_another_task() {
        let (_root, mut store, begin, task) = fresh(MEAN, false);
        let eligible = store
            .prepare_invocation(begin)
            .unwrap()
            .realize()
            .unwrap()
            .check_eligibility()
            .unwrap();
        let d = field(&eligible.evidence, "descriptor").unwrap();
        for key in [
            "scientific_admission",
            "accepted_parent_authority",
            "current_applicability_authority",
            "resume_authorized",
            "eligibility_receipt_durable",
        ] {
            assert_eq!(field(d, key).unwrap(), &Json::Bool(false));
        }
        assert!(store.audit_json().unwrap().contains("OpenAttempt"));
        assert_eq!(
            store.begin(&task).unwrap_err().code,
            "OCCURRENCE_OPEN_ATTEMPT"
        );
    }
    #[test]
    fn second_invocation_issuance_is_refused_even_with_another_real_begin() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        drop(store.prepare_invocation(begin).unwrap());
        let (_other, _other_store, other_begin, _) = fresh(MEAN, false);
        assert_eq!(
            store.prepare_invocation(other_begin).unwrap_err().code,
            "INVOCATION_ALREADY_ISSUED"
        );
        assert_held(&store, Some(0));
    }
    #[test]
    fn every_live_record_is_rechecked_before_dispatch() {
        for name in ["ROOT.json", "OWNER.json", "REGISTRATION.json", "BEGIN.json"] {
            let (root, mut store, begin, _) = fresh(MEAN, false);
            let path = if name == "ROOT.json" {
                root.0.join(name)
            } else {
                store.path().join(name)
            };
            let original = fs::read(&path).unwrap();
            let invocation = store.prepare_invocation(begin).unwrap();
            OpenOptions::new()
                .append(true)
                .open(&path)
                .unwrap()
                .write_all(b" ")
                .unwrap();
            let error = invocation.realize().unwrap_err();
            assert_eq!(error.code, "OCCURRENCE_STORE_INTEGRITY");
            assert_eq!(store.invocation_progress.words.get(), Some(0));
            assert_eq!(store.invocation_progress.invocations.get(), 0);
            fs::write(&path, original).unwrap();
            assert_eq!(
                store.audit_json().unwrap_err().code,
                "OCCURRENCE_STORE_POISONED"
            );
            assert_eq!(store.invocation_progress.phase.get(), Phase::Held);
        }
    }
    #[test]
    fn post_effect_record_change_refuses_submission_with_actual_consumption() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let path = store.path().join("BEGIN.json");
        let candidate = store.prepare_invocation(begin).unwrap().realize().unwrap();
        OpenOptions::new()
            .append(true)
            .open(&path)
            .unwrap()
            .write_all(b" ")
            .unwrap();
        let error = candidate.check_eligibility().unwrap_err();
        assert_eq!(error.code, "OCCURRENCE_STORE_INTEGRITY");
        assert!(error.to_json().contains("\"primitive_words_consumed\":8"));
        assert!(
            store
                .audit_json()
                .unwrap_err()
                .to_json()
                .contains("\"primitive_words_consumed\":8")
        );
    }
    #[test]
    fn observed_corruption_cannot_be_cleared_by_restoring_bytes() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let path = store.path().join("BEGIN.json");
        let original = fs::read(&path).unwrap();
        let invocation = store.prepare_invocation(begin).unwrap();
        OpenOptions::new()
            .append(true)
            .open(&path)
            .unwrap()
            .write_all(b" ")
            .unwrap();
        assert!(invocation.audit_json().is_err());
        fs::write(&path, original).unwrap();
        assert_eq!(invocation.realize().unwrap_err().code, "INVOCATION_STATE");
        assert_eq!(store.invocation_progress.words.get(), Some(0));
    }
    #[test]
    fn mathematically_valid_wrong_cursor_cannot_reuse_the_scoped_invocation() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let mut invocation = store.prepare_invocation(begin).unwrap();
        let c = invocation.context.as_mut().unwrap();
        c.cursor = rng::cursor_at(
            &c.source.registry,
            &c.cursor.record.request.address,
            &c.cursor.record.request.contract,
            1,
        )
        .unwrap();
        assert_eq!(
            invocation.realize().unwrap_err().code,
            "INVOCATION_SNAPSHOT"
        );
        assert_held(&store, Some(0));
    }
    #[test]
    fn changed_private_parameter_snapshot_refuses_before_effects() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let mut invocation = store.prepare_invocation(begin).unwrap();
        let Sampling::Normal { mean, .. } = &mut invocation.context.as_mut().unwrap().sampling
        else {
            panic!("expected registered Normal parameters");
        };
        *mean = Exact::integer(1).unwrap();
        assert_eq!(
            invocation.realize().unwrap_err().code,
            "INVOCATION_SNAPSHOT"
        );
        assert_held(&store, Some(0));
    }
    #[test]
    fn changed_registered_assignment_snapshot_refuses_before_effects() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let mut invocation = store.prepare_invocation(begin).unwrap();
        invocation.context.as_mut().unwrap().source.registry.records[0]
            .request
            .budget += 2;
        assert_eq!(
            invocation.realize().unwrap_err().code,
            "INVOCATION_LIVE_BINDING"
        );
        assert_held(&store, Some(0));
    }
    #[test]
    fn changed_task_unit_or_grant_snapshot_is_not_scope_authority() {
        for key in ["replicate", "input_witnesses"] {
            let (_root, mut store, begin, _) = fresh(MEAN, false);
            let mut invocation = store.prepare_invocation(begin).unwrap();
            let task = &mut invocation.context.as_mut().unwrap().source.task;
            if key == "replicate" {
                set(get_mut(task, "descriptor"), key, Json::number(2));
            } else {
                set(task, key, Json::Array(vec![]));
            }
            assert_eq!(
                invocation.realize().unwrap_err().code,
                "INVOCATION_TASK_BINDING"
            );
            assert_held(&store, Some(0));
        }
    }
    #[test]
    fn complete_sample_correspondence_is_bound_to_private_production_seal() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let mut candidate = store.prepare_invocation(begin).unwrap().realize().unwrap();
        candidate.payload.sample.as_mut().unwrap()[0] += 1.0;
        rehash_candidate(&mut candidate);
        assert_eq!(
            candidate.check_eligibility().unwrap_err().code,
            "INVOCATION_CANDIDATE_SEAL"
        );
        assert_held(&store, Some(8));
    }
    #[test]
    fn rehashed_wrong_primitive_cannot_replace_the_produced_candidate() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let mut candidate = store.prepare_invocation(begin).unwrap().realize().unwrap();
        candidate.payload.batch.numerators[0] += 1;
        rehash_candidate(&mut candidate);
        assert_eq!(
            candidate.check_eligibility().unwrap_err().code,
            "INVOCATION_CANDIDATE_SEAL"
        );
        assert_held(&store, Some(8));
    }
    #[test]
    fn raw_evidence_mutation_without_rehash_is_not_eligible() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let mut candidate = store.prepare_invocation(begin).unwrap().realize().unwrap();
        set(
            get_mut(&mut candidate.evidence, "descriptor"),
            "scientific_admission",
            Json::Bool(true),
        );
        assert_eq!(
            candidate.check_eligibility().unwrap_err().code,
            "INVOCATION_CANDIDATE_CORRESPONDENCE"
        );
        assert_held(&store, Some(8));
    }
    #[test]
    fn typed_wrong_extent_or_nonfinite_payload_is_refused() {
        for extend in [false, true] {
            let (_root, mut store, begin, _) = fresh(MEAN, false);
            let mut candidate = store.prepare_invocation(begin).unwrap().realize().unwrap();
            if extend {
                candidate.payload.sample.as_mut().unwrap().push(1.0);
            } else {
                candidate.payload.sample.as_mut().unwrap()[0] = f64::NAN;
            }
            assert_eq!(
                candidate.check_eligibility().unwrap_err().code,
                "INVOCATION_PORT"
            );
            assert_held(&store, Some(8));
        }
    }
    #[test]
    fn typed_incomplete_packet_is_refused_without_more_draws() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let mut candidate = store.prepare_invocation(begin).unwrap().realize().unwrap();
        candidate.payload.batch.numerators.pop();
        assert_eq!(
            candidate.check_eligibility().unwrap_err().code,
            "INVOCATION_PACKET"
        );
        assert_held(&store, Some(8));
    }
    #[test]
    fn injected_pre_dispatch_failure_preserves_zero_known_work() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let error = store
            .prepare_invocation(begin)
            .unwrap()
            .realize_inner(1)
            .unwrap_err();
        assert_eq!(error.code, "INVOCATION_INJECTED_INTERRUPTION");
        assert_held(&store, Some(0));
        assert_eq!(store.invocation_progress.invocations.get(), 0);
    }
    #[test]
    fn unwind_after_irreversible_entry_preserves_unknown_consumption() {
        let (_root, mut store, begin, task) = fresh(MEAN, false);
        let invocation = store.prepare_invocation(begin).unwrap();
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _ = invocation.realize_inner(2);
        }));
        assert!(result.is_err());
        assert_held(&store, None);
        assert_eq!(store.invocation_progress.invocations.get(), 1);
        let error = store.begin(&task).unwrap_err();
        assert!(
            error
                .to_json()
                .contains("\"primitive_words_consumed\":null")
        );
        assert!(
            error
                .to_json()
                .contains("\"primitive_consumption_known\":false")
        );
    }
    #[test]
    fn injected_post_packet_failure_preserves_full_trace_without_transforms() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let error = store
            .prepare_invocation(begin)
            .unwrap()
            .realize_inner(3)
            .unwrap_err();
        assert_eq!(error.code, "INVOCATION_INJECTED_INTERRUPTION");
        assert_held(&store, Some(8));
        assert_eq!(store.invocation_progress.transforms.get(), 0);
        assert!(store.invocation_progress.packet.borrow().is_some());
        assert_eq!(store.invocation_progress.candidates.get(), 0);
    }
    #[test]
    fn injected_post_candidate_failure_does_not_invent_a_returned_candidate() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        store
            .prepare_invocation(begin)
            .unwrap()
            .realize_inner(4)
            .unwrap_err();
        assert_held(&store, Some(8));
        assert_eq!(store.invocation_progress.transforms.get(), 4);
        assert_eq!(store.invocation_progress.candidates.get(), 0);
        assert!(
            store
                .invocation_progress
                .candidate_identity
                .borrow()
                .is_some()
        );
    }
    #[test]
    fn unavailable_whole_sample_retains_full_consumed_packet_and_actual_calls() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let candidate = store
            .prepare_invocation(begin)
            .unwrap()
            .realize_inner(5)
            .unwrap();
        assert!(candidate.payload.sample.is_err());
        let d = field(&candidate.evidence, "descriptor").unwrap();
        let port = field(&array(d, "outputs").unwrap()[0], "descriptor").unwrap();
        assert_eq!(text(port, "status").unwrap(), "NumericalUnavailable");
        assert_eq!(field(port, "value_bits").unwrap(), &Json::Null);
        candidate.check_eligibility().unwrap();
        assert_eq!(store.invocation_progress.words.get(), Some(8));
        assert_eq!(store.invocation_progress.transforms.get(), 1);
    }
    #[test]
    fn complete_canonical_and_serialization_preflight_occurs_without_effects() {
        let (_root, store, begin, _) = fresh(MEAN, false);
        let source = store.invocation_source(&begin).unwrap();
        let mut context = Context::new(source).unwrap();
        set(
            get_mut(&mut context.evidence, "descriptor"),
            "source",
            Json::string("x".repeat(MAX_CANDIDATE_BYTES)),
        );
        assert!(preflight(&context).is_err());
        assert_eq!(store.invocation_progress.words.get(), Some(0));
        assert!(!store.invocation_progress.issued());
    }
    #[test]
    fn maximum_generator_extent_can_be_preflighted_without_random_consumption() {
        let source = MEAN
            .replace("n : ℕ₊ = 4", "n : ℕ₊ = 4096")
            .replace("replicates = 4", "replicates = 2");
        let (_root, mut store, begin, _) = fresh(&source, false);
        let invocation = store.prepare_invocation(begin).unwrap();
        assert_eq!(invocation.context.as_ref().unwrap().count, 4096);
        assert_eq!(
            invocation
                .store
                .as_ref()
                .unwrap()
                .invocation_progress
                .words
                .get(),
            Some(0)
        );
        drop(invocation);
        assert_held(&store, Some(0));
    }

    #[test]
    fn completed_numerical_unavailability_is_admitted_with_its_full_packet() {
        let (root, mut store, begin, _) = fresh(MEAN, false);
        let candidate = store
            .prepare_invocation(begin)
            .unwrap()
            .realize_inner(5)
            .unwrap();
        let original_candidate = candidate.evidence.render();
        assert!(candidate.payload.sample.is_err());
        let eligible = candidate.check_eligibility().unwrap();
        let original_eligibility = eligible.to_json();
        let before = inventory(&root.0);
        let request = store.prepare_commitment(eligible).unwrap();
        assert_eq!(inventory(&root.0), before);
        let disposition = store.commit(&request).unwrap();
        assert!(
            disposition
                .to_json()
                .contains("\"port_status\":\"NumericalUnavailable\"")
        );
        assert!(
            disposition
                .to_json()
                .contains("\"available_operand\":false")
        );
        assert!(
            disposition
                .to_json()
                .contains("\"terminal_scientific_failure\":false")
        );
        assert_eq!(
            fs::read_to_string(store.path().join(crate::commitment::CANDIDATE_FILE)).unwrap(),
            original_candidate
        );
        assert!(original_eligibility.contains(&original_candidate));
        let packet = store.invocation_progress.packet.borrow().clone().unwrap();
        assert_eq!(
            field(field(&packet, "descriptor").unwrap(), "steps").unwrap(),
            &Json::number(8)
        );
        assert_eq!(store.invocation_progress.words.get(), Some(8));
        assert_eq!(store.invocation_progress.transforms.get(), 1);
        assert_eq!(store.invocation_progress.invocations.get(), 1);
        let progress = store.commitment.json();
        assert_eq!(
            progress.get("available_ports_admitted"),
            Some(&Json::number(0))
        );
        assert_eq!(
            progress.get("unavailable_ports_admitted"),
            Some(&Json::number(1))
        );
        assert_eq!(
            progress.get("committed_task_versions"),
            Some(&Json::number(1))
        );
        assert_eq!(
            progress.get("scientific_units_completed"),
            Some(&Json::number(0))
        );
        assert_eq!(progress.get("attempt_unresolved"), Some(&Json::Bool(false)));
        assert_eq!(
            store.resolve_commitment(&request).unwrap().to_json(),
            disposition.to_json()
        );
        assert_eq!(store.invocation_progress.transforms.get(), 1);
        assert_eq!(store.invocation_progress.words.get(), Some(8));
    }

    #[test]
    fn interrupted_primitive_effects_cannot_form_a_terminal_commitment() {
        let (root, mut store, begin, task) = fresh(MEAN, false);
        let before = inventory(&root.0);
        let invocation = store.prepare_invocation(begin).unwrap();
        let interrupted = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _ = invocation.realize_inner(2);
        }));
        assert!(interrupted.is_err());
        assert_eq!(inventory(&root.0), before);
        assert_eq!(store.invocation_progress.words.get(), None);
        assert_eq!(store.invocation_progress.candidates.get(), 0);
        assert!(!store.commitment.started());
        assert!(
            !store
                .path()
                .join(crate::commitment::CANDIDATE_FILE)
                .exists()
        );
        assert!(!store.path().join(crate::commitment::COMMIT_FILE).exists());
        let error = store.begin(&task).unwrap_err();
        assert!(
            error
                .to_json()
                .contains("\"primitive_words_consumed\":null")
        );
        assert!(error.to_json().contains("\"attempt_unresolved\":true"));
        assert_eq!(
            store.invocation_progress.json().get("scientific_commits"),
            Some(&Json::number(0))
        );
    }

    #[test]
    fn admission_rechecks_typed_payload_and_historical_eligibility_without_new_work() {
        for changed in ["sample", "packet", "eligibility", "source"] {
            let (root, mut store, begin, _) = fresh(MEAN, false);
            let mut eligible = store
                .prepare_invocation(begin)
                .unwrap()
                .realize()
                .unwrap()
                .check_eligibility()
                .unwrap();
            let before = inventory(&root.0);
            match changed {
                "sample" => eligible.payload.sample.as_mut().unwrap()[0] += 1.0,
                "packet" => eligible.payload.batch.numerators[0] += 1,
                "eligibility" => set(
                    get_mut(&mut eligible.evidence, "descriptor"),
                    "historical_snapshot_only",
                    Json::Bool(false),
                ),
                "source" => eligible.context.source.registration_identity = "0".repeat(64),
                _ => unreachable!(),
            }
            let error = store.prepare_commitment(eligible).unwrap_err();
            assert!(
                [
                    "COMMITMENT_CANDIDATE_CORRESPONDENCE",
                    "INVOCATION_PACKET",
                    "INVOCATION_LIVE_BINDING"
                ]
                .contains(&error.code),
                "{changed}: {error}"
            );
            assert!(error.to_json().contains("\"retained_candidate\":{"));
            assert_eq!(inventory(&root.0), before);
            assert!(!store.commitment.started());
            assert_eq!(store.invocation_progress.words.get(), Some(8));
            assert_eq!(store.invocation_progress.transforms.get(), 4);
            assert_eq!(store.invocation_progress.invocations.get(), 1);
            assert_eq!(store.invocation_progress.candidates.get(), 1);
        }
    }

    #[test]
    fn invocation_diagnostics_retain_historical_admission_after_committed_access_loss() {
        let (_root, mut store, begin, _) = fresh(MEAN, false);
        let candidate = store
            .prepare_invocation(begin)
            .unwrap()
            .realize()
            .unwrap()
            .check_eligibility()
            .unwrap();
        let request = store.prepare_commitment(candidate).unwrap();
        store.commit(&request).unwrap();
        let before = InvocationError::new("CONTROL", "retained progress").at(&store);
        assert!(before.to_json().contains("\"scientific_admission\":true"));
        fs::write(store.path().join("BEGIN.json"), b"changed").unwrap();
        assert!(store.audit_json().is_err());
        let after = InvocationError::new("CONTROL", "retained progress").at(&store);
        assert!(after.to_json().contains("\"scientific_admission\":true"));
        assert!(after.to_json().contains("\"attempt_unresolved\":false"));
        assert!(
            after
                .to_json()
                .contains("CommittedHistoryCurrentAccessHeld")
        );
    }
    #[test]
    fn admitted_unavailable_sample_propagates_through_consumers_without_redraw_and_keeps_constant_sibling()
     {
        let source = MEAN.replace(
            "output estimate : Estimate(T) = m",
            "output estimate : Estimate(T) = m\n    output constant : Estimate(T) = 0",
        );
        let (_root, mut store, begin, _) = fresh(&source, false);
        let eligible = store
            .prepare_invocation(begin)
            .unwrap()
            .realize_inner(5)
            .unwrap()
            .check_eligibility()
            .unwrap();
        let request = store.prepare_commitment(eligible).unwrap();
        store.commit(&request).unwrap();
        let original = store.invocation_progress.json();
        let tasks = store.consumer_tasks(&request).unwrap();
        let mut observation_unavailable = false;
        let mut estimate_unavailable = false;
        let mut constant_available = false;
        for task in tasks {
            let begin = store.begin_consumer(&request, task.identity()).unwrap();
            let candidate = store
                .prepare_consumer_invocation(begin)
                .unwrap()
                .realize()
                .unwrap();
            let evidence = candidate.to_json();
            if task.operation() == "observe_projection" {
                observation_unavailable = evidence.contains("TEST_ONLY_NUMERICAL_UNAVAILABILITY")
                    && evidence.contains("\"status\":\"NumericalUnavailable\"");
            }
            if task.logical_node().ends_with("8:estimate") {
                estimate_unavailable = evidence.contains("TEST_ONLY_NUMERICAL_UNAVAILABILITY")
                    && evidence.contains("\"status\":\"NumericalUnavailable\"");
            }
            if task.logical_node().ends_with("8:constant") {
                constant_available = evidence.contains("\"result\":{\"status\":\"Available\"");
            }
            let eligible = candidate.check_eligibility().unwrap();
            let consumer = store.prepare_consumer_commitment(eligible).unwrap();
            store.commit_consumer(&consumer).unwrap();
        }
        assert!(observation_unavailable && estimate_unavailable && constant_available);
        assert_eq!(store.invocation_progress.json(), original);
        assert_eq!(store.invocation_progress.words.get(), Some(8));
        assert_eq!(store.invocation_progress.transforms.get(), 1);
        assert!(
            store
                .consumer_audit_json()
                .unwrap()
                .contains("\"primitive_words_consumed\":0")
        );
    }
}
