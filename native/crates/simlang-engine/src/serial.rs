//! Bounded complete-study serial producer scheduling over one original owner.
//!
//! This profile traverses the registered generator, observation and method tasks.
//! Evaluation remains explicitly deferred: producer completion is not scientific
//! unit completion, contribution materialization, a report, or recovery. Exported
//! JSON is descriptive; there is no importer and no historical frame dispatch.
use crate::checked::VerifiedDocument;
use crate::frontend::Json;
use crate::identity::{self, CanonicalValue};
use crate::occurrence::{
    self, OccurrenceOptions, OccurrenceStore, PreparedOccurrence, SerialFrameContext,
};
use crate::{commitment, consumers, invocation};
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::io::Read;
use std::path::Path;

pub const PROFILE_ID: &str = "bounded-complete-serial-producers-v1";
pub const ORDER_PROFILE: &str = "scenario-identity-replicate-source-consumer-order-v1";
pub const MAX_UNITS: usize = 16;
pub const MAX_EXECUTABLE_TASKS: usize = 256;
pub const MAX_RETAINED_RECORDS: usize = 3 + 3 * MAX_EXECUTABLE_TASKS + MAX_UNITS + 2;
pub const MAX_HISTORY_BYTES: usize = 3 * 1024 * 1024 * 1024;
pub(crate) const REGRESSION_UNITS: usize = 32;
pub(crate) const REGRESSION_EXECUTABLE_TASKS: usize = 1024;
const REGRESSION_MAX_HISTORY_BYTES: usize = 6 * 1024 * 1024 * 1024;
const REGRESSION_PROFILE_ID: &str = "bounded-balanced-regression-serial-32-v1";
pub const TRANSIENT_DESCRIPTOR_RESERVE: usize = 16;
pub const SCHEDULE_FILE: &str = "SCHEDULE.json";
pub const RECONCILIATION_FILE: &str = "SERIAL-RECONCILIATION.json";

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SerialError {
    pub code: &'static str,
    pub message: String,
    audit: Option<Json>,
    store_accessed: bool,
    upstream: Option<String>,
}
impl SerialError {
    pub(crate) fn evaluation_store_accessed(&self) -> bool {
        self.store_accessed
    }
    fn new(code: &'static str, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
            audit: None,
            store_accessed: false,
            upstream: None,
        }
    }
    pub fn to_json(&self) -> String {
        Json::object(vec![
            ("schema", Json::string("SimLang-SerialDiagnostic-v1")),
            ("status", Json::string("Refused")),
            ("stage", Json::string("serial_study")),
            ("code", Json::string(self.code)),
            ("message", Json::string(&self.message)),
            ("store_accessed", Json::Bool(self.store_accessed)),
            (
                "native_diagnostic_json",
                self.upstream.as_ref().map_or(Json::Null, Json::string),
            ),
            ("audit", self.audit.clone().unwrap_or(Json::Null)),
            (
                "primitive_words_consumed",
                self.audit
                    .as_ref()
                    .and_then(|a| a.get("primitive_words_consumed"))
                    .cloned()
                    .unwrap_or(Json::number(0)),
            ),
            ("scientific_units_completed", Json::number(0)),
            ("reports", Json::number(0)),
            ("resume_authorized", Json::Bool(false)),
        ])
        .render()
    }
}
impl std::fmt::Display for SerialError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}
impl std::error::Error for SerialError {}
pub type Result<T> = std::result::Result<T, SerialError>;
macro_rules! conversion {
    ($t:ty) => {
        impl From<$t> for SerialError {
            fn from(e: $t) -> Self {
                let upstream = e.to_json();
                let mut result = Self::new(e.code, e.message);
                result.upstream = Some(upstream);
                result
            }
        }
    };
}
impl From<occurrence::OccurrenceError> for SerialError {
    fn from(e: occurrence::OccurrenceError) -> Self {
        let accessed = e.store_accessed;
        let upstream = e.to_json();
        let mut result = Self::new(e.code, e.message);
        result.store_accessed = accessed;
        result.upstream = Some(upstream);
        result
    }
}
conversion!(invocation::InvocationError);
conversion!(commitment::CommitmentError);
conversion!(consumers::ConsumerError);
fn require(ok: bool, code: &'static str, message: &str) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(SerialError::new(code, message))
    }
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
fn envelope(domain: &str, descriptor: Json) -> Result<Json> {
    let id = identity::identify(domain, &canonical(&descriptor))
        .map_err(|e| SerialError::new(e.code, e.message))?
        .sha256;
    let result = Json::object(vec![
        ("identity", Json::string(id)),
        ("descriptor", descriptor),
    ]);
    require(
        result.render().len() <= occurrence::MAX_REGISTRATION_BYTES,
        "SERIAL_RECORD_LIMIT",
        "complete serial record exceeds its metadata ceiling",
    )?;
    Ok(result)
}
fn id(value: &Json) -> &str {
    value
        .get("identity")
        .and_then(Json::as_str)
        .expect("internally constructed envelope")
}
fn desc(value: &Json) -> &Json {
    value
        .get("descriptor")
        .expect("internally constructed descriptor")
}
fn desc_checked(value: &Json) -> Result<&Json> {
    value.get("descriptor").ok_or_else(|| {
        SerialError::new("RECOVERY_SCHEDULE", "missing original schedule descriptor")
    })
}
fn strings(values: &[String]) -> Json {
    Json::Array(values.iter().map(Json::string).collect())
}
fn prefix(unit: usize) -> String {
    format!("UNIT-{unit:06}-")
}

#[derive(Debug)]
struct UnitPlan {
    index: usize,
    scenario: String,
    replicate: u32,
    generator: String,
    consumers: Vec<String>,
    tasks: Vec<String>,
    first_step: usize,
}
impl UnitPlan {
    fn json(&self) -> Json {
        Json::object(vec![
            ("unit_index", Json::number(self.index)),
            ("scenario", Json::string(&self.scenario)),
            ("replicate", Json::number(self.replicate as usize)),
            ("record_prefix", Json::string(prefix(self.index))),
            ("generator_task", Json::string(&self.generator)),
            ("consumer_tasks", strings(&self.consumers)),
            ("registered_tasks", strings(&self.tasks)),
            ("first_step", Json::number(self.first_step)),
        ])
    }
}
#[derive(Debug)]
struct TaskRole {
    identity: String,
    unit: usize,
    role: &'static str,
    operation: String,
    revision: Json,
}
impl TaskRole {
    fn json(&self) -> Json {
        Json::object(vec![
            ("task_identity", Json::string(&self.identity)),
            ("unit_index", Json::number(self.unit)),
            ("role", Json::string(self.role)),
            ("operation", Json::string(&self.operation)),
            ("revision", self.revision.clone()),
        ])
    }
}
#[derive(Copy, Clone, Debug)]
enum ResourceProfile {
    Baseline,
    BalancedRegression,
}
impl ResourceProfile {
    fn for_document(document: &VerifiedDocument) -> Result<Self> {
        if document.plan().unit_count() <= MAX_UNITS as u64 {
            Ok(Self::Baseline)
        } else if crate::ordered_rows::complete_roster(document) {
            Ok(Self::BalancedRegression)
        } else {
            Err(SerialError::new(
                "SERIAL_UNIT_LIMIT",
                "complete roster must fit the original 16 units or the registered 32-unit regression profile",
            ))
        }
    }
    fn id(self) -> &'static str {
        match self {
            Self::Baseline => PROFILE_ID,
            Self::BalancedRegression => REGRESSION_PROFILE_ID,
        }
    }
    fn units(self) -> usize {
        match self {
            Self::Baseline => MAX_UNITS,
            Self::BalancedRegression => REGRESSION_UNITS,
        }
    }
    fn tasks(self) -> usize {
        match self {
            Self::Baseline => MAX_EXECUTABLE_TASKS,
            Self::BalancedRegression => REGRESSION_EXECUTABLE_TASKS,
        }
    }
    fn records(self) -> usize {
        3 + 3 * self.tasks() + self.units() + 2
    }
    fn bytes(self) -> usize {
        match self {
            Self::Baseline => MAX_HISTORY_BYTES,
            Self::BalancedRegression => REGRESSION_MAX_HISTORY_BYTES,
        }
    }
}

#[derive(Debug)]
struct ResourcePlan {
    profile: ResourceProfile,
    records: usize,
    directories: usize,
    history: usize,
}
impl ResourcePlan {
    fn json(&self) -> Json {
        Json::object(vec![
            ("max_units", Json::number(self.profile.units())),
            ("max_executable_tasks", Json::number(self.profile.tasks())),
            ("max_retained_records", Json::number(self.profile.records())),
            ("max_history_bytes", Json::number(self.profile.bytes())),
            (
                "metadata_record_ceiling",
                Json::number(occurrence::MAX_REGISTRATION_BYTES),
            ),
            (
                "consumer_record_ceiling",
                Json::number(consumers::MAX_RECORD_BYTES),
            ),
            (
                "consumer_unit_history_ceiling",
                Json::number(consumers::MAX_HISTORY_BYTES),
            ),
            ("retained_record_demand", Json::number(self.records)),
            ("retained_directory_demand", Json::number(self.directories)),
            (
                "retained_handle_demand",
                Json::number(self.records + self.directories),
            ),
            (
                "transient_descriptor_reserve",
                Json::number(TRANSIENT_DESCRIPTOR_RESERVE),
            ),
            ("history_byte_upper_bound", Json::number(self.history)),
            (
                "history_bound_basis",
                Json::string(
                    "original-three-record-ceilings-plus-per-unit-generator-consumer-history-and-reconciliation-ceilings-plus-schedule-and-final-ceilings",
                ),
            ),
            (
                "descriptor_check",
                Json::string("observed-proc-soft-limit-and-open-descriptors-before-root-creation"),
            ),
            ("physical_resource_reservation", Json::Bool(false)),
        ])
    }
    fn retained_descriptors(&self, witness: &Json) -> Result<Json> {
        let invalid = || {
            SerialError::new(
                "RECOVERY_DESCRIPTOR_WITNESS",
                "original descriptor admission is inconsistent with the registered resource plan",
            )
        };
        let open = witness
            .get("observed_open_descriptors")
            .and_then(Json::as_number)
            .ok_or_else(invalid)?;
        let soft = witness
            .get("soft_open_files")
            .and_then(Json::as_str)
            .ok_or_else(invalid)?;
        let limit = if soft == "unlimited" {
            usize::MAX
        } else {
            soft.parse::<usize>().map_err(|_| invalid())?
        };
        let demand = open
            .checked_add(self.records + self.directories + TRANSIENT_DESCRIPTOR_RESERVE)
            .ok_or_else(invalid)?;
        require(
            open <= 65536 && demand <= limit,
            "RECOVERY_DESCRIPTOR_WITNESS",
            "original descriptor bounds were exceeded",
        )?;
        let expected = Json::object(vec![
            ("observed_open_descriptors", Json::number(open)),
            ("soft_open_files", Json::string(soft)),
            ("required_open_descriptors", Json::number(demand)),
            ("limit_raised", Json::Bool(false)),
        ]);
        require(
            witness == &expected,
            "RECOVERY_DESCRIPTOR_WITNESS",
            "original descriptor evidence differs from its checked bounds",
        )?;
        Ok(expected)
    }

    fn descriptors(&self) -> Result<Json> {
        let io = |e: std::io::Error| SerialError::new("SERIAL_DESCRIPTOR_PROFILE", e.to_string());
        let mut data = String::new();
        fs::File::open("/proc/self/limits")
            .map_err(io)?
            .take(8193)
            .read_to_string(&mut data)
            .map_err(io)?;
        require(
            data.len() <= 8192,
            "SERIAL_DESCRIPTOR_PROFILE",
            "process limit evidence exceeds its bounded Linux profile",
        )?;
        let soft = data
            .lines()
            .find_map(|line| line.strip_prefix("Max open files"))
            .and_then(|v| v.split_whitespace().next())
            .ok_or_else(|| {
                SerialError::new(
                    "SERIAL_DESCRIPTOR_PROFILE",
                    "Linux soft open-file limit unavailable",
                )
            })?;
        let limit = if soft == "unlimited" {
            usize::MAX
        } else {
            soft.parse::<usize>().map_err(|_| {
                SerialError::new(
                    "SERIAL_DESCRIPTOR_PROFILE",
                    "Linux open-file limit is not a bounded count",
                )
            })?
        };
        let mut open = 0usize;
        for entry in fs::read_dir("/proc/self/fd").map_err(io)?.take(65537) {
            entry.map_err(io)?;
            open += 1;
        }
        require(
            open <= 65536,
            "SERIAL_DESCRIPTOR_LIMIT",
            "open descriptor observation exceeds the supported profile",
        )?;
        let demand = open
            .checked_add(self.records + self.directories + TRANSIENT_DESCRIPTOR_RESERVE)
            .ok_or_else(|| {
                SerialError::new("SERIAL_DESCRIPTOR_LIMIT", "descriptor accounting overflow")
            })?;
        require(
            demand <= limit,
            "SERIAL_DESCRIPTOR_LIMIT",
            "complete retained history and transient descriptor demand exceeds the current Linux soft limit",
        )?;
        Ok(Json::object(vec![
            ("observed_open_descriptors", Json::number(open)),
            ("soft_open_files", Json::string(soft)),
            ("required_open_descriptors", Json::number(demand)),
            ("limit_raised", Json::Bool(false)),
        ]))
    }
}

/// Full source roster and bounded resource plan. No store has been opened and
/// no scientific primitive has been executed by this preparation.
#[derive(Debug)]
pub struct PreparedSerial {
    prepared: PreparedOccurrence,
    units: Vec<UnitPlan>,
    roles: Vec<TaskRole>,
    execution: Vec<String>,
    resources: ResourcePlan,
}
pub fn prepare(document: &VerifiedDocument, options: OccurrenceOptions) -> Result<PreparedSerial> {
    let profile = ResourceProfile::for_document(document)?;
    let prepared = occurrence::prepare_occurrence(document, options)?;
    let mut generators: Vec<_> = prepared
        .tasks()
        .iter()
        .filter(|t| t.begin_eligible())
        .collect();
    generators.sort_by(|a, b| (a.scenario(), a.replicate()).cmp(&(b.scenario(), b.replicate())));
    require(
        !generators.is_empty() && generators.len() <= profile.units(),
        "SERIAL_UNIT_LIMIT",
        "complete registered unit roster exceeds its selected serial resource profile",
    )?;
    require(
        desc(prepared.evidence())
            .get("unit_count")
            .and_then(Json::as_number)
            == Some(generators.len()),
        "SERIAL_ROSTER",
        "every registered unit requires exactly one supported generator",
    )?;
    let mut units = Vec::new();
    let mut execution = Vec::new();
    let mut roles = Vec::new();
    let mut seen = BTreeSet::new();
    for (index, generator) in generators.iter().enumerate() {
        let planned = consumers::planned_tasks(&prepared, generator.identity())?;
        let consumer_ids: Vec<_> = planned.iter().map(|t| t.identity().to_owned()).collect();
        let consumer_set: BTreeSet<_> = consumer_ids.iter().map(String::as_str).collect();
        let scoped: Vec<_> = prepared
            .tasks()
            .iter()
            .filter(|t| {
                t.scenario() == generator.scenario() && t.replicate() == generator.replicate()
            })
            .collect();
        let mut tasks = Vec::new();
        for task in scoped {
            require(
                seen.insert(task.identity().to_owned()),
                "SERIAL_ROSTER",
                "registered task appears in more than one unit",
            )?;
            let role = if task.identity() == generator.identity() {
                "Generator"
            } else if consumer_set.contains(task.identity()) {
                "Consumer"
            } else if matches!(
                task.operation(),
                "design_literal" | "target_definition" | "exact_literal"
            ) {
                "Declaration"
            } else if task.operation() == "conditional.not_applicable" {
                "NotApplicable"
            } else if task.operation().starts_with("metric.") {
                "Evaluation"
            } else {
                return Err(SerialError::new(
                    "SERIAL_TASK_PROFILE",
                    format!(
                        "registered operation {} has no supported producer or explicitly deferred role",
                        task.operation()
                    ),
                ));
            };
            tasks.push(task.identity().to_owned());
            roles.push(TaskRole {
                identity: task.identity().to_owned(),
                unit: index + 1,
                role,
                operation: task.operation().to_owned(),
                revision: desc(task.evidence())
                    .get("revision")
                    .expect("verified revision")
                    .clone(),
            });
        }
        let first_step = execution.len() + 1;
        execution.push(generator.identity().to_owned());
        execution.extend(consumer_ids.iter().cloned());
        units.push(UnitPlan {
            index: index + 1,
            scenario: generator.scenario().to_owned(),
            replicate: generator.replicate(),
            generator: generator.identity().to_owned(),
            consumers: consumer_ids,
            tasks,
            first_step,
        });
    }
    require(
        seen.len() == prepared.tasks().len(),
        "SERIAL_ROSTER",
        "complete original registration must be partitioned before dispatch",
    )?;
    require(
        execution.len() <= profile.tasks(),
        "SERIAL_TASK_LIMIT",
        "complete registered generator and consumer roster exceeds the selected profile",
    )?;
    let records = 3 + 3 * execution.len() + units.len() + 2;
    // Every actual consumer record is covered by the inherited per-cell history
    // limit; generator and metadata records retain their own complete ceilings.
    let history = 3 * occurrence::MAX_REGISTRATION_BYTES
        + units.len()
            * (occurrence::MAX_BEGIN_BYTES
                + commitment::MAX_PAYLOAD_BYTES
                + commitment::MAX_COMMIT_BYTES
                + consumers::MAX_HISTORY_BYTES
                + occurrence::MAX_REGISTRATION_BYTES)
        + 2 * occurrence::MAX_REGISTRATION_BYTES;
    require(
        records <= profile.records() && history <= profile.bytes(),
        "SERIAL_HISTORY_LIMIT",
        "complete record or byte demand exceeds serial retention bounds",
    )?;
    let resources = ResourcePlan {
        profile,
        records,
        directories: 1 + prepared.source_store().split('/').count(),
        history,
    };
    resources.descriptors()?;
    let result = PreparedSerial {
        prepared,
        units,
        roles,
        execution,
        resources,
    };
    // Hash-sized placeholders prove complete schedule and full task accounting
    // fit before ROOT creation. Actual owner identities have the same width.
    result.schedule(&"0".repeat(64), &"0".repeat(64), Json::Null)?;
    let rows = Json::Array(result.roles.iter().map(|r| r.json()).collect());
    require(
        rows.render().len() + result.roles.len() * 512 + 65536
            <= occurrence::MAX_REGISTRATION_BYTES,
        "SERIAL_RECORD_LIMIT",
        "complete reconciliation row reservation exceeds metadata ceiling",
    )?;
    Ok(result)
}
impl PreparedSerial {
    pub(crate) fn evaluation_role_rows(&self) -> Vec<Json> {
        self.roles.iter().map(TaskRole::json).collect()
    }
    pub(crate) fn evaluation_preparation(&self) -> &PreparedOccurrence {
        &self.prepared
    }
    pub(crate) fn evaluation_resource_admission(
        &self,
        additional_records: usize,
        additional_history: usize,
    ) -> Result<Json> {
        self.evaluation_resources(additional_records, additional_history, None)
    }

    pub(crate) fn evaluation_resources(
        &self,
        additional_records: usize,
        additional_history: usize,
        historical_witness: Option<&Json>,
    ) -> Result<Json> {
        let records = self
            .resources
            .records
            .checked_add(additional_records)
            .ok_or_else(|| {
                SerialError::new("EVALUATION_RESOURCE_LIMIT", "record reservation overflow")
            })?;
        let history = self
            .resources
            .history
            .checked_add(additional_history)
            .ok_or_else(|| {
                SerialError::new("EVALUATION_RESOURCE_LIMIT", "history reservation overflow")
            })?;
        require(
            history <= self.resources.profile.bytes(),
            "EVALUATION_RESOURCE_LIMIT",
            "producer and evaluation history exceed the complete profile ceiling",
        )?;
        let resources = ResourcePlan {
            profile: self.resources.profile,
            records,
            history,
            directories: self.resources.directories,
        };
        Ok(Json::object(vec![
            ("producer_resource_plan", self.resources.json()),
            (
                "additional_retained_records",
                Json::number(additional_records),
            ),
            ("additional_history_bytes", Json::number(additional_history)),
            ("complete_retained_records", Json::number(records)),
            ("complete_history_byte_upper_bound", Json::number(history)),
            (
                "complete_directory_handles",
                Json::number(resources.directories),
            ),
            (
                "descriptor_admission",
                match historical_witness {
                    Some(witness) => resources.retained_descriptors(witness)?,
                    None => resources.descriptors()?,
                },
            ),
            ("physical_resource_reservation", Json::Bool(false)),
        ]))
    }
    pub fn to_json(&self) -> String {
        self.prepared.to_json()
    }
    pub fn resource_json(&self) -> String {
        self.resources.json().render()
    }
    pub fn unit_count(&self) -> usize {
        self.units.len()
    }
    pub fn executable_task_count(&self) -> usize {
        self.execution.len()
    }
    fn schedule(&self, registration: &str, root: &str, descriptor_check: Json) -> Result<Json> {
        envelope(
            "simlang/serial/schedule/v1",
            Json::object(vec![
                ("schema", Json::string("SimLang-Serial-Schedule-v1")),
                ("profile", Json::string(self.resources.profile.id())),
                (
                    "preparation_identity",
                    Json::string(self.prepared.identity()),
                ),
                ("registration_identity", Json::string(registration)),
                ("root_reservation_identity", Json::string(root)),
                ("predecessor", Json::string(registration)),
                ("event_ordinal", Json::number(0)),
                ("order_profile", Json::string(ORDER_PROFILE)),
                ("unit_count", Json::number(self.units.len())),
                ("registered_task_count", Json::number(self.roles.len())),
                ("executable_task_count", Json::number(self.execution.len())),
                ("execution_order", strings(&self.execution)),
                (
                    "units",
                    Json::Array(self.units.iter().map(UnitPlan::json).collect()),
                ),
                (
                    "task_roles",
                    Json::Array(self.roles.iter().map(TaskRole::json).collect()),
                ),
                ("resource_plan", self.resources.json()),
                ("descriptor_admission", descriptor_check),
                ("one_active_attempt", Json::Bool(true)),
                ("evaluation_policy", Json::string("DeferredEvaluation")),
                ("scientific_units_completed", Json::number(0)),
                ("reports", Json::number(0)),
                ("resume_authorized", Json::Bool(false)),
            ]),
        )
    }
    pub(crate) fn open_original_registration(
        &self,
        root: &Path,
    ) -> Result<occurrence::OriginalRegistration> {
        Ok(occurrence::reopen_registration(&self.prepared, root)?)
    }

    pub(crate) fn reconstruct_unstarted(
        self,
        mut original: occurrence::OriginalRegistration,
    ) -> Result<SerialStudy> {
        let schedule = original.retain_metadata(SCHEDULE_FILE)?;
        let witness = desc_checked(&schedule)?
            .get("descriptor_admission")
            .ok_or_else(|| {
                SerialError::new(
                    "RECOVERY_SCHEDULE",
                    "original descriptor admission is missing",
                )
            })?;
        let expected = self.schedule(
            original.registration_identity(),
            original.root_identity(),
            self.resources.retained_descriptors(witness)?,
        )?;
        require(
            schedule.render() == expected.render(),
            "RECOVERY_SCHEDULE",
            "original schedule differs from verified source and registration",
        )?;
        let prepared_json = self.prepared.to_json();
        let store = original.into_store(self.prepared);
        Ok(SerialStudy {
            store,
            prepared_json,
            tip: id(&schedule).to_owned(),
            schedule,
            units: self.units,
            roles: self.roles,
            execution: self.execution,
            resources: self.resources,
            accepted: Vec::new(),
            unit_cuts: Vec::new(),
            final_cut: None,
            evaluation_recovery_frontier: None,
            active_step: None,
            step_error: None,
            ordinal: 0,
            replay_calls: 0,
            resolution_calls: 0,
            completion_replays: 0,
        })
    }

    pub fn create_under_root(self, root: &Path) -> Result<SerialStudy> {
        let descriptor_check = self.resources.descriptors()?;
        self.schedule(&"0".repeat(64), &"0".repeat(64), descriptor_check.clone())?;
        // Retain descriptor/roster construction until actual registration binds
        // its real owner identities, without copying or re-registering a unit.
        let PreparedSerial {
            prepared,
            units,
            roles,
            execution,
            resources,
        } = self;
        let preparation_identity = prepared.identity().to_owned();
        let prepared_json = prepared.to_json();
        let mut store = prepared.create_under_root(root)?;
        let schedule = envelope(
            "simlang/serial/schedule/v1",
            Json::object(vec![
                ("schema", Json::string("SimLang-Serial-Schedule-v1")),
                ("profile", Json::string(resources.profile.id())),
                ("preparation_identity", Json::string(preparation_identity)),
                (
                    "registration_identity",
                    Json::string(store.serial_registration_identity()),
                ),
                (
                    "root_reservation_identity",
                    Json::string(store.serial_root_identity()),
                ),
                (
                    "predecessor",
                    Json::string(store.serial_registration_identity()),
                ),
                ("event_ordinal", Json::number(0)),
                ("order_profile", Json::string(ORDER_PROFILE)),
                ("unit_count", Json::number(units.len())),
                ("registered_task_count", Json::number(roles.len())),
                ("executable_task_count", Json::number(execution.len())),
                ("execution_order", strings(&execution)),
                (
                    "units",
                    Json::Array(units.iter().map(UnitPlan::json).collect()),
                ),
                (
                    "task_roles",
                    Json::Array(roles.iter().map(TaskRole::json).collect()),
                ),
                ("resource_plan", resources.json()),
                ("descriptor_admission", descriptor_check),
                ("one_active_attempt", Json::Bool(true)),
                ("evaluation_policy", Json::string("DeferredEvaluation")),
                ("scientific_units_completed", Json::number(0)),
                ("reports", Json::number(0)),
                ("resume_authorized", Json::Bool(false)),
            ]),
        )?;
        store.serial_publish(SCHEDULE_FILE, schedule.render())?;
        let tip = id(&schedule).to_owned();
        Ok(SerialStudy {
            store,
            prepared_json,
            schedule,
            units,
            roles,
            execution,
            resources,
            accepted: Vec::new(),
            unit_cuts: Vec::new(),
            final_cut: None,
            evaluation_recovery_frontier: None,
            active_step: None,
            step_error: None,
            ordinal: 0,
            tip,
            replay_calls: 0,
            resolution_calls: 0,
            completion_replays: 0,
        })
    }
}

/// Exact selection token, bound to the original schedule and one source task.
/// Cloning selection cannot create another scientific attempt or task version.
#[derive(Debug, Clone)]
pub struct StepRequest {
    schedule: String,
    cursor: usize,
    task: String,
}
impl StepRequest {
    pub fn task_identity(&self) -> &str {
        &self.task
    }
    pub fn cursor(&self) -> usize {
        self.cursor
    }
    pub fn to_json(&self) -> String {
        Json::object(vec![
            ("schema", Json::string("SimLang-SerialStepRequest-v1")),
            ("schedule_identity", Json::string(&self.schedule)),
            ("cursor", Json::number(self.cursor)),
            ("task_identity", Json::string(&self.task)),
        ])
        .render()
    }
}
#[derive(Debug)]
enum NativeRequest {
    Generator(Box<commitment::CommitRequest>),
    Consumer(Box<consumers::ConsumerCommitRequest>),
}
impl NativeRequest {
    fn to_json(&self) -> String {
        match self {
            Self::Generator(v) => v.to_json(),
            Self::Consumer(v) => v.to_json(),
        }
    }
}
#[derive(Debug)]
struct AcceptedStep {
    selection: StepRequest,
    request: NativeRequest,
    disposition: Json,
    unit: usize,
    invocation: String,
    eligibility: String,
}
impl AcceptedStep {
    fn json(&self) -> Json {
        Json::object(vec![
            ("request_json", Json::string(self.selection.to_json())),
            ("native_request_json", Json::string(self.request.to_json())),
            ("task_identity", Json::string(&self.selection.task)),
            ("unit_index", Json::number(self.unit)),
            ("invocation_json", Json::string(&self.invocation)),
            ("eligibility_json", Json::string(&self.eligibility)),
            ("commit_identity", Json::string(id(&self.disposition))),
        ])
    }
}

/// One fresh original owner, complete registration and immutable retained task
/// history. The only dispatch API accepts an exact task/cursor selection.
#[derive(Debug)]
pub struct SerialStudy {
    store: OccurrenceStore,
    prepared_json: String,
    schedule: Json,
    units: Vec<UnitPlan>,
    roles: Vec<TaskRole>,
    execution: Vec<String>,
    resources: ResourcePlan,
    accepted: Vec<AcceptedStep>,
    unit_cuts: Vec<Json>,
    final_cut: Option<Json>,
    evaluation_recovery_frontier: Option<(usize, String)>,
    active_step: Option<String>,
    step_error: Option<String>,
    ordinal: usize,
    tip: String,
    replay_calls: usize,
    resolution_calls: usize,
    completion_replays: usize,
}
impl SerialStudy {
    pub(crate) fn restore_reconciled_prefix(
        &mut self,
        source: &Path,
        study: Option<&str>,
        evaluation_exists: bool,
    ) -> Result<()> {
        let exists = |name: &str| -> Result<bool> {
            match fs::symlink_metadata(self.path().join(name)) {
                Ok(_) => Ok(true),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(false),
                Err(error) => Err(SerialError::new("RECOVERY_INVENTORY", error.to_string())),
            }
        };
        let mut closed = 0;
        for unit in 1..=self.units.len() {
            if !exists(&format!("{}RECONCILIATION.json", prefix(unit)))? {
                break;
            }
            closed = unit;
        }
        require(
            closed > 0,
            "RECOVERY_RECONCILED_PREFIX_REQUIRED",
            "the native producer prefix must contain an original completed unit reconciliation",
        )?;
        let final_cut = exists(RECONCILIATION_FILE)?;
        require(
            !final_cut || closed == self.units.len(),
            "RECOVERY_RECONCILIATION_ORDER",
            "original final producer cut precedes an incomplete producer roster",
        )?;

        let mut planned_ordinal = 0;
        let mut earlier_recovery = std::collections::BTreeSet::new();
        if self.store.preload_recovery_pair(planned_ordinal)? {
            earlier_recovery.insert(planned_ordinal);
            planned_ordinal += 2;
        }
        for unit in 1..=closed {
            let basename = prefix(unit);
            for (suffix, limit) in [
                (occurrence::BEGIN_FILE, occurrence::MAX_BEGIN_BYTES),
                (commitment::CANDIDATE_FILE, commitment::MAX_PAYLOAD_BYTES),
                (commitment::COMMIT_FILE, commitment::MAX_COMMIT_BYTES),
                ("RECONCILIATION.json", occurrence::MAX_REGISTRATION_BYTES),
            ] {
                self.store
                    .retain_original_event(&format!("{basename}{suffix}"), limit)?;
            }
            for index in 1..=self.units[unit - 1].consumers.len() {
                for role in ["BEGIN", "CANDIDATE", "COMMIT"] {
                    self.store.retain_original_event(
                        &format!("{basename}CONSUMER-{index:06}-{role}.json"),
                        consumers::MAX_RECORD_BYTES,
                    )?;
                }
            }
            planned_ordinal += 2 * (1 + self.units[unit - 1].consumers.len()) + 1;
            if self.store.preload_recovery_pair(planned_ordinal)? && (unit < closed || final_cut) {
                earlier_recovery.insert(planned_ordinal);
                planned_ordinal += 2;
            }
        }
        if final_cut {
            self.store
                .retain_original_event(RECONCILIATION_FILE, occurrence::MAX_REGISTRATION_BYTES)?;
            planned_ordinal += 1;
            self.store.preload_recovery_pair(planned_ordinal)?;
        }
        self.checked()?;
        self.follow_retained_recovery(&earlier_recovery)?;
        for unit in 1..=closed {
            self.restore_reconciled_unit(unit)?;
            self.follow_retained_recovery(&earlier_recovery)?;
        }
        if final_cut {
            self.reconcile()?;
        }
        require(
            self.ordinal == planned_ordinal,
            "RECOVERY_EVENT_ORDINAL",
            "original event count differs from the verified prefix",
        )?;
        if evaluation_exists {
            require(
                self.final_cut.is_some(),
                "RECOVERY_EVALUATION_ORDER",
                "an original evaluation history requires final producer reconciliation",
            )?;
            if self.store.has_preloaded_recovery_pair(self.ordinal) {
                let tip = self
                    .store
                    .verify_recovery_predecessor(self.ordinal, &self.tip)?;
                self.evaluation_recovery_frontier = Some((self.ordinal + 2, tip));
            }
            return Ok(());
        }
        let (ordinal, receipt) =
            self.store
                .activate_reconciled_recovery(source, study, self.ordinal, &self.tip)?;
        if self.final_cut.is_some() {
            self.evaluation_recovery_frontier = Some((ordinal, receipt.identity().to_owned()));
        } else {
            self.ordinal = ordinal;
            self.tip = receipt.identity().to_owned();
        }
        Ok(())
    }

    fn follow_retained_recovery(
        &mut self,
        positions: &std::collections::BTreeSet<usize>,
    ) -> Result<()> {
        if positions.contains(&self.ordinal) {
            self.tip = self
                .store
                .verify_recovery_predecessor(self.ordinal, &self.tip)?;
            self.ordinal += 2;
        }
        Ok(())
    }

    fn restore_reconciled_unit(&mut self, unit: usize) -> Result<()> {
        let registered = &self.units[unit - 1];
        let generator = self.request_task(&registered.generator)?;
        let context = self.frame_context(unit, &generator.task);
        let previous = if unit == 1 {
            0
        } else {
            self.units[unit - 2].consumers.len()
        };
        self.store.serial_start_frame(context, previous)?;
        let begin = self.store.restore_original_begin(&generator.task)?;
        let (request, disposition, invocation, eligibility) =
            commitment::restore_reconciled_generator(&mut self.store, begin)?;
        self.ordinal += 2;
        self.tip = desc(&disposition)
            .get("event_tip")
            .and_then(Json::as_str)
            .expect("checked original generator event tip")
            .to_owned();
        self.accepted.push(AcceptedStep {
            selection: generator,
            request: NativeRequest::Generator(Box::new(request)),
            disposition,
            unit,
            invocation,
            eligibility,
        });
        for task in &registered.consumers {
            let selection = self.request_task(task)?;
            let NativeRequest::Generator(parent) =
                &self.accepted[registered.first_step - 1].request
            else {
                unreachable!("verified original unit begins with a generator");
            };
            let (request, disposition, invocation, eligibility) =
                self.store.restore_reconciled_consumer(parent, task)?;
            self.ordinal += 2;
            self.tip = id(&disposition).to_owned();
            self.accepted.push(AcceptedStep {
                selection,
                request: NativeRequest::Consumer(Box::new(request)),
                disposition,
                unit,
                invocation,
                eligibility,
            });
        }
        self.reconcile_unit(unit)?;
        Ok(())
    }

    #[cfg(test)]
    pub(crate) fn stage_candidate_for_recovery_control(&mut self, consumer: bool) {
        let generator = self.next_request().unwrap().unwrap();
        if consumer {
            self.step(&generator).unwrap();
            let next = self.next_request().unwrap().unwrap();
            let NativeRequest::Generator(parent) = &self.accepted[0].request else {
                panic!("the first producer must be a generator");
            };
            let begin = self
                .store
                .begin_consumer(parent, next.task_identity())
                .unwrap();
            let eligible = self
                .store
                .prepare_consumer_invocation(begin)
                .unwrap()
                .realize()
                .unwrap()
                .check_eligibility()
                .unwrap();
            let request = self.store.prepare_consumer_commitment(eligible).unwrap();
            self.store
                .stage_consumer_candidate_without_cut(&request)
                .unwrap_err();
        } else {
            let context = self.frame_context(1, generator.task_identity());
            self.store.serial_start_frame(context, 0).unwrap();
            let begin = self.store.begin(generator.task_identity()).unwrap();
            let eligible = self
                .store
                .prepare_invocation(begin)
                .unwrap()
                .realize()
                .unwrap()
                .check_eligibility()
                .unwrap();
            let request = self.store.prepare_commitment(eligible).unwrap();
            commitment::stage_candidate_without_cut(&mut self.store, &request).unwrap_err();
        }
    }

    fn frame_context(&self, unit: usize, task: &str) -> SerialFrameContext {
        SerialFrameContext {
            prefix: prefix(unit),
            begin_ordinal: self.ordinal + 1,
            generator: task.to_owned(),
            binding: Json::object(vec![
                ("schedule_identity", Json::string(id(&self.schedule))),
                ("unit_index", Json::number(unit)),
                ("record_prefix", Json::string(prefix(unit))),
                ("predecessor", Json::string(&self.tip)),
            ]),
        }
    }

    pub(crate) fn activate_unstarted_recovery(
        &mut self,
        source: &Path,
        study: Option<&str>,
    ) -> Result<occurrence::RecoveryReceipt> {
        let (ordinal, receipt) = self
            .store
            .activate_unstarted_recovery(source, study, &self.tip)?;
        self.ordinal = ordinal;
        self.tip = receipt.identity().to_owned();
        Ok(receipt)
    }

    pub fn path(&self) -> &Path {
        self.store.path()
    }
    pub fn executable_tasks(&self) -> &[String] {
        &self.execution
    }
    pub fn nonexecutable_task(&self) -> Option<&str> {
        self.roles
            .iter()
            .find(|r| r.role == "Evaluation" || r.role == "Declaration")
            .map(|r| r.identity.as_str())
    }
    pub fn completed_steps(&self) -> usize {
        self.accepted.len()
    }
    pub fn completed_units(&self) -> usize {
        self.unit_cuts.len()
    }
    pub fn prepared_json(&self) -> &str {
        &self.prepared_json
    }
    pub fn registration_json(&self) -> String {
        self.store.registration_json()
    }
    pub fn schedule_json(&self) -> String {
        self.schedule.render()
    }
    pub fn next_request(&self) -> Result<Option<StepRequest>> {
        self.checked()?;
        Ok(self
            .execution
            .get(self.accepted.len())
            .map(|task| StepRequest {
                schedule: id(&self.schedule).to_owned(),
                cursor: self.accepted.len() + 1,
                task: task.clone(),
            }))
    }
    pub fn request_task(&self, task: &str) -> Result<StepRequest> {
        self.checked()?;
        let cursor = self
            .execution
            .iter()
            .position(|t| t == task)
            .ok_or_else(|| {
                self.bind(SerialError::new(
                    "SERIAL_TASK_SCOPE",
                    "task is not an executable member of this original schedule",
                ))
            })?;
        Ok(StepRequest {
            schedule: id(&self.schedule).to_owned(),
            cursor: cursor + 1,
            task: task.to_owned(),
        })
    }
    fn bind(&self, mut error: SerialError) -> SerialError {
        error.store_accessed = true;
        error.audit = Some(self.audit(false));
        error
    }
    fn checked(&self) -> Result<()> {
        self.store.serial_check().map_err(|e| self.bind(e.into()))
    }
    pub fn step(&mut self, request: &StepRequest) -> Result<String> {
        self.step_at_fault(request, 0)
    }
    fn step_at_fault(&mut self, request: &StepRequest, fault_stage: u8) -> Result<String> {
        let result = self.step_inner(request, fault_stage);
        result.map_err(|e| {
            if self.active_step.is_some() {
                self.step_error.get_or_insert_with(|| e.code.to_owned());
                self.store.serial_hold(e.code);
            }
            self.bind(e)
        })
    }
    fn step_inner(&mut self, request: &StepRequest, fault_stage: u8) -> Result<String> {
        self.checked()?;
        require(
            request.schedule == id(&self.schedule)
                && request.cursor > 0
                && self.execution.get(request.cursor - 1) == Some(&request.task),
            "SERIAL_REQUEST_BINDING",
            "exact request does not bind this original schedule and task cursor",
        )?;
        if let Some(accepted) = self.accepted.get(request.cursor - 1) {
            self.replay_calls += 1;
            return Ok(accepted.disposition.render());
        }
        require(
            request.cursor == self.accepted.len() + 1,
            "SERIAL_TASK_ORDER",
            "only the next registered task can begin; future task selection has no effects",
        )?;
        require(
            self.final_cut.is_none(),
            "SERIAL_COMPLETE",
            "producer phase is already reconciled",
        )?;
        let unit_index = self
            .roles
            .iter()
            .find(|r| r.identity == request.task)
            .expect("scheduled task role")
            .unit;
        require(
            unit_index == self.unit_cuts.len() + 1,
            "SERIAL_UNIT_RECONCILIATION_REQUIRED",
            "the previous producer unit requires its exact reconciliation before another unit begins",
        )?;
        require(
            self.active_step.is_none(),
            "SERIAL_UNRESOLVED_STEP",
            "a previous local dispatch has no retained acknowledged step disposition",
        )?;
        self.active_step = Some(request.task.clone());
        let unit = &self.units[unit_index - 1];
        let generator = request.task == unit.generator;
        let (native, disposition, invocation, eligibility) = if generator {
            let context = self.frame_context(unit_index, &request.task);
            let previous = if unit_index == 1 {
                0
            } else {
                self.units[unit_index - 2].consumers.len()
            };
            fault(fault_stage, 9)?;
            self.store.serial_start_frame(context, previous)?;
            let begin = self.store.begin(&request.task)?;
            fault(fault_stage, 1)?;
            let invocation = self.store.prepare_invocation(begin)?;
            let invocation_json = invocation.to_json();
            let candidate = invocation.realize()?;
            fault(fault_stage, 2)?;
            let eligible = candidate.check_eligibility()?;
            let eligibility_json = eligible.to_json();
            let request = self.store.prepare_commitment(eligible)?;
            fault(fault_stage, 3)?;
            let disposition = self.store.commit(&request)?;
            fault(fault_stage, 4)?;
            (
                NativeRequest::Generator(Box::new(request)),
                disposition.evidence().clone(),
                invocation_json,
                eligibility_json,
            )
        } else {
            let parent_index = unit.first_step - 1;
            let NativeRequest::Generator(parent) = &self.accepted[parent_index].request else {
                unreachable!("unit begins with exact generator")
            };
            let begin = self.store.begin_consumer(parent, &request.task)?;
            fault(fault_stage, 5)?;
            let invocation = self.store.prepare_consumer_invocation(begin)?;
            let invocation_json = invocation.to_json();
            let candidate = invocation.realize()?;
            fault(fault_stage, 6)?;
            let eligible = candidate.check_eligibility()?;
            let eligibility_json = eligible.to_json();
            let request = self.store.prepare_consumer_commitment(eligible)?;
            fault(fault_stage, 7)?;
            let disposition = self.store.commit_consumer(&request)?;
            fault(fault_stage, 8)?;
            (
                NativeRequest::Consumer(Box::new(request)),
                disposition.evidence().clone(),
                invocation_json,
                eligibility_json,
            )
        };
        // Retain native request and disposition before exposing acknowledgement.
        // Exact repeats never reopen this unit or invoke the native producer.
        self.ordinal += 2;
        self.tip = if generator {
            desc(&disposition)
                .get("event_tip")
                .and_then(Json::as_str)
                .expect("generator event tip")
                .to_owned()
        } else {
            id(&disposition).to_owned()
        };
        let result = disposition.render();
        self.accepted.push(AcceptedStep {
            selection: request.clone(),
            request: native,
            disposition,
            unit: unit_index,
            invocation,
            eligibility,
        });
        self.active_step = None;
        if self.store.serial_history_bytes() > self.resources.history {
            self.store.serial_hold("SERIAL_HISTORY_LIMIT");
            return Err(SerialError::new(
                "SERIAL_HISTORY_LIMIT",
                "retained record history exceeds the registered aggregate upper bound",
            ));
        }
        Ok(result)
    }
    pub fn resolve(&mut self, request: &StepRequest) -> Result<String> {
        self.checked()?;
        require(
            request.schedule == id(&self.schedule) && request.cursor > 0,
            "SERIAL_REQUEST_BINDING",
            "resolution requires the original schedule selection",
        )
        .map_err(|e| self.bind(e))?;
        let accepted = self
            .accepted
            .get(request.cursor - 1)
            .filter(|a| a.selection.task == request.task)
            .ok_or_else(|| {
                self.bind(SerialError::new(
                    "SERIAL_UNRESOLVED_REQUEST",
                    "only an exactly recorded accepted step can be resolved",
                ))
            })?;
        self.resolution_calls += 1;
        Ok(accepted.disposition.render())
    }
    pub fn pending_unit_reconciliation(&self) -> Option<usize> {
        let unit = self.units.get(self.unit_cuts.len())?;
        (self.accepted.len() == unit.first_step + unit.consumers.len()).then_some(unit.index)
    }
    fn task_rows(&self, unit: Option<usize>, usable: bool) -> Json {
        let accepted: BTreeMap<_, _> = self
            .accepted
            .iter()
            .map(|a| (a.selection.task.as_str(), a))
            .collect();
        Json::Array(
            self.roles
                .iter()
                .filter(|r| unit.is_none_or(|u| r.unit == u))
                .map(|r| {
                    let admitted = accepted.get(r.identity.as_str());
                    let (state, outcome, usability, reason, commit) = if r.role == "Declaration" {
                        (
                            "VerifiedDeclaration",
                            Json::Null,
                            "DeclarationOnly",
                            Json::Null,
                            Json::Null,
                        )
                    } else if r.role == "NotApplicable" {
                        (
                            "VerifiedNonapplicability",
                            Json::string("NotApplicable"),
                            "NoScientificResult",
                            Json::string("RegisteredFamilyNotSelected"),
                            Json::Null,
                        )
                    } else if r.role == "Evaluation" {
                        (
                            "DeferredEvaluation",
                            Json::Null,
                            "Unavailable",
                            Json::string("EvaluationIsOutsideThisProducerIncrement"),
                            Json::Null,
                        )
                    } else if let Some(a) = admitted {
                        let (outcome, reason) = outcome(&a.disposition, r.role == "Generator");
                        let unavailable = outcome.as_str() == Some("NumericalUnavailable");
                        (
                            "Committed",
                            outcome,
                            if !usable {
                                "Held"
                            } else if unavailable {
                                "Unavailable"
                            } else {
                                "RequiresExactLiveConsumerGrant"
                            },
                            reason,
                            Json::string(id(&a.disposition)),
                        )
                    } else if self.active_step.as_deref() == Some(r.identity.as_str()) {
                        if let Some(cut) = self.store.serial_recorded_cut(&r.identity) {
                            let (outcome, reason) = outcome(cut, r.role == "Generator");
                            (
                                "CommittedDispositionUnacknowledged",
                                outcome,
                                "Held",
                                reason,
                                Json::string(id(cut)),
                            )
                        } else {
                            let progress = self.store.serial_progress();
                            let frame = progress.as_array().and_then(|frames| {
                                frames.iter().find(|f| {
                                    f.get("serial_context")
                                        .and_then(|c| c.get("unit_index"))
                                        .and_then(Json::as_number)
                                        == Some(r.unit)
                                })
                            });
                            let unconfirmed = if r.role == "Generator" {
                                frame
                                    .and_then(|f| f.get("commitment_progress"))
                                    .and_then(|p| p.get("commitment_may_be_published"))
                                    == Some(&Json::Bool(true))
                            } else {
                                frame
                                    .and_then(|f| f.get("consumer_progress"))
                                    .and_then(|p| p.get("publication_unconfirmed"))
                                    == Some(&Json::Bool(true))
                            };
                            (
                                if unconfirmed {
                                    "PublicationUnconfirmed"
                                } else {
                                    "DispatchUnresolved"
                                },
                                Json::Null,
                                "Held",
                                self.step_error.as_ref().map_or_else(
                                    || Json::string("LocalAttemptUnresolved"),
                                    Json::string,
                                ),
                                Json::Null,
                            )
                        }
                    } else {
                        (
                            "RegisteredPending",
                            Json::Null,
                            "Unavailable",
                            Json::string("NotExecuted"),
                            Json::Null,
                        )
                    };
                    Json::object(vec![
                        ("task_identity", Json::string(&r.identity)),
                        ("unit_index", Json::number(r.unit)),
                        ("role", Json::string(r.role)),
                        ("operation", Json::string(&r.operation)),
                        ("revision", r.revision.clone()),
                        ("state", Json::string(state)),
                        ("outcome", outcome),
                        ("current_usability", Json::string(usability)),
                        ("reason", reason),
                        ("commit_identity", commit),
                    ])
                })
                .collect(),
        )
    }
    fn counts(&self) -> Json {
        let unresolved = usize::from(self.active_step.is_some());
        let frames = self.store.serial_progress();
        let mut generators = 0usize;
        let mut consumers = 0usize;
        let mut uncertain = false;
        for frame in frames.as_array().expect("native progress array") {
            match frame
                .get("commitment_progress")
                .and_then(|p| p.get("committed_task_versions"))
                .and_then(Json::as_number)
            {
                Some(n) => generators += n,
                None => uncertain = true,
            }
            let progress = frame.get("consumer_progress").expect("consumer progress");
            consumers += progress
                .get("committed_task_versions")
                .and_then(Json::as_number)
                .expect("known accepted consumer history");
            uncertain |= progress.get("publication_unconfirmed") == Some(&Json::Bool(true));
        }
        Json::object(vec![
            (
                "acknowledged_step_dispositions",
                Json::number(self.accepted.len()),
            ),
            ("registered_tasks", Json::number(self.roles.len())),
            (
                "verified_declarations",
                Json::number(
                    self.roles
                        .iter()
                        .filter(|r| r.role == "Declaration")
                        .count(),
                ),
            ),
            ("committed_generator_tasks", Json::number(generators)),
            ("committed_consumer_tasks", Json::number(consumers)),
            (
                "committed_task_versions",
                if uncertain {
                    Json::Null
                } else {
                    Json::number(generators + consumers)
                },
            ),
            (
                "acknowledged_committed_task_versions",
                Json::number(generators + consumers),
            ),
            ("additional_publication_unconfirmed", Json::Bool(uncertain)),
            ("unresolved_dispatch_tasks", Json::number(unresolved)),
            (
                "registered_pending_tasks",
                Json::number(self.execution.len() - self.accepted.len() - unresolved),
            ),
            (
                "deferred_evaluation_tasks",
                Json::number(self.roles.iter().filter(|r| r.role == "Evaluation").count()),
            ),
            (
                "producer_units_reconciled",
                Json::number(self.unit_cuts.len()),
            ),
            ("scientific_units_completed", Json::number(0)),
            ("evaluation_tasks_completed", Json::number(0)),
            ("contributions", Json::number(0)),
            ("reports", Json::number(0)),
        ])
    }
    pub fn reconcile_unit(&mut self, unit: usize) -> Result<String> {
        self.reconcile_unit_at_fault(unit, 0)
    }
    pub(crate) fn reconcile_unit_at_fault(&mut self, unit: usize, fault: u8) -> Result<String> {
        let result = self.reconcile_unit_inner(unit, fault);
        result.map_err(|e| self.bind(e))
    }
    fn reconcile_unit_inner(&mut self, unit: usize, fault: u8) -> Result<String> {
        self.checked()?;
        require(
            unit > 0 && unit <= self.units.len(),
            "SERIAL_UNIT_SCOPE",
            "unit reconciliation selects an original registered unit",
        )?;
        if let Some(cut) = self.unit_cuts.get(unit - 1) {
            self.completion_replays += 1;
            return Ok(cut.render());
        }
        require(
            self.pending_unit_reconciliation() == Some(unit)
                && self
                    .store
                    .serial_current_resolved(self.units[unit - 1].consumers.len()),
            "SERIAL_UNIT_INCOMPLETE",
            "all original producer tasks and local attempts must resolve before unit reconciliation",
        )?;
        let cut = envelope(
            "simlang/serial/unit-reconciliation/v1",
            Json::object(vec![
                (
                    "schema",
                    Json::string("SimLang-Serial-UnitReconciliation-v1"),
                ),
                ("profile", Json::string(self.resources.profile.id())),
                ("schedule_identity", Json::string(id(&self.schedule))),
                (
                    "registration_identity",
                    Json::string(self.store.serial_registration_identity()),
                ),
                ("unit_index", Json::number(unit)),
                ("scenario", Json::string(&self.units[unit - 1].scenario)),
                (
                    "replicate",
                    Json::number(self.units[unit - 1].replicate as usize),
                ),
                ("event_ordinal", Json::number(self.ordinal + 1)),
                ("predecessor", Json::string(&self.tip)),
                (
                    "status",
                    Json::string("ProducerPhaseCompleteEvaluationDeferred"),
                ),
                ("tasks", self.task_rows(Some(unit), true)),
                ("all_executable_unit_tasks_reconciled", Json::Bool(true)),
                ("scientific_units_completed", Json::number(0)),
                ("evaluation_tasks_completed", Json::number(0)),
                ("contributions", Json::number(0)),
                ("reports", Json::number(0)),
                ("resume_authorized", Json::Bool(false)),
            ]),
        )?;
        self.store.serial_publish_at_fault(
            &format!("{}RECONCILIATION.json", prefix(unit)),
            cut.render(),
            fault,
        )?;
        self.ordinal += 1;
        self.tip = id(&cut).to_owned();
        let result = cut.render();
        self.unit_cuts.push(cut);
        Ok(result)
    }
    pub fn reconcile(&mut self) -> Result<String> {
        let result = self.reconcile_inner();
        result.map_err(|e| self.bind(e))
    }
    fn reconcile_inner(&mut self) -> Result<String> {
        self.checked()?;
        if let Some(cut) = &self.final_cut {
            self.completion_replays += 1;
            return Ok(cut.render());
        }
        require(
            self.unit_cuts.len() == self.units.len() && self.accepted.len() == self.execution.len(),
            "SERIAL_STUDY_INCOMPLETE",
            "complete original unit roster must be reconciled before final producer reconciliation",
        )?;
        let cut = envelope(
            "simlang/serial/reconciliation/v1",
            Json::object(vec![
                ("schema", Json::string("SimLang-Serial-Reconciliation-v1")),
                ("profile", Json::string(self.resources.profile.id())),
                ("schedule_identity", Json::string(id(&self.schedule))),
                (
                    "registration_identity",
                    Json::string(self.store.serial_registration_identity()),
                ),
                ("event_ordinal", Json::number(self.ordinal + 1)),
                ("predecessor", Json::string(&self.tip)),
                (
                    "status",
                    Json::string("CompleteProducerRosterReconciledEvaluationDeferred"),
                ),
                (
                    "unit_reconciliations",
                    Json::Array(self.unit_cuts.iter().map(|c| Json::string(id(c))).collect()),
                ),
                ("tasks", self.task_rows(None, true)),
                ("counts", self.counts()),
                ("all_executable_tasks_reconciled", Json::Bool(true)),
                ("scientific_units_completed", Json::number(0)),
                ("evaluation_tasks_completed", Json::number(0)),
                ("contributions", Json::number(0)),
                ("reports", Json::number(0)),
                ("resume_authorized", Json::Bool(false)),
            ]),
        )?;
        self.store
            .serial_publish(RECONCILIATION_FILE, cut.render())?;
        self.ordinal += 1;
        self.tip = id(&cut).to_owned();
        let result = cut.render();
        self.final_cut = Some(cut);
        Ok(result)
    }
    pub fn reconciliation_json(&self) -> Option<String> {
        self.final_cut.as_ref().map(Json::render)
    }
    pub fn audit_json(&self) -> Result<String> {
        self.checked()?;
        Ok(self.audit(true).render())
    }
    pub fn historical_audit_json(&self) -> String {
        self.audit(false).render()
    }
    fn audit(&self, verified: bool) -> Json {
        let frames = self.store.serial_progress();
        let frames_list = frames.as_array().expect("frame array");
        let sum = |progress: &str, key: &str| -> Json {
            let mut n = 0usize;
            for frame in frames_list {
                match frame
                    .get(progress)
                    .and_then(|p| p.get(key))
                    .and_then(Json::as_number)
                {
                    Some(v) => n += v,
                    None => return Json::Null,
                }
            }
            Json::number(n)
        };
        Json::object(vec![
            ("schema", Json::string("SimLang-Serial-Audit-v1")),
            ("profile", Json::string(self.resources.profile.id())),
            ("schedule_identity", Json::string(id(&self.schedule))),
            ("current_access_verified", Json::Bool(verified)),
            ("event_ordinal", Json::number(self.ordinal)),
            ("event_tip", Json::string(&self.tip)),
            ("frames", frames.clone()),
            (
                "steps",
                Json::Array(self.accepted.iter().map(AcceptedStep::json).collect()),
            ),
            ("counts", self.counts()),
            ("tasks", self.task_rows(None, verified)),
            (
                "unresolved_step_task",
                self.active_step.as_ref().map_or(Json::Null, Json::string),
            ),
            (
                "unresolved_step_reason",
                self.step_error.as_ref().map_or(Json::Null, Json::string),
            ),
            (
                "primitive_words_consumed",
                sum("invocation_progress", "primitive_words_consumed"),
            ),
            (
                "normal_transform_calls",
                sum("invocation_progress", "normal_transform_calls"),
            ),
            (
                "poisson_inverse_cdf_calls",
                sum("invocation_progress", "poisson_inverse_cdf_calls"),
            ),
            (
                "generator_invocations",
                sum("invocation_progress", "invocations_started"),
            ),
            (
                "native_generator_committed_task_versions",
                sum("commitment_progress", "committed_task_versions"),
            ),
            (
                "native_consumer_committed_task_versions",
                sum("consumer_progress", "committed_task_versions"),
            ),
            (
                "consumer_invocations",
                sum("consumer_progress", "consumer_invocations"),
            ),
            (
                "method_invocations",
                sum("consumer_progress", "method_invocations"),
            ),
            (
                "consumer_primitive_words_consumed",
                sum("consumer_progress", "primitive_words_consumed"),
            ),
            (
                "consumer_normal_transformations",
                sum("consumer_progress", "normal_transformations"),
            ),
            (
                "retained_history_bytes",
                Json::number(self.store.serial_history_bytes()),
            ),
            ("exact_step_replays", Json::number(self.replay_calls)),
            ("resolution_calls", Json::number(self.resolution_calls)),
            ("completion_replays", Json::number(self.completion_replays)),
            ("scientific_units_completed", Json::number(0)),
            ("reports", Json::number(0)),
            (
                "recovered_executions",
                Json::number(usize::from(self.has_recovered_owner())),
            ),
            (
                "verified_original_primitive_steps",
                sum("invocation_progress", "verification_primitive_steps"),
            ),
            ("resume_authorized", Json::Bool(false)),
        ])
    }
}

impl SerialStudy {
    pub(crate) fn has_recovered_owner(&self) -> bool {
        self.store.has_recovered_owner()
    }

    pub(crate) fn evaluation_owner_identity(&self) -> &str {
        self.store.serial_registration_identity()
    }
    pub(crate) fn evaluation_document(&self) -> &VerifiedDocument {
        self.store.consumer_document()
    }
    pub(crate) fn evaluation_base(&self) -> Result<(Json, usize, String)> {
        self.checked()?;
        let cut = self.final_cut.as_ref().ok_or_else(|| {
            self.bind(SerialError::new(
                "EVALUATION_PRODUCERS_INCOMPLETE",
                "complete original producer reconciliation is required",
            ))
        })?;
        require(
            self.active_step.is_none() && self.accepted.len() == self.execution.len(),
            "EVALUATION_PRODUCERS_INCOMPLETE",
            "all original producer dispositions must be acknowledged",
        )?;
        let (ordinal, tip) = self
            .evaluation_recovery_frontier
            .clone()
            .unwrap_or_else(|| (self.ordinal, self.tip.clone()));
        Ok((cut.clone(), ordinal, tip))
    }
    pub(crate) fn verify_retained_evaluation_record(&self, name: &str, bytes: &str) -> Result<()> {
        self.checked()?;
        require(
            self.store.retained_record_bytes(name)? == bytes,
            "RECOVERY_EVALUATION_RECORD",
            "retained evaluation record differs from the native projection of its original evidence",
        )
    }

    pub(crate) fn verify_evaluation_recovery_predecessor(
        &self,
        ordinal: usize,
        tip: &str,
    ) -> Result<String> {
        Ok(self.store.verify_recovery_predecessor(ordinal, tip)?)
    }

    pub(crate) fn activate_recovered_evaluation(
        &mut self,
        source: &Path,
        study: Option<&str>,
        ordinal: usize,
        tip: &str,
    ) -> Result<(usize, occurrence::RecoveryReceipt)> {
        Ok(self
            .store
            .activate_reconciled_recovery(source, study, ordinal, tip)?)
    }

    pub(crate) fn evaluation_check(&self) -> Result<()> {
        self.checked()
    }
    pub(crate) fn evaluation_publish(
        &mut self,
        name: &str,
        bytes: String,
        fault: u8,
    ) -> Result<()> {
        self.store
            .serial_publish_at_fault(name, bytes, fault)
            .map_err(|e| self.bind(e.into()))
    }
    pub(crate) fn evaluation_hold(&self, reason: &str) {
        self.store.serial_hold(reason);
    }
    pub(crate) fn evaluation_history_bytes(&self) -> usize {
        self.store.serial_history_bytes()
    }
    pub(crate) fn evaluation_operand(&self, task: &str) -> Result<consumers::EvaluationOperand> {
        self.evaluation_base()?;
        let accepted = self
            .accepted
            .iter()
            .find(|a| a.selection.task == task && matches!(a.request, NativeRequest::Consumer(_)))
            .ok_or_else(|| {
                self.bind(SerialError::new(
                    "EVALUATION_OPERAND",
                    "original acknowledged consumer is required",
                ))
            })?;
        let operand = self.store.evaluation_operand(task)?.ok_or_else(|| {
            self.bind(SerialError::new(
                "EVALUATION_OPERAND",
                "original typed operand is absent",
            ))
        })?;
        require(
            id(&operand.cut) == id(&accepted.disposition),
            "EVALUATION_OPERAND",
            "typed result differs from the acknowledged original disposition",
        )?;
        Ok(operand)
    }
}

fn outcome(cut: &Json, generator: bool) -> (Json, Json) {
    let result = if generator {
        desc(cut)
            .get("receipt")
            .and_then(|r| r.get("descriptor"))
            .and_then(|r| r.get("outputs"))
            .and_then(Json::as_array)
            .and_then(|outputs| outputs.first())
            .and_then(|p| p.get("descriptor"))
    } else {
        desc(cut)
            .get("accepted_result")
            .and_then(|r| r.get("result"))
    };
    let status = result
        .and_then(|r| r.get("status"))
        .cloned()
        .unwrap_or(Json::Null);
    let reason = if status.as_str() == Some("NumericalUnavailable") {
        Json::object(vec![
            (
                "code",
                result
                    .and_then(|r| r.get("code"))
                    .cloned()
                    .unwrap_or(Json::Null),
            ),
            (
                "reason",
                result
                    .and_then(|r| r.get("reason"))
                    .cloned()
                    .unwrap_or(Json::Null),
            ),
        ])
    } else {
        Json::Null
    };
    (status, reason)
}

fn fault(selected: u8, point: u8) -> Result<()> {
    #[cfg(test)]
    if selected == point {
        return Err(SerialError::new(
            "SERIAL_TEST_FAULT",
            format!("retained serial boundary {point}"),
        ));
    }
    let _ = (selected, point);
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checked::check_and_plan;
    use std::os::unix::fs::{DirBuilderExt, MetadataExt, PermissionsExt};
    use std::path::PathBuf;
    use std::sync::atomic::{AtomicUsize, Ordering};
    const MEAN: &str = include_str!("../../../examples/SampleMeanDemo.sl");
    const BOTH: &str = include_str!("../../../examples/NormalLocationAndVariance.sl");
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    struct Root(PathBuf);
    impl Root {
        fn new() -> Self {
            let path = std::env::temp_dir().join(format!(
                "simlang-serial-{}-{}",
                std::process::id(),
                NEXT.fetch_add(1, Ordering::Relaxed)
            ));
            fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
            Self(path)
        }
    }
    impl Drop for Root {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    fn prepared(source: &str) -> PreparedSerial {
        prepare(
            &check_and_plan(source.as_bytes(), "fixture.sl", None).unwrap(),
            OccurrenceOptions::new("serial-native-test"),
        )
        .unwrap()
    }
    fn fresh(source: &str) -> (Root, SerialStudy) {
        let root = Root::new();
        let study = prepared(source).create_under_root(&root.0).unwrap();
        (root, study)
    }
    fn finish(study: &mut SerialStudy) {
        while let Some(request) = study.next_request().unwrap() {
            study.step(&request).unwrap();
            if let Some(unit) = study.pending_unit_reconciliation() {
                study.reconcile_unit(unit).unwrap();
            }
        }
        study.reconcile().unwrap();
    }
    fn finish_units(study: &mut SerialStudy, target: usize) {
        while study.completed_units() < target {
            let request = study.next_request().unwrap().unwrap();
            study.step(&request).unwrap();
            if let Some(unit) = study.pending_unit_reconciliation() {
                study.reconcile_unit(unit).unwrap();
            }
        }
    }
    fn count(value: &Json, key: &str) -> usize {
        value.get(key).and_then(Json::as_number).unwrap()
    }
    fn row<'a>(value: &'a Json, task: &str) -> &'a Json {
        value
            .get("tasks")
            .and_then(Json::as_array)
            .unwrap()
            .iter()
            .find(|r| r.get("task_identity").and_then(Json::as_str) == Some(task))
            .unwrap()
    }
    fn files(study: &SerialStudy) -> BTreeMap<String, (u64, u64, String)> {
        files_at(study.path())
    }
    fn files_at(path: &Path) -> BTreeMap<String, (u64, u64, String)> {
        fs::read_dir(path)
            .unwrap()
            .map(|entry| {
                let entry = entry.unwrap();
                let meta = entry.metadata().unwrap();
                (
                    entry.file_name().into_string().unwrap(),
                    (
                        meta.ino(),
                        meta.len(),
                        fs::read_to_string(entry.path()).unwrap(),
                    ),
                )
            })
            .collect()
    }
    #[test]
    fn original_recovery_does_not_promote_uncommitted_generator_or_consumer_candidates() {
        for consumer in [false, true] {
            let sources = Root::new();
            let source = sources.0.join("original.sl");
            fs::write(&source, MEAN).unwrap();
            let root = Root::new();
            let document = check_and_plan(MEAN.as_bytes(), source.to_str().unwrap(), None).unwrap();
            let mut study =
                crate::evaluation::prepare(&document, OccurrenceOptions::new("candidate-refusal"))
                    .unwrap()
                    .create_under_root(&root.0)
                    .unwrap();
            // Use the same native serial coordinator and storage transition
            // functions as a real attempt, stopping before its commit exists.
            study
                .producer_mut()
                .unwrap()
                .stage_candidate_for_recovery_control(consumer);
            let path = study.path().to_owned();
            let candidate = if consumer {
                "UNIT-000001-CONSUMER-000001-CANDIDATE.json"
            } else {
                "UNIT-000001-CANDIDATE.json"
            };
            assert!(path.join(candidate).is_file());
            assert!(!path.join(candidate.replace("CANDIDATE", "COMMIT")).exists());
            let before = files_at(&path);
            drop(study);
            assert!(
                crate::evaluation::recover_original(
                    &source,
                    &root.0,
                    None,
                    OccurrenceOptions::new("candidate-refusal")
                )
                .is_err()
            );
            assert_eq!(files_at(&path), before);
        }
    }

    #[test]
    fn complete_original_study_has_one_global_chain_and_explicit_deferred_evaluation() {
        let (_root, mut study) = fresh(MEAN);
        finish(&mut study);
        assert_eq!(study.units.len(), 4);
        assert_eq!(study.accepted.len(), 24);
        assert_eq!(study.ordinal, 53);
        let audit = study.audit(true);
        let counts = audit.get("counts").unwrap();
        assert_eq!(count(counts, "registered_tasks"), 48);
        assert_eq!(count(counts, "verified_declarations"), 16);
        assert_eq!(count(counts, "committed_task_versions"), 24);
        assert_eq!(count(counts, "deferred_evaluation_tasks"), 8);
        assert_eq!(count(counts, "scientific_units_completed"), 0);
        assert_eq!(count(&audit, "primitive_words_consumed"), 32);
        assert_eq!(files(&study).len() + 1, study.resources.records);
        let progress = study.store.serial_progress();
        for (index, frame) in progress.as_array().unwrap().iter().enumerate() {
            assert_eq!(count(frame, "begin_ordinal"), 1 + 13 * index);
            let predecessor = frame
                .get("serial_context")
                .unwrap()
                .get("predecessor")
                .unwrap();
            assert_eq!(
                predecessor,
                &Json::string(if index == 0 {
                    id(&study.schedule)
                } else {
                    id(&study.unit_cuts[index - 1])
                })
            );
        }
        for step in &study.accepted {
            assert_eq!(
                count(desc(&step.disposition), "event_ordinal"),
                2 * step.selection.cursor + step.unit - 1
            );
        }
        assert_eq!(
            desc(study.final_cut.as_ref().unwrap()).get("predecessor"),
            Some(&Json::string(id(study.unit_cuts.last().unwrap())))
        );
        assert_eq!(count(desc(study.final_cut.as_ref().unwrap()), "reports"), 0);
    }
    #[test]
    fn all_scenarios_and_replicates_retain_original_registration_and_assignments() {
        let source = BOTH.replace("replicates = 4", "replicates = 1");
        let (_root, mut study) = fresh(&source);
        let registration = study.registration_json();
        finish(&mut study);
        assert_eq!(study.registration_json(), registration);
        assert_eq!(study.units.len(), 2);
        assert_eq!(study.accepted.len(), 40);
        assert_ne!(study.units[0].scenario, study.units[1].scenario);
        assert!(study.units.iter().all(|u| u.replicate == 1));
        assert_eq!(count(&study.audit(true), "primitive_words_consumed"), 24);
        assert_eq!(count(&study.counts(), "deferred_evaluation_tasks"), 6);
    }
    #[test]
    fn exact_generator_and_consumer_replays_after_descendants_preserve_all_files_and_work() {
        let (_root, mut study) = fresh(&MEAN.replace("replicates = 4", "replicates = 2"));
        let first = study.next_request().unwrap().unwrap();
        let g = study.step(&first).unwrap();
        let second = study.next_request().unwrap().unwrap();
        let c = study.step(&second).unwrap();
        finish(&mut study);
        let before = files(&study);
        let words = count(&study.audit(true), "primitive_words_consumed");
        let unit = study.unit_cuts[0].render();
        let final_cut = study.final_cut.as_ref().unwrap().render();
        assert_eq!(study.step(&first).unwrap(), g);
        assert_eq!(study.resolve(&first).unwrap(), g);
        assert_eq!(study.step(&second).unwrap(), c);
        assert_eq!(study.resolve(&second).unwrap(), c);
        assert_eq!(study.reconcile_unit(1).unwrap(), unit);
        assert_eq!(study.reconcile().unwrap(), final_cut);
        assert_eq!(files(&study), before);
        assert_eq!(count(&study.audit(true), "primitive_words_consumed"), words);
        assert_eq!(study.replay_calls, 2);
        assert_eq!(study.resolution_calls, 2);
        assert_eq!(study.completion_replays, 2);
    }
    #[test]
    fn unknown_nonproducer_future_and_foreign_selections_have_no_effects() {
        let (_root, mut study) = fresh(MEAN);
        let before = files(&study);
        assert_eq!(
            study.request_task("unknown").unwrap_err().code,
            "SERIAL_TASK_SCOPE"
        );
        assert_eq!(
            study
                .request_task(study.nonexecutable_task().unwrap())
                .unwrap_err()
                .code,
            "SERIAL_TASK_SCOPE"
        );
        let future = study.request_task(study.execution.last().unwrap()).unwrap();
        assert_eq!(study.step(&future).unwrap_err().code, "SERIAL_TASK_ORDER");
        let (_other_root, other) = fresh(MEAN);
        let foreign = other.next_request().unwrap().unwrap();
        assert_eq!(
            study.step(&foreign).unwrap_err().code,
            "SERIAL_REQUEST_BINDING"
        );
        assert_eq!(files(&study), before);
        assert_eq!(count(&study.audit(true), "primitive_words_consumed"), 0);
        assert!(study.store.serial_progress().as_array().unwrap().is_empty());
    }
    #[test]
    fn next_unit_requires_the_exact_completed_predecessor_reconciliation() {
        let (_root, mut study) = fresh(MEAN);
        assert_eq!(
            study.reconcile_unit(1).unwrap_err().code,
            "SERIAL_UNIT_INCOMPLETE"
        );
        assert_eq!(
            study.reconcile().unwrap_err().code,
            "SERIAL_STUDY_INCOMPLETE"
        );
        for _ in 0..6 {
            let next = study.next_request().unwrap().unwrap();
            study.step(&next).unwrap();
        }
        let next = study.next_request().unwrap().unwrap();
        let before = files(&study);
        assert_eq!(
            study.step(&next).unwrap_err().code,
            "SERIAL_UNIT_RECONCILIATION_REQUIRED"
        );
        assert_eq!(files(&study), before);
        study.reconcile_unit(1).unwrap();
        study.step(&next).unwrap();
        assert_eq!(study.accepted.len(), 7);
        assert_eq!(study.ordinal, 15);
    }
    #[test]
    fn durable_begin_fault_distinguishes_unresolved_dispatch_from_unstarted_tasks() {
        let (_root, mut study) = fresh(MEAN);
        let first = study.next_request().unwrap().unwrap();
        let error = study.step_at_fault(&first, 1).unwrap_err();
        assert_eq!(error.code, "SERIAL_TEST_FAULT");
        let audit = error.audit.unwrap();
        assert_eq!(
            row(&audit, &first.task).get("state").and_then(Json::as_str),
            Some("DispatchUnresolved")
        );
        let later = &study.execution[1];
        assert_eq!(
            row(&audit, later).get("reason").and_then(Json::as_str),
            Some("NotExecuted")
        );
        assert_eq!(
            count(audit.get("counts").unwrap(), "registered_pending_tasks"),
            23
        );
        assert_eq!(
            count(audit.get("counts").unwrap(), "unresolved_dispatch_tasks"),
            1
        );
        assert_eq!(count(&audit, "primitive_words_consumed"), 0);
        assert!(study.path().join("UNIT-000001-BEGIN.json").exists());
        let before = files(&study);
        assert!(study.step(&first).is_err());
        assert_eq!(files(&study), before);
    }
    #[test]
    fn positive_work_failure_in_later_unit_preserves_every_prior_commit_and_current_words() {
        let (_root, mut study) = fresh(MEAN);
        finish_units(&mut study, 1);
        let previous: Vec<_> = study
            .accepted
            .iter()
            .map(|s| s.disposition.clone())
            .collect();
        let next = study.next_request().unwrap().unwrap();
        let error = study.step_at_fault(&next, 2).unwrap_err();
        let audit = error.audit.unwrap();
        assert_eq!(count(&audit, "primitive_words_consumed"), 16);
        assert_eq!(count(&audit, "generator_invocations"), 2);
        assert_eq!(
            count(audit.get("counts").unwrap(), "committed_task_versions"),
            6
        );
        assert_eq!(
            count(audit.get("counts").unwrap(), "registered_pending_tasks"),
            17
        );
        assert_eq!(
            row(&audit, &next.task).get("state").and_then(Json::as_str),
            Some("DispatchUnresolved")
        );
        assert_eq!(
            study
                .accepted
                .iter()
                .map(|s| s.disposition.clone())
                .collect::<Vec<_>>(),
            previous
        );
        assert!(!study.path().join("UNIT-000003-BEGIN.json").exists());
    }
    #[test]
    fn durable_native_commit_without_coordinator_ack_remains_positive_and_held() {
        let (_root, mut study) = fresh(MEAN);
        let next = study.next_request().unwrap().unwrap();
        let error = study.step_at_fault(&next, 4).unwrap_err();
        let audit = error.audit.unwrap();
        assert_eq!(count(&audit, "primitive_words_consumed"), 8);
        assert_eq!(study.accepted.len(), 0);
        assert_eq!(
            count(audit.get("counts").unwrap(), "committed_task_versions"),
            1
        );
        assert_eq!(
            count(
                audit.get("counts").unwrap(),
                "acknowledged_step_dispositions"
            ),
            0
        );
        let task = row(&audit, &next.task);
        assert_eq!(
            task.get("state").and_then(Json::as_str),
            Some("CommittedDispositionUnacknowledged")
        );
        assert_eq!(
            task.get("commit_identity"),
            Some(&Json::string(id(study
                .store
                .serial_recorded_cut(&next.task)
                .unwrap())))
        );
        assert!(study.resolve(&next).is_err());
        assert!(study.next_request().is_err());
    }
    #[test]
    fn archived_byte_identical_replacement_holds_all_access_and_retains_positive_history() {
        let (_root, mut study) = fresh(MEAN);
        finish_units(&mut study, 2);
        let first = study.accepted[0].selection.clone();
        let path = study.path().join("UNIT-000001-CONSUMER-000001-COMMIT.json");
        let bytes = fs::read(&path).unwrap();
        fs::remove_file(&path).unwrap();
        fs::write(&path, &bytes).unwrap();
        fs::set_permissions(&path, fs::Permissions::from_mode(0o600)).unwrap();
        let error = study.next_request().unwrap_err();
        let audit = error.audit.unwrap();
        assert_eq!(count(&audit, "primitive_words_consumed"), 16);
        assert_eq!(
            count(audit.get("counts").unwrap(), "committed_task_versions"),
            12
        );
        for frame in audit.get("frames").and_then(Json::as_array).unwrap() {
            assert_eq!(
                frame
                    .get("commitment_progress")
                    .unwrap()
                    .get("current_commitment_cut_verified"),
                Some(&Json::Bool(false))
            );
        }
        assert!(study.step(&first).is_err());
        assert!(!study.path().join("UNIT-000003-BEGIN.json").exists());
    }
    #[test]
    fn numerical_unavailability_preserves_reason_available_sibling_and_complete_accounting() {
        let source = MEAN.replace("replicates = 4", "replicates = 1").replace("m = mean(X)", "m = mean(X)\n    d = m - m\n    se = sqrt(1 / (d^2))").replace("output estimate : Estimate(T) = m", "output estimate : Estimate(T) = m\n    output standard_error : StandardError(T) = se");
        let (_root, mut study) = fresh(&source);
        finish(&mut study);
        let rows = study.task_rows(None, true);
        let unavailable: Vec<_> = rows
            .as_array()
            .unwrap()
            .iter()
            .filter(|r| r.get("outcome").and_then(Json::as_str) == Some("NumericalUnavailable"))
            .collect();
        assert!(!unavailable.is_empty());
        for row in unavailable {
            assert_eq!(row.get("state").and_then(Json::as_str), Some("Committed"));
            assert_eq!(
                row.get("current_usability").and_then(Json::as_str),
                Some("Unavailable")
            );
            assert_ne!(row.get("reason"), Some(&Json::Null));
        }
        assert!(
            rows.as_array()
                .unwrap()
                .iter()
                .any(
                    |r| r.get("operation").and_then(Json::as_str) == Some("role.Estimate")
                        && r.get("outcome").and_then(Json::as_str) == Some("Available")
                )
        );
        assert_eq!(count(&study.audit(true), "primitive_words_consumed"), 8);
        assert_eq!(count(&study.counts(), "registered_pending_tasks"), 0);
    }
    #[test]
    fn original_literal_declarations_are_reconciled_without_fake_execution() {
        let source = MEAN
            .replace("replicates = 4", "replicates = 1")
            .replace("n = context.n", "n = 4");
        let (_root, mut study) = fresh(&source);
        finish(&mut study);
        assert_eq!(count(&study.counts(), "verified_declarations"), 5);
        let literal = study
            .roles
            .iter()
            .find(|r| r.operation == "exact_literal")
            .unwrap();
        assert_eq!(
            row(&study.audit(true), &literal.identity)
                .get("state")
                .and_then(Json::as_str),
            Some("VerifiedDeclaration")
        );
        assert_eq!(study.accepted.len(), 6);
    }
    #[test]
    fn complete_unit_limit_is_refused_before_any_store_access() {
        let source = MEAN.replace("replicates = 4", "replicates = 17");
        let document = check_and_plan(source.as_bytes(), "fixture.sl", None).unwrap();
        let error = prepare(&document, OccurrenceOptions::new("too-many")).unwrap_err();
        assert_eq!(error.code, "SERIAL_UNIT_LIMIT");
        assert!(!error.store_accessed);
    }
    #[test]
    fn record_publication_interruptions_retain_work_and_never_reopen_writer() {
        for stage in 1..=3 {
            let (_root, mut study) = fresh(&MEAN.replace("replicates = 4", "replicates = 1"));
            finish_units(&mut study, 1);
            let before = study
                .accepted
                .iter()
                .map(|s| s.disposition.clone())
                .collect::<Vec<_>>();
            let error = study
                .store
                .serial_publish_at_fault("TEST-CUT.json", "{}".to_owned(), stage)
                .unwrap_err();
            assert!(error.store_accessed);
            assert!(study.next_request().is_err());
            assert_eq!(
                study
                    .accepted
                    .iter()
                    .map(|s| s.disposition.clone())
                    .collect::<Vec<_>>(),
                before
            );
            assert_eq!(count(&study.audit(false), "primitive_words_consumed"), 8);
            assert_eq!(count(&study.counts(), "committed_task_versions"), 6);
            assert!(
                study
                    .store
                    .serial_publish("TEST-CUT.json", "{}".to_owned())
                    .is_err()
            );
        }
    }
    #[test]
    fn pre_coordinator_store_failure_preserves_access_diagnostic() {
        let root = Root::new();
        fs::write(root.0.join("occupied"), b"data").unwrap();
        let error = prepared(MEAN).create_under_root(&root.0).unwrap_err();
        assert!(error.store_accessed);
        assert!(error.upstream.is_some());
        assert!(error.audit.is_none());
    }
    #[test]
    fn aggregate_bound_violation_holds_after_retaining_accepted_positive_work() {
        let (_root, mut study) = fresh(MEAN);
        study.resources.history = 0;
        let first = study.next_request().unwrap().unwrap();
        let error = study.step(&first).unwrap_err();
        assert_eq!(error.code, "SERIAL_HISTORY_LIMIT");
        assert_eq!(study.accepted.len(), 1);
        assert_eq!(count(&study.audit(false), "primitive_words_consumed"), 8);
        assert_eq!(count(&study.counts(), "committed_task_versions"), 1);
        assert!(study.step(&first).is_err());
        assert!(study.resolve(&first).is_err());
    }
    #[test]
    fn prepared_request_and_consumer_boundary_faults_keep_exact_native_work() {
        for stage in [3, 5, 6, 7, 8] {
            let (_root, mut study) = fresh(&MEAN.replace("replicates = 4", "replicates = 1"));
            if stage != 3 {
                let first = study.next_request().unwrap().unwrap();
                study.step(&first).unwrap();
            }
            let selected = study.next_request().unwrap().unwrap();
            let error = study.step_at_fault(&selected, stage).unwrap_err();
            assert_eq!(error.code, "SERIAL_TEST_FAULT");
            let audit = error.audit.unwrap();
            assert_eq!(count(&audit, "primitive_words_consumed"), 8);
            assert_eq!(count(&audit, "consumer_primitive_words_consumed"), 0);
            let expected_commits = if stage == 3 {
                0
            } else if stage == 8 {
                2
            } else {
                1
            };
            assert_eq!(
                count(audit.get("counts").unwrap(), "committed_task_versions"),
                expected_commits
            );
            assert_eq!(
                count(
                    audit.get("counts").unwrap(),
                    "acknowledged_step_dispositions"
                ),
                usize::from(stage != 3)
            );
            let selected_row = row(&audit, &selected.task);
            assert_eq!(
                selected_row.get("state").and_then(Json::as_str),
                Some(if stage == 8 {
                    "CommittedDispositionUnacknowledged"
                } else {
                    "DispatchUnresolved"
                })
            );
            if stage == 8 {
                assert_eq!(
                    selected_row.get("commit_identity"),
                    Some(&Json::string(id(study
                        .store
                        .serial_recorded_cut(&selected.task)
                        .unwrap())))
                );
                assert_eq!(
                    selected_row.get("outcome").and_then(Json::as_str),
                    Some("Available")
                );
            }
            assert!(study.step(&selected).is_err());
            assert!(study.resolve(&selected).is_err());
        }
    }
    #[test]
    fn failed_frame_entry_never_borrows_a_previous_unit_disposition() {
        for preceding_units in [0, 1] {
            let (_root, mut study) = fresh(MEAN);
            if preceding_units > 0 {
                finish_units(&mut study, preceding_units);
            }
            let selected = study.next_request().unwrap().unwrap();
            let before = files(&study);
            let error = study.step_at_fault(&selected, 9).unwrap_err();
            let audit = error.audit.unwrap();
            let selected_row = row(&audit, &selected.task);
            assert_eq!(
                selected_row.get("state").and_then(Json::as_str),
                Some("DispatchUnresolved")
            );
            assert_eq!(selected_row.get("commit_identity"), Some(&Json::Null));
            assert_eq!(selected_row.get("outcome"), Some(&Json::Null));
            assert_eq!(
                count(&audit, "primitive_words_consumed"),
                preceding_units * 8
            );
            assert_eq!(
                count(audit.get("counts").unwrap(), "committed_task_versions"),
                preceding_units * 6
            );
            assert_eq!(files(&study), before);
            assert!(study.next_request().is_err());
        }
    }
}
