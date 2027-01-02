//! Development-only complete serial producer-study driver. There is no evidence
//! importer, resumed owner, evaluation, reporting, or production run command.
use simlang_engine::{checked, occurrence, serial};
use std::io::{Read, Write};
use std::path::Path;
use std::time::Duration;
fn quote(value: &str) -> String {
    let mut out = String::from("\"");
    for c in value.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if c.is_control() => out.push_str(&format!("\\u{:04x}", u32::from(c))),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}
fn fail(code: &str, message: impl AsRef<str>) -> ! {
    eprintln!(
        "{{\"schema\":\"SimLang-SerialDriverDiagnostic-v1\",\"status\":\"Refused\",\"code\":{},\"message\":{},\"qualification_only\":true}}",
        quote(code),
        quote(message.as_ref())
    );
    std::process::exit(2)
}
fn checked<T>(result: serial::Result<T>) -> T {
    result.unwrap_or_else(|error| {
        eprintln!("{}", error.to_json());
        std::process::exit(2)
    })
}
fn source(path: &str) -> Vec<u8> {
    let file = std::fs::File::open(path).unwrap_or_else(|e| fail("SOURCE_IO", e.to_string()));
    let meta = file
        .metadata()
        .unwrap_or_else(|e| fail("SOURCE_IO", e.to_string()));
    if !meta.is_file() || meta.len() > simlang_engine::frontend::MAX_SOURCE_BYTES as u64 {
        fail("SOURCE_LIMIT", "bounded regular source required");
    }
    let mut bytes = Vec::new();
    file.take(simlang_engine::frontend::MAX_SOURCE_BYTES as u64 + 1)
        .read_to_end(&mut bytes)
        .unwrap_or_else(|e| fail("SOURCE_IO", e.to_string()));
    if bytes.len() > simlang_engine::frontend::MAX_SOURCE_BYTES {
        fail("SOURCE_LIMIT", "source grew beyond its byte ceiling");
    }
    bytes
}
fn hold() {
    let (sender, receiver) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut byte = [0u8; 1];
        let result = std::io::stdin().read_exact(&mut byte).map(|()| byte[0]);
        let _ = sender.send(result);
    });
    if !matches!(
        receiver.recv_timeout(Duration::from_secs(60)),
        Ok(Ok(b'\n'))
    ) {
        fail(
            "DRIVER_HOLD_TIMEOUT",
            "one newline is required within 60 seconds",
        );
    }
}
#[derive(Default)]
struct Evidence {
    calls: Vec<String>,
    refusals: Vec<String>,
    discarded: Vec<usize>,
}
impl Evidence {
    fn call(
        &mut self,
        kind: &str,
        selection: Option<&serial::StepRequest>,
        unit: Option<usize>,
        returned: &str,
    ) {
        self.calls.push(format!(
            "{{\"kind\":{},\"request_json\":{},\"unit_index\":{},\"disposition_json\":{}}}",
            quote(kind),
            selection.map_or("null".to_owned(), |r| quote(&r.to_json())),
            unit.map_or("null".to_owned(), |v| v.to_string()),
            quote(returned)
        ));
    }
    fn emit(&self, study: &serial::SerialStudy, status: &str, cut: &str) {
        let audit = checked(study.audit_json());
        let fields = [
            ("schema", quote("SimLang-Native-SerialDriver-v1")),
            ("status", quote(status)),
            ("completed_cut", quote(cut)),
            ("prepared_json", quote(study.prepared_json())),
            ("registration_json", quote(&study.registration_json())),
            ("schedule_json", quote(&study.schedule_json())),
            ("audit_json", quote(&audit)),
            (
                "reconciliation_json",
                study
                    .reconciliation_json()
                    .map_or("null".to_owned(), |s| quote(&s)),
            ),
            ("repeated_calls", format!("[{}]", self.calls.join(","))),
            (
                "expected_refusals_json",
                format!(
                    "[{}]",
                    self.refusals
                        .iter()
                        .map(|s| quote(s))
                        .collect::<Vec<_>>()
                        .join(",")
                ),
            ),
            (
                "discarded_returned_acknowledgement_steps",
                format!(
                    "[{}]",
                    self.discarded
                        .iter()
                        .map(usize::to_string)
                        .collect::<Vec<_>>()
                        .join(",")
                ),
            ),
            ("qualification_only", "true".to_owned()),
            ("production_dispatch_authorized", "false".to_owned()),
            ("scientific_units_completed", "0".to_owned()),
            ("reports", "0".to_owned()),
            ("resume_authorized", "false".to_owned()),
        ];
        println!(
            "{{{}}}",
            fields
                .iter()
                .map(|(key, value)| format!("{}:{value}", quote(key)))
                .collect::<Vec<_>>()
                .join(",")
        );
        std::io::stdout()
            .flush()
            .unwrap_or_else(|e| fail("OUTPUT_IO", e.to_string()));
    }
}
fn main() {
    let mut args = std::env::args().skip(1);
    let raw: Vec<_> = args.by_ref().take(12).collect();
    if args.next().is_some()
        || raw.len() < 4
        || raw.iter().any(|a| a.len() > 8192)
        || raw.iter().map(String::len).sum::<usize>() > 32768
    {
        fail(
            "USAGE",
            "serial_vectors MODE SOURCE ROOT LABEL [--study NAME] [--steps N]",
        );
    }
    let mode = raw[0].as_str();
    if !matches!(
        mode,
        "run"
            | "register"
            | "stop-after-task"
            | "stop-after-unit"
            | "exit-after-task"
            | "exit-after-unit"
            | "hold-before-next-unit"
            | "hold-before-reconciliation"
            | "replay"
            | "refuse-task"
            | "refuse-workers"
            | "refuse-backend"
            | "unknown-task"
            | "wrong-scope-task"
            | "out-of-order"
    ) {
        fail("USAGE", "unsupported serial qualification mode");
    }
    let mut study_name = None;
    let mut steps = 1usize;
    let mut steps_set = false;
    let mut cursor = 4;
    while cursor < raw.len() {
        if cursor + 1 >= raw.len() {
            fail("USAGE", "flag requires a value");
        }
        match raw[cursor].as_str() {
            "--study" if study_name.is_none() => study_name = Some(raw[cursor + 1].as_str()),
            "--steps" if !steps_set => {
                steps = raw[cursor + 1]
                    .parse()
                    .unwrap_or_else(|_| fail("USAGE", "positive exact step count required"));
                steps_set = true;
            }
            _ => fail("USAGE", "unsupported or repeated flag"),
        }
        cursor += 2;
    }
    if steps == 0 {
        fail("USAGE", "step count must be positive");
    }
    let document =
        checked::check_and_plan(&source(&raw[1]), &raw[1], study_name).unwrap_or_else(|error| {
            eprintln!("{}", error.to_json());
            std::process::exit(2)
        });
    let mut options = occurrence::OccurrenceOptions::new(&raw[3]);
    if mode == "refuse-workers" {
        options.workers = 2;
    }
    if mode == "refuse-backend" {
        options.backend = "parallel".to_owned();
    }
    let prepared = checked(serial::prepare(&document, options));
    let boundary = if matches!(mode, "stop-after-task" | "exit-after-task") {
        Some(prepared.executable_task_count())
    } else if matches!(mode, "stop-after-unit" | "exit-after-unit") {
        Some(prepared.unit_count())
    } else if mode == "hold-before-next-unit" {
        Some(prepared.unit_count().saturating_sub(1))
    } else {
        None
    };
    if boundary.is_some_and(|limit| steps > limit) {
        fail(
            "DRIVER_STOP_RANGE",
            "requested boundary exceeds the complete original roster",
        );
    }
    let mut study = checked(prepared.create_under_root(Path::new(&raw[2])));
    let mut evidence = Evidence::default();
    if mode == "register" {
        evidence.emit(&study, "Registered", "schedule");
        return;
    }
    if matches!(
        mode,
        "refuse-task" | "unknown-task" | "wrong-scope-task" | "out-of-order"
    ) {
        if mode == "refuse-task" || mode == "unknown-task" {
            evidence.refusals.push(
                study
                    .request_task("unregistered-scientific-task")
                    .expect_err("unknown selection must refuse")
                    .to_json(),
            );
        }
        if mode == "refuse-task" || mode == "wrong-scope-task" {
            let task = study
                .nonexecutable_task()
                .expect("registered nonproducer task")
                .to_owned();
            evidence.refusals.push(
                study
                    .request_task(&task)
                    .expect_err("nonproducer selection must refuse")
                    .to_json(),
            );
        }
        if mode == "refuse-task" || mode == "out-of-order" {
            let task = study
                .executable_tasks()
                .last()
                .expect("complete execution roster")
                .to_owned();
            let request = checked(study.request_task(&task));
            evidence.refusals.push(
                study
                    .step(&request)
                    .expect_err("future task must refuse")
                    .to_json(),
            );
        }
        evidence.emit(&study, "ExpectedRefusals", "schedule");
        return;
    }
    let mut first = None;
    let mut first_consumer = None;
    while let Some(request) = checked(study.next_request()) {
        if first.is_none() {
            first = Some(request.clone());
        }
        if request.cursor() == 2 {
            first_consumer = Some(request.clone());
        }
        let disposition = checked(study.step(&request));
        if mode == "replay" && request.cursor() <= 2 {
            drop(disposition);
            evidence.discarded.push(request.cursor());
        }
        let completed_unit = study.pending_unit_reconciliation();
        if let Some(unit) = completed_unit {
            checked(study.reconcile_unit(unit));
        }
        if matches!(mode, "stop-after-task" | "exit-after-task") && study.completed_steps() == steps
        {
            evidence.emit(
                &study,
                if mode == "exit-after-task" {
                    "ProcessExitAfterTask"
                } else {
                    "StoppedAfterTask"
                },
                "task",
            );
            if mode == "exit-after-task" {
                std::process::exit(72);
            }
            return;
        }
        if matches!(
            mode,
            "stop-after-unit" | "exit-after-unit" | "hold-before-next-unit"
        ) && completed_unit.is_some()
            && study.completed_units() == steps
        {
            if mode == "hold-before-next-unit" {
                evidence.emit(&study, "HoldingBeforeNextUnit", "unit_reconciliation");
                hold();
            } else {
                evidence.emit(
                    &study,
                    if mode == "exit-after-unit" {
                        "ProcessExitAfterUnit"
                    } else {
                        "StoppedAfterUnit"
                    },
                    "unit_reconciliation",
                );
                if mode == "exit-after-unit" {
                    std::process::exit(73);
                }
                return;
            }
        }
    }
    if matches!(
        mode,
        "stop-after-task" | "stop-after-unit" | "exit-after-task" | "exit-after-unit"
    ) {
        fail(
            "DRIVER_STOP_RANGE",
            "requested boundary exceeds the complete original roster",
        );
    }
    if mode == "hold-before-reconciliation" {
        evidence.emit(
            &study,
            "HoldingBeforeReconciliation",
            "all_unit_reconciliations",
        );
        hold();
    }
    checked(study.reconcile());
    if mode == "replay" {
        let first = first.expect("nonempty producer roster");
        let result = checked(study.step(&first));
        evidence.call("step_replay", Some(&first), None, &result);
        let result = checked(study.resolve(&first));
        evidence.call("resolve", Some(&first), None, &result);
        let consumer = first_consumer.expect("complete consumer roster");
        let result = checked(study.step(&consumer));
        evidence.call("step_replay", Some(&consumer), None, &result);
        let result = checked(study.resolve(&consumer));
        evidence.call("resolve", Some(&consumer), None, &result);
        let result = checked(study.reconcile_unit(1));
        evidence.call("unit_reconciliation", None, Some(1), &result);
        let result = checked(study.reconcile());
        evidence.call("final_reconciliation", None, None, &result);
    }
    evidence.emit(&study, "ProducerStudyReconciled", "serial_reconciliation");
}
