//! Development-only original-owner evaluation/snapshot/report qualification.
//! No evidence importer, recovery, public run command or additional science.
use simlang_engine::{checked, evaluation, occurrence, serial};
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
        "{{\"schema\":\"SimLang-EvaluationDriverDiagnostic-v1\",\"status\":\"Refused\",\"code\":{},\"message\":{},\"qualification_only\":true}}",
        quote(code),
        quote(message.as_ref())
    );
    std::process::exit(2)
}
fn eval<T>(result: evaluation::Result<T>) -> T {
    result.unwrap_or_else(|error| {
        eprintln!("{}", error.to_json());
        std::process::exit(2)
    })
}
fn serial<T>(result: serial::Result<T>) -> T {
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
        fail("SOURCE_LIMIT", "source grew beyond its ceiling");
    }
    bytes
}
fn hold() {
    let (tx, rx) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut byte = [0u8; 1];
        let r = std::io::stdin().read_exact(&mut byte).map(|()| byte[0]);
        let _ = tx.send(r);
    });
    if !matches!(rx.recv_timeout(Duration::from_secs(60)), Ok(Ok(b'\n'))) {
        fail(
            "DRIVER_HOLD_TIMEOUT",
            "one newline is required within60 seconds",
        );
    }
}
#[derive(Default)]
struct Evidence {
    calls: Vec<String>,
    refusals: Vec<String>,
    snapshot: Option<evaluation::Snapshot>,
    report: Option<evaluation::Report>,
    old_snapshot: Option<evaluation::Snapshot>,
    old_report: Option<evaluation::Report>,
    old_snapshot_bytes: Option<String>,
    old_report_bytes: Option<String>,
}
impl Evidence {
    fn emit(&self, study: &evaluation::EvaluationStudy, status: &str, boundary: &str) {
        let audit = eval(study.audit_json());
        let producer = study.producer();
        let mut fields = vec![
            ("schema", quote("SimLang-EvaluationDriver-v1")),
            ("native_version", quote(simlang_engine::VERSION)),
            ("status", quote(status)),
            ("boundary", quote(boundary)),
            ("store_path", quote(&study.path().to_string_lossy())),
            ("prepared_json", quote(producer.prepared_json())),
            ("registration_json", quote(&producer.registration_json())),
            ("schedule_json", quote(&producer.schedule_json())),
            (
                "reconciliation_json",
                producer
                    .reconciliation_json()
                    .map_or("null".to_owned(), |s| quote(&s)),
            ),
            ("producer_audit_json", quote(&serial(producer.audit_json()))),
            ("evaluation_plan_json", quote(&study.prepared_json())),
            ("audit_json", quote(&audit)),
            (
                "snapshot_json",
                self.snapshot
                    .as_ref()
                    .map_or("null".to_owned(), |s| quote(&s.to_json())),
            ),
            (
                "report_json",
                self.report
                    .as_ref()
                    .map_or("null".to_owned(), |r| quote(&r.to_json())),
            ),
            (
                "report_status_json",
                self.report
                    .as_ref()
                    .map_or("null".to_owned(), |r| quote(&eval(study.verify_report(r)))),
            ),
            (
                "retained_snapshot_json",
                self.old_snapshot
                    .as_ref()
                    .map_or("null".to_owned(), |s| quote(&s.to_json())),
            ),
            (
                "retained_report_json",
                self.old_report
                    .as_ref()
                    .map_or("null".to_owned(), |r| quote(&r.to_json())),
            ),
            (
                "retained_report_status_json",
                self.old_report
                    .as_ref()
                    .map_or("null".to_owned(), |r| quote(&eval(study.verify_report(r)))),
            ),
            (
                "calls",
                format!(
                    "[{}]",
                    self.calls
                        .iter()
                        .map(|s| quote(s))
                        .collect::<Vec<_>>()
                        .join(",")
                ),
            ),
            (
                "refusals",
                format!(
                    "[{}]",
                    self.refusals
                        .iter()
                        .map(|s| quote(s))
                        .collect::<Vec<_>>()
                        .join(",")
                ),
            ),
        ];
        if let (Some(snapshot), Some(bytes)) = (&self.old_snapshot, &self.old_snapshot_bytes) {
            fields.push((
                "retained_snapshot_bytes_unchanged",
                (snapshot.to_json() == *bytes).to_string(),
            ));
        }
        if let (Some(report), Some(bytes)) = (&self.old_report, &self.old_report_bytes) {
            fields.push((
                "retained_report_bytes_unchanged",
                (report.to_json() == *bytes).to_string(),
            ));
        }
        println!(
            "{{{}}}",
            fields
                .iter()
                .map(|(k, v)| format!("{}:{v}", quote(k)))
                .collect::<Vec<_>>()
                .join(",")
        );
        std::io::stdout()
            .flush()
            .unwrap_or_else(|e| fail("STDOUT_IO", e.to_string()));
    }
    fn materialize(&mut self, study: &mut evaluation::EvaluationStudy) {
        let snapshot = eval(study.seal());
        let report = eval(study.report(&snapshot));
        self.snapshot = Some(snapshot);
        self.report = Some(report);
    }
    fn retain(&mut self) {
        self.old_snapshot = self.snapshot.clone();
        self.old_report = self.report.clone();
        self.old_snapshot_bytes = self.snapshot.as_ref().map(evaluation::Snapshot::to_json);
        self.old_report_bytes = self.report.as_ref().map(evaluation::Report::to_json);
    }
}
fn bits(value: &str) -> f64 {
    if value.len() != 16 {
        fail("DRIVER_BITS", "exact16-hex-digit binary64 required");
    }
    f64::from_bits(
        u64::from_str_radix(value, 16)
            .unwrap_or_else(|_| fail("DRIVER_BITS", "invalid binary64 hex")),
    )
}
fn numeric(args: &[String]) {
    if args.len() != 4 && args.len() != 6 {
        fail(
            "USAGE",
            "reduce OPERATION TRUTH_BITS VALUES_BITS [--recorded N]",
        );
    }
    let values: Vec<_> = if args[3].is_empty() {
        Vec::new()
    } else {
        args[3]
            .split(',')
            .map(|s| {
                if s == "NA" {
                    evaluation::FixtureOperand::Unavailable
                } else if let Some((a, b)) = s.split_once(':') {
                    evaluation::FixtureOperand::ClosedInterval(bits(a), bits(b))
                } else {
                    evaluation::FixtureOperand::Scalar(bits(s))
                }
            })
            .collect()
    };
    let recorded = if args.len() == 6 {
        if args[4] != "--recorded" {
            fail("USAGE", "unknown numerical fixture flag");
        }
        args[5]
            .parse()
            .unwrap_or_else(|_| fail("USAGE", "exact recorded count required"))
    } else {
        values.len()
    };
    println!(
        "{}",
        eval(evaluation::qualification_fixture(
            &args[1],
            bits(&args[2]),
            &values,
            recorded
        ))
    );
}
fn main() {
    let raw: Vec<String> = std::env::args().skip(1).collect();
    if raw.first().is_some_and(|s| s == "reduce") {
        numeric(&raw);
        return;
    }
    if raw.len() < 4 {
        fail(
            "USAGE",
            "MODE SOURCE ROOT LABEL [--study NAME] [--evaluations N]",
        );
    }
    let mode = raw[0].as_str();
    if !matches!(
        mode,
        "run"
            | "register"
            | "partial-and-final"
            | "stop-after-evaluation"
            | "exit-after-evaluation"
            | "exit-after-snapshot"
            | "exit-after-report"
            | "hold-before-next-evaluation"
            | "hold-before-seal"
            | "hold-after-snapshot"
            | "hold-after-report"
            | "replay"
            | "refuse-task"
            | "unknown-task"
            | "wrong-scope-task"
            | "out-of-order"
            | "incomplete-producers"
            | "refuse-import"
            | "refuse-reopen"
            | "refuse-workers"
            | "refuse-backend"
    ) {
        fail("USAGE", "unsupported evaluation qualification mode");
    }
    let mut name = None;
    let mut boundary = 1usize;
    let mut boundary_set = false;
    let mut cursor = 4;
    while cursor < raw.len() {
        if cursor + 1 >= raw.len() {
            fail("USAGE", "flag requires a value");
        }
        match raw[cursor].as_str() {
            "--study" if name.is_none() => name = Some(raw[cursor + 1].as_str()),
            "--evaluations" if !boundary_set => {
                boundary = raw[cursor + 1]
                    .parse()
                    .unwrap_or_else(|_| fail("USAGE", "exact evaluation count required"));
                boundary_set = true;
            }
            _ => fail("USAGE", "unknown or repeated flag"),
        };
        cursor += 2;
    }
    let document = checked::check_and_plan(&source(&raw[1]), &raw[1], name).unwrap_or_else(|e| {
        eprintln!("{}", e.to_json());
        std::process::exit(2)
    });
    let mut options = occurrence::OccurrenceOptions::new(&raw[3]);
    if mode == "refuse-workers" {
        options.workers = 2;
    }
    if mode == "refuse-backend" {
        options.backend = "parallel".to_owned();
    }
    let prepared = eval(evaluation::prepare(&document, options));
    if boundary > prepared.evaluation_task_count()
        || (boundary == 0
            && matches!(
                mode,
                "stop-after-evaluation" | "exit-after-evaluation" | "hold-before-next-evaluation"
            ))
    {
        fail(
            "DRIVER_STOP_RANGE",
            "requested evaluation boundary is outside the admitted mode range",
        );
    }
    let mut study = eval(prepared.create_under_root(Path::new(&raw[2])));
    let mut evidence = Evidence::default();
    if mode == "register" {
        evidence.emit(&study, "Registered", "registration");
        return;
    }
    if mode == "incomplete-producers" {
        evidence.refusals.push(
            study
                .next_request()
                .expect_err("incomplete producers refuse evaluation")
                .to_json(),
        );
        evidence.refusals.push(
            study
                .seal()
                .expect_err("incomplete producers refuse seal")
                .to_json(),
        );
        evidence.emit(&study, "ExpectedRefusals", "incomplete_producers");
        return;
    }
    {
        let mut producer = eval(study.producer_mut());
        while let Some(request) = serial(producer.next_request()) {
            serial(producer.step(&request));
            if let Some(unit) = producer.pending_unit_reconciliation() {
                serial(producer.reconcile_unit(unit));
            }
        }
        serial(producer.reconcile());
    }
    if matches!(
        mode,
        "refuse-task" | "unknown-task" | "wrong-scope-task" | "out-of-order"
    ) {
        if matches!(mode, "refuse-task" | "unknown-task") {
            evidence.refusals.push(
                study
                    .request_task("unregistered-evaluation-task")
                    .expect_err("unknown task refuses")
                    .to_json(),
            );
        }
        if matches!(mode, "refuse-task" | "wrong-scope-task") {
            let task = study.producer().executable_tasks()[0].clone();
            evidence.refusals.push(
                study
                    .request_task(&task)
                    .expect_err("producer is not an evaluation")
                    .to_json(),
            );
        }
        if matches!(mode, "refuse-task" | "out-of-order") {
            let task = study
                .evaluation_tasks()
                .last()
                .expect("nonempty roster")
                .to_string();
            let request = eval(study.request_task(&task));
            evidence.refusals.push(
                study
                    .evaluate(&request)
                    .expect_err("future evaluation refuses")
                    .to_json(),
            );
        }
        evidence.emit(&study, "ExpectedRefusals", "complete_producers");
        return;
    }
    let first = eval(study.next_request()).expect("nonempty original evaluation roster");
    if mode == "partial-and-final" && boundary == 0 {
        evidence.materialize(&mut study);
        evidence.retain();
        evidence.emit(&study, "PartialSnapshotReported", "evaluation_prefix");
    }
    while let Some(request) = eval(study.next_request()) {
        eval(study.evaluate(&request));
        if let Some(unit) = study.pending_unit_closure() {
            eval(study.close_unit(unit));
        }
        if study.completed_evaluations() == boundary {
            match mode {
                "partial-and-final" => {
                    evidence.materialize(&mut study);
                    evidence.retain();
                    evidence.emit(&study, "PartialSnapshotReported", "evaluation_prefix");
                }
                "stop-after-evaluation" | "exit-after-evaluation" => {
                    evidence.emit(
                        &study,
                        if mode == "exit-after-evaluation" {
                            "ProcessExitAfterEvaluation"
                        } else {
                            "StoppedAfterEvaluation"
                        },
                        "evaluation_commit",
                    );
                    if mode == "exit-after-evaluation" {
                        std::process::exit(72);
                    }
                    return;
                }
                "hold-before-next-evaluation" => {
                    evidence.emit(&study, "HoldingBeforeNextEvaluation", "evaluation_commit");
                    hold();
                }
                _ => {}
            }
        }
    }
    if mode == "hold-before-seal" {
        evidence.emit(&study, "HoldingBeforeSeal", "complete_evaluations");
        hold();
    }
    let snapshot = eval(study.seal());
    evidence.snapshot = Some(snapshot.clone());
    if matches!(mode, "exit-after-snapshot" | "hold-after-snapshot") {
        evidence.emit(
            &study,
            if mode == "exit-after-snapshot" {
                "ProcessExitAfterSnapshot"
            } else {
                "HoldingAfterSnapshot"
            },
            "snapshot",
        );
        if mode == "exit-after-snapshot" {
            std::process::exit(73);
        }
        hold();
    }
    let report = eval(study.report(&snapshot));
    evidence.report = Some(report.clone());
    if matches!(mode, "exit-after-report" | "hold-after-report") {
        evidence.emit(
            &study,
            if mode == "exit-after-report" {
                "ProcessExitAfterReport"
            } else {
                "HoldingAfterReport"
            },
            "report",
        );
        if mode == "exit-after-report" {
            std::process::exit(74);
        }
        hold();
        eval(study.verify_report(&report));
    }
    if mode == "replay" {
        evidence.calls.push(eval(study.evaluate(&first)));
        evidence.calls.push(eval(study.close_unit(1)));
        let repeated = eval(study.seal());
        assert_eq!(repeated.to_json(), snapshot.to_json());
        evidence.calls.push(repeated.to_json());
        let repeated = eval(study.report(&snapshot));
        assert_eq!(repeated.to_json(), report.to_json());
        evidence.calls.push(repeated.to_json());
    }
    if mode == "refuse-import" {
        evidence.refusals.push(
            study
                .refuse_imported_report(report.to_json().as_bytes())
                .expect_err("export is not native authority")
                .to_json(),
        );
    }
    if mode == "refuse-reopen" {
        let prepared = eval(evaluation::prepare(
            &document,
            occurrence::OccurrenceOptions::new(&raw[3]),
        ));
        evidence.refusals.push(
            prepared
                .create_under_root(Path::new(&raw[2]))
                .expect_err("fresh owner cannot reopen original store")
                .to_json(),
        );
    }
    evidence.emit(&study, "ScientificReportIssued", "report");
}
