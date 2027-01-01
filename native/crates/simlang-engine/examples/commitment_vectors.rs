//! Development-only generator commitment and exact-request resolution exporter.
//! Exported historical evidence is not an importer or downstream dispatch credential.
use simlang_engine::{checked, commitment, invocation, occurrence};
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

fn fail(code: &str, message: impl Into<String>) -> ! {
    eprintln!(
        "{{\"schema\":\"SimLang-Native-CommitmentDriverDiagnostic-v1\",\"status\":\"Refused\",\"stage\":\"qualification_commitment_driver\",\"code\":{},\"message\":{},\"production_dispatch_authorized\":false,\"commitment_status\":\"not_asserted_by_driver_diagnostic\"}}",
        quote(code),
        quote(&message.into())
    );
    std::process::exit(2);
}

fn occurred<T>(value: Result<T, occurrence::OccurrenceError>) -> T {
    value.unwrap_or_else(|error| {
        eprintln!("{}", error.to_json());
        std::process::exit(2)
    })
}

fn invoke<T>(value: Result<T, invocation::InvocationError>) -> T {
    value.unwrap_or_else(|error| {
        eprintln!("{}", error.to_json());
        std::process::exit(2)
    })
}

fn source(path: &str) -> Vec<u8> {
    if !std::fs::metadata(path).is_ok_and(|m| m.is_file()) {
        fail("SOURCE_IO", "source must be an existing regular file");
    }
    let file = std::fs::File::open(path).unwrap_or_else(|e| fail("SOURCE_IO", e.to_string()));
    let metadata = file
        .metadata()
        .unwrap_or_else(|e| fail("SOURCE_IO", e.to_string()));
    if !metadata.is_file() || metadata.len() > simlang_engine::frontend::MAX_SOURCE_BYTES as u64 {
        fail(
            "SOURCE_LIMIT",
            "source exceeds the regular-file byte profile",
        );
    }
    let mut bytes = Vec::new();
    file.take(simlang_engine::frontend::MAX_SOURCE_BYTES as u64 + 1)
        .read_to_end(&mut bytes)
        .unwrap_or_else(|e| fail("SOURCE_IO", e.to_string()));
    if bytes.len() > simlang_engine::frontend::MAX_SOURCE_BYTES {
        fail("SOURCE_LIMIT", "source grew beyond its byte profile");
    }
    bytes
}

fn committed<T>(value: commitment::Result<T>) -> T {
    value.unwrap_or_else(|error| {
        eprintln!("{}", error.to_json());
        std::process::exit(2)
    })
}

struct Evidence {
    invocation_snapshot: String,
    request: Option<String>,
    commitment: Option<String>,
    replay: Option<String>,
    resolution: Option<String>,
    audit: String,
    refusals: Vec<String>,
    discarded_acknowledgement: bool,
}
impl Evidence {
    fn emit(&self, phase: &str, cut: &str) {
        let optional = |value: &Option<String>| {
            value
                .as_deref()
                .map(quote)
                .unwrap_or_else(|| "null".to_owned())
        };
        let refusals = self
            .refusals
            .iter()
            .map(|value| quote(value))
            .collect::<Vec<_>>()
            .join(",");
        println!(
            "{{\"schema\":\"SimLang-Native-CommitmentDriver-v1\",\"status\":{},\"completed_cut\":{},\"invocation_snapshot_json\":{},\"request_json\":{},\"commitment_json\":{},\"replay_json\":{},\"resolution_json\":{},\"audit_json\":{},\"expected_refusals_json\":[{}],\"discarded_returned_acknowledgement\":{},\"qualification_only\":true,\"production_dispatch_authorized\":false,\"whole_scientific_units_completed\":0,\"reports\":0,\"resume_authorized\":false}}",
            quote(phase),
            quote(cut),
            quote(&self.invocation_snapshot),
            optional(&self.request),
            optional(&self.commitment),
            optional(&self.replay),
            optional(&self.resolution),
            quote(&self.audit),
            refusals,
            self.discarded_acknowledgement
        );
        std::io::stdout()
            .flush()
            .unwrap_or_else(|e| fail("OUTPUT_IO", e.to_string()));
    }
}

fn hold() {
    let (tx, rx) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut byte = [0_u8; 1];
        let result = std::io::stdin().read_exact(&mut byte).map(|_| byte[0]);
        let _ = tx.send(result);
    });
    match rx.recv_timeout(Duration::from_secs(15)) {
        Ok(Ok(b'\n')) => (),
        _ => fail(
            "DRIVER_HOLD_TIMEOUT",
            "qualification hold requires one newline within 15 seconds",
        ),
    }
}

fn second_begin_refusal(store: &mut occurrence::OccurrenceStore, selected: &str) -> String {
    match store.begin(selected) {
        Err(error) => error.to_json(),
        Ok(_) => fail(
            "DRIVER_UNEXPECTED_SECOND_BEGIN",
            "a second BEGIN unexpectedly succeeded",
        ),
    }
}

fn main() {
    let mut iterator = std::env::args_os().skip(1);
    let raw: Vec<_> = iterator.by_ref().take(7).collect();
    if iterator.next().is_some() || !(4..=6).contains(&raw.len()) {
        fail(
            "USAGE",
            "commitment_vectors MODE SOURCE PRIVATE_ROOT OCCURRENCE [SELECTOR] [REPLICATE]",
        );
    }
    let args: Vec<String> = raw
        .into_iter()
        .map(|value| {
            value
                .into_string()
                .unwrap_or_else(|_| fail("ARGUMENT_ENCODING", "UTF-8 arguments required"))
        })
        .collect();
    if args.iter().any(|value| value.len() > 8192)
        || args.iter().map(String::len).sum::<usize>() > 32768
    {
        fail(
            "ARGUMENT_LIMIT",
            "argument bytes exceed qualification driver bounds",
        );
    }
    let mode = args[0].as_str();
    if !matches!(
        mode,
        "commit"
            | "request"
            | "drop-request"
            | "discard-ack"
            | "hold-before-request"
            | "hold-before-commit"
            | "hold-after-commit"
            | "exit-after-request"
            | "exit-after-commit"
    ) {
        fail("USAGE", "unsupported qualification mode");
    }
    let replicate = args.get(5).map(|value| {
        value
            .parse::<u32>()
            .unwrap_or_else(|_| fail("ARGUMENT_REPLICATE", "exact u32 replicate required"))
    });
    let document =
        checked::check_and_plan(&source(&args[1]), &args[1], None).unwrap_or_else(|error| {
            eprintln!("{}", error.to_json());
            std::process::exit(2)
        });
    let prepared = occurred(occurrence::prepare_occurrence(
        &document,
        occurrence::OccurrenceOptions::new(&args[3]),
    ));
    let prepared_json = prepared.to_json();
    let selector = args.get(4).map(String::as_str).unwrap_or("first-generator");
    let selected = if selector == "unknown" {
        "unregistered-task-identity".to_owned()
    } else {
        let mut candidates: Vec<_> = prepared
            .tasks()
            .iter()
            .filter(|task| {
                let matches = match selector {
                    "first-generator" | "last-generator" => task.begin_eligible(),
                    "first-observation" => task.operation() == "observe_projection",
                    "first-method" => task.logical_node().contains(":method|"),
                    _ => task.identity() == selector,
                };
                matches && replicate.is_none_or(|value| task.replicate() == value)
            })
            .collect();
        if selector == "last-generator" {
            candidates.reverse();
        }
        candidates
            .first()
            .map(|task| task.identity().to_owned())
            .unwrap_or_else(|| {
                fail(
                    "DRIVER_TASK_SELECTION",
                    "requested task is absent from registered roster",
                )
            })
    };
    let mut store = occurred(prepared.create_under_root(Path::new(&args[2])));
    let registration = store.registration_json();
    let begin = occurred(store.begin(&selected));
    let begin_json = begin.to_json();
    let invocation = invoke(store.prepare_invocation(begin));
    let invocation_json = invocation.to_json();
    let candidate = invoke(invocation.realize());
    let candidate_json = candidate.to_json();
    let eligibility = invoke(candidate.check_eligibility());
    let eligibility_json = eligibility.to_json();
    let historical_audit = occurred(store.audit_json());
    // This is a captured completed precommit boundary, not the later live audit.
    let invocation_snapshot = format!(
        "{{\"schema\":\"SimLang-Native-InvocationDriver-v1\",\"status\":\"Complete\",\"prepared_json\":{},\"registration_json\":{},\"begin_json\":{},\"selected_task\":{},\"invocation_json\":{},\"candidate_json\":{},\"eligibility_json\":{},\"audit_json\":{},\"expected_refusal_json\":null,\"qualification_only\":true,\"production_dispatch_authorized\":false,\"scientific_admission\":false,\"scientific_commits\":0,\"reports\":0,\"resume_authorized\":false}}",
        quote(&prepared_json),
        quote(&registration),
        quote(&begin_json),
        quote(&selected),
        quote(&invocation_json),
        quote(&candidate_json),
        quote(&eligibility_json),
        quote(&historical_audit)
    );
    let mut evidence = Evidence {
        invocation_snapshot,
        request: None,
        commitment: None,
        replay: None,
        resolution: None,
        audit: historical_audit,
        refusals: Vec::new(),
        discarded_acknowledgement: false,
    };
    if mode == "hold-before-request" {
        evidence.emit(
            "HoldingBeforeRequest",
            "after_eligibility_before_request_preparation",
        );
        hold();
    }
    let request = committed(store.prepare_commitment(eligibility));
    evidence.request = Some(request.to_json());
    evidence.audit = occurred(store.audit_json());
    if mode == "exit-after-request" {
        evidence.emit(
            "BeforeProcessExit",
            "after_completed_request_preparation_before_commit",
        );
        // Actual process exit follows a completed API boundary. No reopen is authorized.
        std::process::exit(77);
    }
    if mode == "request" || mode == "drop-request" {
        let pending = match store.resolve_commitment(&request) {
            Err(error) => error.to_json(),
            Ok(_) => fail(
                "DRIVER_UNEXPECTED_PRECOMMIT_RESOLUTION",
                "an unpublished request unexpectedly resolved",
            ),
        };
        evidence.refusals.push(pending);
        drop(request);
        evidence
            .refusals
            .push(second_begin_refusal(&mut store, &selected));
        evidence.audit = occurred(store.audit_json());
        evidence.emit("Complete", "request_prepared_without_commitment");
        return;
    }
    if mode == "hold-before-commit" {
        evidence.emit(
            "HoldingBeforeCommit",
            "after_request_preparation_before_commit",
        );
        hold();
    }
    let disposition = committed(store.commit(&request));
    if mode == "discard-ack" {
        // Deliberately discard an actually returned acknowledgement. Internal
        // lost-acknowledgement fault cuts are separate native cfg(test) controls.
        drop(disposition);
        evidence.discarded_acknowledgement = true;
    } else {
        evidence.commitment = Some(disposition.to_json());
    }
    evidence.audit = occurred(store.audit_json());
    if mode == "exit-after-commit" {
        evidence.emit(
            "BeforeProcessExit",
            "after_completed_commit_before_exact_resolution",
        );
        std::process::exit(78);
    }
    if mode == "hold-after-commit" {
        evidence.emit(
            "HoldingAfterCommit",
            "after_completed_commit_before_exact_resolution",
        );
        hold();
    }
    evidence.resolution = Some(committed(store.resolve_commitment(&request)).to_json());
    evidence.replay = Some(committed(store.commit(&request)).to_json());
    evidence
        .refusals
        .push(second_begin_refusal(&mut store, &selected));
    evidence.audit = occurred(store.audit_json());
    evidence.emit(
        "Complete",
        "after_exact_resolution_and_idempotent_redelivery",
    );
}
