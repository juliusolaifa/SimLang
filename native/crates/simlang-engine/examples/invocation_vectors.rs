//! Development-only governed generator invocation and eligibility exporter.
//! Serialized evidence never grants invocation, admission or resume authority.
use simlang_engine::{checked, invocation, occurrence};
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
        "{{\"schema\":\"SimLang-Native-InvocationDriverDiagnostic-v1\",\"status\":\"Refused\",\"stage\":\"qualification_invocation_driver\",\"code\":{},\"message\":{},\"production_dispatch_authorized\":false,\"scientific_admission\":false,\"scientific_commits\":0}}",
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

struct Evidence {
    prepared: String,
    registration: String,
    begin: String,
    selected_task: String,
    invocation: Option<String>,
    candidate: Option<String>,
    eligibility: Option<String>,
    audit: Option<String>,
    expected_refusal: Option<String>,
}
impl Evidence {
    fn emit(&self, phase: &str) {
        let optional = |value: &Option<String>| {
            value
                .as_deref()
                .map(quote)
                .unwrap_or_else(|| "null".to_owned())
        };
        println!(
            "{{\"schema\":\"SimLang-Native-InvocationDriver-v1\",\"status\":{},\"prepared_json\":{},\"registration_json\":{},\"begin_json\":{},\"selected_task\":{},\"invocation_json\":{},\"candidate_json\":{},\"eligibility_json\":{},\"audit_json\":{},\"expected_refusal_json\":{},\"qualification_only\":true,\"production_dispatch_authorized\":false,\"scientific_admission\":false,\"scientific_commits\":0,\"reports\":0,\"resume_authorized\":false}}",
            quote(phase),
            quote(&self.prepared),
            quote(&self.registration),
            quote(&self.begin),
            quote(&self.selected_task),
            optional(&self.invocation),
            optional(&self.candidate),
            optional(&self.eligibility),
            optional(&self.audit),
            optional(&self.expected_refusal)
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
            "invocation_vectors MODE SOURCE PRIVATE_ROOT OCCURRENCE [SELECTOR] [REPLICATE]",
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
        "eligible"
            | "candidate"
            | "hold-invocation"
            | "hold-candidate"
            | "drop-invocation"
            | "drop-candidate"
            | "exit-after-invocation-prepared"
            | "exit-after-candidate"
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
    let mut evidence = Evidence {
        prepared: prepared_json.to_owned(),
        registration,
        begin: begin_json,
        selected_task: selected.clone(),
        invocation: None,
        candidate: None,
        eligibility: None,
        audit: None,
        expected_refusal: None,
    };
    let invocation = invoke(store.prepare_invocation(begin));
    evidence.invocation = Some(invocation.to_json());
    evidence.audit = Some(occurred(invocation.audit_json()));
    if mode == "exit-after-invocation-prepared" {
        evidence.emit("BeforeProcessExit");
        // Real process exit after the scoped token exists, before realization.
        // The snapshot accounts for completed API work, not a durable journal.
        std::process::exit(75);
    }
    if mode == "drop-invocation" {
        drop(invocation);
        evidence.expected_refusal = Some(second_begin_refusal(&mut store, &selected));
        evidence.audit = Some(occurred(store.audit_json()));
        evidence.emit("Complete");
        return;
    }
    if mode == "hold-invocation" {
        evidence.emit("HoldingBeforeRealize");
        hold();
    }
    let candidate = invoke(invocation.realize());
    evidence.candidate = Some(candidate.to_json());
    evidence.audit = Some(occurred(candidate.audit_json()));
    if mode == "exit-after-candidate" {
        evidence.emit("BeforeProcessExit");
        // Real exit after candidate creation and its diagnostic snapshot, before
        // eligibility submission. No recovery or scientific acceptance follows.
        std::process::exit(76);
    }
    if mode == "candidate" || mode == "drop-candidate" {
        drop(candidate);
        if mode == "drop-candidate" {
            evidence.expected_refusal = Some(second_begin_refusal(&mut store, &selected));
        }
        evidence.audit = Some(occurred(store.audit_json()));
        evidence.emit("Complete");
        return;
    }
    if mode == "hold-candidate" {
        evidence.emit("HoldingBeforeSubmit");
        hold();
    }
    let eligibility = invoke(candidate.check_eligibility());
    evidence.eligibility = Some(eligibility.to_json());
    evidence.audit = Some(occurred(store.audit_json()));
    evidence.emit("Complete");
}
