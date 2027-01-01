//! Development-only occurrence and durable-BEGIN evidence exporter.
//! This interface grants neither production dispatch nor recovery authority.
use simlang_engine::{checked, occurrence};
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
        "{{\"schema\":\"SimLang-Native-BeginDriverDiagnostic-v1\",\"status\":\"Refused\",\"stage\":\"qualification_begin_driver\",\"code\":{},\"message\":{},\"dispatch_authorized\":false,\"scientific_admission\":false,\"scientific_commits\":0}}",
        quote(code),
        quote(&message.into())
    );
    std::process::exit(2);
}

fn engine<T>(value: Result<T, occurrence::OccurrenceError>) -> T {
    match value {
        Ok(v) => v,
        Err(e) => {
            eprintln!("{}", e.to_json());
            std::process::exit(2);
        }
    }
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

fn emit(phase: &str, prepared: &str, registration: &str, begin: Option<&str>, audit: Option<&str>) {
    println!(
        "{{\"schema\":\"SimLang-Native-BeginDriver-v1\",\"status\":{},\"prepared_json\":{},\"registration_json\":{},\"begin_json\":{},\"audit_json\":{},\"qualification_only\":true,\"production_dispatch_authorized\":false,\"primitive_words_consumed\":0,\"numeric_candidates\":0,\"method_invocations\":0,\"scientific_admissions\":0,\"scientific_commits\":0,\"reports\":0}}",
        quote(phase),
        quote(prepared),
        quote(registration),
        begin.map(quote).unwrap_or_else(|| "null".to_owned()),
        audit.map(quote).unwrap_or_else(|| "null".to_owned())
    );
    std::io::stdout()
        .flush()
        .unwrap_or_else(|e| fail("OUTPUT_IO", e.to_string()));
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

fn main() {
    let mut iterator = std::env::args_os().skip(1);
    let raw: Vec<_> = iterator.by_ref().take(7).collect();
    if iterator.next().is_some() || !(4..=6).contains(&raw.len()) {
        fail(
            "USAGE",
            "begin_vectors MODE SOURCE PRIVATE_ROOT OCCURRENCE [SELECTOR] [REPLICATE]",
        );
    }
    let args: Vec<String> = raw
        .into_iter()
        .map(|v| {
            v.into_string()
                .unwrap_or_else(|_| fail("ARGUMENT_ENCODING", "UTF-8 arguments required"))
        })
        .collect();
    if args.iter().any(|v| v.len() > 8192) || args.iter().map(String::len).sum::<usize>() > 32768 {
        fail(
            "ARGUMENT_LIMIT",
            "argument bytes exceed qualification driver bounds",
        );
    }
    let mode = args[0].as_str();
    if !matches!(
        mode,
        "begin"
            | "register"
            | "double-begin"
            | "hold"
            | "hold-begin"
            | "crash-after-register"
            | "crash-after-begin"
            | "refuse-workers"
            | "refuse-backend"
            | "refuse-epoch"
            | "refuse-generation"
    ) {
        fail("USAGE", "unsupported qualification mode");
    }
    let replicate = args.get(5).map(|s| {
        s.parse::<u32>()
            .unwrap_or_else(|_| fail("ARGUMENT_REPLICATE", "exact u32 replicate required"))
    });
    let bytes = source(&args[1]);
    let document = checked::check_and_plan(&bytes, &args[1], None).unwrap_or_else(|e| {
        eprintln!("{}", e.to_json());
        std::process::exit(2);
    });
    let mut options = occurrence::OccurrenceOptions::new(&args[3]);
    match mode {
        "refuse-workers" => options.workers = 2,
        "refuse-backend" => options.backend = "distributed".to_owned(),
        "refuse-epoch" => options.epoch = 2,
        "refuse-generation" => options.generation = 2,
        _ => (),
    }
    let prepared = engine(occurrence::prepare_occurrence(&document, options));
    let prepared_json = prepared.to_json().to_owned();
    let selector = args.get(4).map(String::as_str).unwrap_or("first-generator");
    let selected = if selector == "unknown" {
        "unregistered-task-identity".to_owned()
    } else {
        let mut candidates: Vec<_> = prepared
            .tasks()
            .iter()
            .filter(|task| {
                let matches_selector = match selector {
                    "first-generator" | "last-generator" => task.begin_eligible(),
                    "first-observation" => task.operation() == "observe_projection",
                    "first-method" => task.logical_node().contains(":method|"),
                    "first-blocked" => !task.begin_eligible(),
                    _ => task.identity() == selector,
                };
                matches_selector && replicate.is_none_or(|value| task.replicate() == value)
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
                    "requested task is absent from the complete registered roster",
                )
            })
    };
    let mut store = engine(prepared.create_under_root(Path::new(&args[2])));
    let registration = store.registration_json().to_owned();
    if mode == "crash-after-register" {
        // Deliberate no-unwind process exit after durable registration, before
        // a BEGIN request or a client-facing success acknowledgement.
        std::process::exit(73);
    }
    let begin = if matches!(mode, "register" | "hold") {
        None
    } else {
        Some(engine(store.begin(&selected)).to_json().to_owned())
    };
    if mode == "crash-after-begin" {
        // A real process exit at the completed durable-BEGIN boundary. This is
        // not evidence for an unsynchronized write window or hardware power loss.
        std::process::exit(74);
    }
    if mode == "double-begin" {
        let _ = engine(store.begin(&selected));
        fail(
            "DRIVER_UNEXPECTED_SECOND_BEGIN",
            "second BEGIN unexpectedly succeeded",
        );
    }
    if matches!(mode, "hold" | "hold-begin") {
        emit(
            "Holding",
            &prepared_json,
            &registration,
            begin.as_deref(),
            None,
        );
        hold();
    }
    let audit = engine(store.audit_json());
    emit(
        "Complete",
        &prepared_json,
        &registration,
        begin.as_deref(),
        Some(&audit),
    );
}
