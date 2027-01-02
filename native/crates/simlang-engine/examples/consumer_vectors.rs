//! Development-only individual-task consumer lifecycle and evidence exporter.
//! The driver loops trusted engine calls; exported records import no authority.
use simlang_engine::{checked, commitment, consumers, invocation, occurrence};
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
        "{{\"schema\":\"SimLang-Native-ConsumerDriverDiagnostic-v1\",\"status\":\"Refused\",\"stage\":\"qualification_consumer_driver\",\"code\":{},\"message\":{},\"production_dispatch_authorized\":false,\"commitment_status\":\"not_asserted_by_driver_diagnostic\"}}",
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

fn consumer_audit(store: &occurrence::OccurrenceStore) -> String {
    store
        .consumer_audit_json()
        .unwrap_or_else(|error| error.to_json())
}

fn consumed<T>(value: consumers::Result<T>) -> T {
    value.unwrap_or_else(|error| {
        eprintln!("{}", error.to_json());
        std::process::exit(2)
    })
}

#[derive(Default)]
struct Step {
    task_identity: String,
    begin: Option<String>,
    invocation: Option<String>,
    candidate: Option<String>,
    eligibility: Option<String>,
    request: Option<String>,
    commitment: Option<String>,
    replay: Option<String>,
    resolution: Option<String>,
    discarded_acknowledgement: bool,
}
fn optional(value: &Option<String>) -> String {
    value
        .as_deref()
        .map(quote)
        .unwrap_or_else(|| "null".to_owned())
}
impl Step {
    fn to_json(&self) -> String {
        format!(
            "{{\"task_identity\":{},\"begin_json\":{},\"invocation_json\":{},\"candidate_json\":{},\"eligibility_json\":{},\"request_json\":{},\"commitment_json\":{},\"replay_json\":{},\"resolution_json\":{},\"discarded_returned_acknowledgement\":{}}}",
            quote(&self.task_identity),
            optional(&self.begin),
            optional(&self.invocation),
            optional(&self.candidate),
            optional(&self.eligibility),
            optional(&self.request),
            optional(&self.commitment),
            optional(&self.replay),
            optional(&self.resolution),
            self.discarded_acknowledgement,
        )
    }
}
struct Evidence {
    generator_snapshot: String,
    tasks: Vec<String>,
    steps: Vec<Step>,
    audit: String,
    generator_resolution: Option<String>,
    first_consumer_resolution: Option<String>,
    refusals: Vec<String>,
}
impl Evidence {
    fn emit(&self, status: &str, cut: &str) {
        let tasks = self
            .tasks
            .iter()
            .map(|s| quote(s))
            .collect::<Vec<_>>()
            .join(",");
        let steps = self
            .steps
            .iter()
            .map(Step::to_json)
            .collect::<Vec<_>>()
            .join(",");
        let refusals = self
            .refusals
            .iter()
            .map(|s| quote(s))
            .collect::<Vec<_>>()
            .join(",");
        println!(
            "{{\"schema\":\"SimLang-Native-ConsumerDriver-v1\",\"status\":{},\"completed_cut\":{},\"generator_snapshot_json\":{},\"consumer_tasks_json\":[{}],\"steps\":[{}],\"consumer_audit_json\":{},\"generator_resolution_after_consumers_json\":{},\"first_consumer_resolution_after_descendants_json\":{},\"expected_refusals_json\":[{}],\"qualification_only\":true,\"production_dispatch_authorized\":false,\"whole_scientific_units_completed\":0,\"reports\":0,\"resume_authorized\":false}}",
            quote(status),
            quote(cut),
            quote(&self.generator_snapshot),
            tasks,
            steps,
            quote(&self.audit),
            optional(&self.generator_resolution),
            optional(&self.first_consumer_resolution),
            refusals,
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
            "consumer_vectors MODE SOURCE PRIVATE_ROOT OCCURRENCE [SELECTOR] [REPLICATE]",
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
        "consume"
            | "begin-only"
            | "invocation-only"
            | "candidate-only"
            | "request-only"
            | "discard-ack"
            | "hold-before-begin"
            | "hold-after-begin"
            | "hold-before-commit"
            | "hold-after-commit"
            | "exit-after-begin"
            | "exit-after-commit"
            | "uncommitted-generator"
            | "out-of-order"
            | "unknown-task"
            | "generator-task"
            | "other-unit"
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
    let eligible = invoke(candidate.check_eligibility());
    let eligibility_json = eligible.to_json();
    let invocation_audit = occurred(store.audit_json());
    let invocation_snapshot = format!(
        "{{\"schema\":\"SimLang-Native-InvocationDriver-v1\",\"status\":\"Complete\",\"prepared_json\":{},\"registration_json\":{},\"begin_json\":{},\"selected_task\":{},\"invocation_json\":{},\"candidate_json\":{},\"eligibility_json\":{},\"audit_json\":{},\"expected_refusal_json\":null,\"qualification_only\":true,\"production_dispatch_authorized\":false,\"scientific_admission\":false,\"scientific_commits\":0,\"reports\":0,\"resume_authorized\":false}}",
        quote(&prepared_json),
        quote(&registration),
        quote(&begin_json),
        quote(&selected),
        quote(&invocation_json),
        quote(&candidate_json),
        quote(&eligibility_json),
        quote(&invocation_audit),
    );
    let generator_request = committed(store.prepare_commitment(eligible));
    if mode == "uncommitted-generator" {
        println!("{}", invocation_snapshot);
        std::io::stdout()
            .flush()
            .unwrap_or_else(|e| fail("OUTPUT_IO", e.to_string()));
        consumed(store.consumer_tasks(&generator_request));
        fail(
            "DRIVER_UNEXPECTED_UNCOMMITTED_USE",
            "uncommitted generator unexpectedly supplied consumer authority",
        );
    }
    let generator_commitment = committed(store.commit(&generator_request)).to_json();
    let generator_resolution = committed(store.resolve_commitment(&generator_request)).to_json();
    let generator_replay = committed(store.commit(&generator_request)).to_json();
    let second_begin = second_begin_refusal(&mut store, &selected);
    let generator_audit = occurred(store.audit_json());
    let generator_snapshot = format!(
        "{{\"schema\":\"SimLang-Native-CommitmentDriver-v1\",\"status\":\"Complete\",\"completed_cut\":\"after_exact_resolution_and_idempotent_redelivery\",\"invocation_snapshot_json\":{},\"request_json\":{},\"commitment_json\":{},\"replay_json\":{},\"resolution_json\":{},\"audit_json\":{},\"expected_refusals_json\":[{}],\"discarded_returned_acknowledgement\":false,\"qualification_only\":true,\"production_dispatch_authorized\":false,\"whole_scientific_units_completed\":0,\"reports\":0,\"resume_authorized\":false}}",
        quote(&invocation_snapshot),
        quote(&generator_request.to_json()),
        quote(&generator_commitment),
        quote(&generator_replay),
        quote(&generator_resolution),
        quote(&generator_audit),
        quote(&second_begin),
    );
    let tasks = consumed(store.consumer_tasks(&generator_request));
    let task_ids: Vec<_> = tasks
        .iter()
        .map(|task| task.identity().to_owned())
        .collect();
    let mut evidence = Evidence {
        generator_snapshot,
        tasks: tasks.iter().map(|task| task.to_json()).collect(),
        steps: Vec::new(),
        audit: consumer_audit(&store),
        generator_resolution: None,
        first_consumer_resolution: None,
        refusals: Vec::new(),
    };
    if mode == "hold-before-begin" {
        evidence.emit(
            "HoldingBeforeBegin",
            "after_generator_commit_before_consumer_begin",
        );
        hold();
    }
    if matches!(
        mode,
        "out-of-order" | "unknown-task" | "generator-task" | "other-unit"
    ) {
        let other = match mode {
            "out-of-order" => task_ids.last().cloned().unwrap(),
            "unknown-task" => "unregistered-consumer-task".to_owned(),
            "generator-task" => selected.clone(),
            "other-unit" => store
                .tasks()
                .iter()
                .find(|task| {
                    task.operation() == "observe_projection"
                        && !task_ids.iter().any(|id| id == task.identity())
                })
                .unwrap()
                .identity()
                .to_owned(),
            _ => unreachable!(),
        };
        match store.begin_consumer(&generator_request, &other) {
            Err(error) => evidence.refusals.push(error.to_json()),
            Ok(_) => fail(
                "DRIVER_UNEXPECTED_CONSUMER_BEGIN",
                "invalid consumer BEGIN unexpectedly succeeded",
            ),
        }
        evidence.audit = consumer_audit(&store);
        evidence.emit("Complete", "invalid_consumer_task_refused_before_begin");
        return;
    }
    let mut retained_requests = Vec::new();
    for (index, task_identity) in task_ids.iter().enumerate() {
        let mut step = Step {
            task_identity: task_identity.clone(),
            ..Step::default()
        };
        let begin = consumed(store.begin_consumer(&generator_request, task_identity));
        step.begin = Some(begin.to_json());
        evidence.steps.push(step);
        let current = evidence.steps.len() - 1;
        if index == 0 && matches!(mode, "hold-after-begin" | "exit-after-begin" | "begin-only") {
            if mode == "begin-only" {
                drop(begin);
                evidence.audit = consumer_audit(&store);
                evidence.emit(
                    "Complete",
                    "consumer_begin_handle_dropped_without_invocation",
                );
                return;
            }
            evidence.audit = consumer_audit(&store);
            evidence.emit(
                if mode == "hold-after-begin" {
                    "HoldingAfterBegin"
                } else {
                    "BeforeProcessExit"
                },
                "after_completed_consumer_begin_before_invocation",
            );
            if mode == "exit-after-begin" {
                std::process::exit(77);
            }
            hold();
        }
        let invocation = consumed(store.prepare_consumer_invocation(begin));
        evidence.steps[current].invocation = Some(invocation.to_json());
        if index == 0 && mode == "invocation-only" {
            drop(invocation);
            evidence.audit = consumer_audit(&store);
            evidence.emit(
                "Complete",
                "consumer_invocation_handle_dropped_without_realization",
            );
            return;
        }
        let candidate = consumed(invocation.realize());
        evidence.steps[current].candidate = Some(candidate.to_json());
        if index == 0 && mode == "candidate-only" {
            drop(candidate);
            evidence.audit = consumer_audit(&store);
            evidence.emit("Complete", "consumer_candidate_dropped_without_eligibility");
            return;
        }
        let eligible = consumed(candidate.check_eligibility());
        evidence.steps[current].eligibility = Some(eligible.to_json());
        let request = consumed(store.prepare_consumer_commitment(eligible));
        evidence.steps[current].request = Some(request.to_json());
        if index == 0 && mode == "request-only" {
            match store.resolve_consumer(&request) {
                Err(error) => evidence.refusals.push(error.to_json()),
                Ok(_) => fail(
                    "DRIVER_UNEXPECTED_PENDING_RESOLUTION",
                    "unpublished consumer request unexpectedly resolved",
                ),
            }
            drop(request);
            evidence.audit = consumer_audit(&store);
            evidence.emit("Complete", "consumer_request_dropped_without_commitment");
            return;
        }
        if index == 0 && mode == "hold-before-commit" {
            evidence.audit = consumer_audit(&store);
            evidence.emit(
                "HoldingBeforeCommit",
                "after_consumer_request_preparation_before_commit",
            );
            hold();
        }
        let disposition = consumed(store.commit_consumer(&request));
        if index == 0 && mode == "discard-ack" {
            drop(disposition);
            evidence.steps[current].discarded_acknowledgement = true;
        } else {
            evidence.steps[current].commitment = Some(disposition.to_json());
        }
        if index == 0 && matches!(mode, "hold-after-commit" | "exit-after-commit") {
            evidence.audit = consumer_audit(&store);
            evidence.emit(
                if mode == "hold-after-commit" {
                    "HoldingAfterCommit"
                } else {
                    "BeforeProcessExit"
                },
                "after_completed_consumer_commit_before_exact_resolution",
            );
            if mode == "exit-after-commit" {
                std::process::exit(78);
            }
            hold();
        }
        evidence.steps[current].resolution =
            Some(consumed(store.resolve_consumer(&request)).to_json());
        evidence.steps[current].replay = Some(consumed(store.commit_consumer(&request)).to_json());
        retained_requests.push(request);
    }
    evidence.generator_resolution =
        Some(committed(store.resolve_commitment(&generator_request)).to_json());
    if let Some(first) = retained_requests.first() {
        evidence.first_consumer_resolution =
            Some(consumed(store.resolve_consumer(first)).to_json());
    }
    evidence.audit = consumer_audit(&store);
    evidence.emit(
        "Complete",
        "all_selected_consumer_tasks_committed_and_exact_requests_resolved",
    );
}
