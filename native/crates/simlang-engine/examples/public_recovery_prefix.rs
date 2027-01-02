//! Qualification fixture for interruption after a known, durable native cut.
//! The public CLI independently reopens the original store after process loss.

use simlang_engine::{evaluation, occurrence::OccurrenceOptions};
use std::fs;
use std::io::{self, Write};
use std::path::Path;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let arguments: Vec<_> = std::env::args().skip(1).collect();
    let [source, root, label, boundary] = arguments.as_slice() else {
        return Err(
            "usage: public_recovery_prefix SOURCE ROOT OCCURRENCE producer|evaluation".into(),
        );
    };
    if boundary != "producer" && boundary != "evaluation" {
        return Err("unregistered fixture cut".into());
    }
    let document = simlang_engine::source::check_and_plan(&fs::read(source)?, source, None)?;
    let mut execution = evaluation::prepare(&document, OccurrenceOptions::new(label))?
        .create_under_root(Path::new(root))?;
    {
        let mut producer = execution.producer_mut()?;
        while let Some(request) = producer.next_request()? {
            producer.step(&request)?;
            if let Some(unit) = producer.pending_unit_reconciliation() {
                producer.reconcile_unit(unit)?;
                if boundary == "producer" {
                    break;
                }
            }
        }
        if boundary == "evaluation" {
            producer.reconcile()?;
        }
    }
    if boundary == "evaluation" {
        while let Some(request) = execution.next_request()? {
            execution.evaluate(&request)?;
            if let Some(unit) = execution.pending_unit_closure() {
                execution.close_unit(unit)?;
                break;
            }
        }
    }
    println!("{}", execution.audit_json()?);
    io::stdout().flush()?;
    loop {
        std::thread::park();
    }
}
