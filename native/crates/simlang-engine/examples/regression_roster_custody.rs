//! Exercise the public native custody path at selected durable frontiers.
use simlang_engine::{evaluation, occurrence::OccurrenceOptions};
use std::fs;
use std::io::{self, Write};
use std::path::Path;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let arguments: Vec<_> = std::env::args().skip(1).collect();
    let [source, root, label, cut] = arguments.as_slice() else {
        return Err("usage: regression_roster_custody SOURCE ROOT LABEL CUT".into());
    };
    let options = OccurrenceOptions::new(label);
    let mut study = match cut.as_str() {
        "admission" | "producer" | "consumer" => {
            let document =
                simlang_engine::source::check_and_plan(&fs::read(source)?, source, None)?;
            let prepared = evaluation::prepare(&document, options)?;
            if cut == "admission" {
                println!("{}", prepared.resource_json()?);
                return Ok(());
            }
            prepared.create_under_root(Path::new(root))?
        }
        "evaluation" | "seal" => {
            evaluation::recover_original(Path::new(source), Path::new(root), None, options)?
        }
        _ => return Err("unregistered qualification frontier".into()),
    };
    if study.producer().reconciliation_json().is_none() {
        let mut producer = study.producer_mut()?;
        let mut steps = 0;
        while let Some(request) = producer.next_request()? {
            producer.step(&request)?;
            steps += 1;
            if cut == "consumer" && steps == 2 {
                break;
            }
            if let Some(unit) = producer.pending_unit_reconciliation() {
                producer.reconcile_unit(unit)?;
                if cut == "producer" {
                    break;
                }
            }
        }
        if matches!(cut.as_str(), "evaluation" | "seal") {
            producer.reconcile()?;
        }
    }
    if matches!(cut.as_str(), "evaluation" | "seal") {
        while let Some(request) = study.next_request()? {
            study.evaluate(&request)?;
            if let Some(unit) = study.pending_unit_closure() {
                study.close_unit(unit)?;
                if cut == "evaluation" {
                    break;
                }
            }
        }
    }
    if cut == "seal" {
        study.seal()?;
    }
    println!("DURABLE {cut}");
    io::stdout().flush()?;
    loop {
        std::thread::park();
    }
}
