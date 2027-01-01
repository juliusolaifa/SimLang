//! Development-only source/candidate and numerical conformance exporter.
//! This is deliberately not a production `simlang run` command.
use numerics::{NumericError, NumericResult};
use simlang_engine::{checked, exact::Exact, numerics, realization};
use std::io::Read;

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
fn error(code: &'static str, message: &str) -> NumericError {
    NumericError {
        code,
        message: message.to_owned(),
    }
}
fn hex(value: &str) -> NumericResult<f64> {
    if value.len() != 16 || !value.bytes().all(|b| b.is_ascii_hexdigit()) {
        return Err(error(
            "PROBE_ARGUMENT",
            "binary64 arguments require exactly 16 hexadecimal digits",
        ));
    }
    u64::from_str_radix(value, 16)
        .map(f64::from_bits)
        .map_err(|_| error("PROBE_ARGUMENT", "invalid binary64 encoding"))
}
fn numeric(op: &str, args: &[String]) -> NumericResult<f64> {
    if args.len() > 4098 {
        return Err(error(
            "PROBE_ARGUMENT_LIMIT",
            "numerical probe exceeds 4098 arguments",
        ));
    }
    if op == "exact" {
        if args.len() != 1 {
            return Err(error("PROBE_ARITY", "exact RATIONAL requires one argument"));
        }
        return Exact::parse(&args[0])
            .map(|v| realization::exact_to_binary64(&v))
            .map_err(|e| error(e.code, e.message));
    }
    let (rounded, values) = if op == "sd" {
        let Some(first) = args.first() else {
            return Err(error("PROBE_ARITY", "sd ROUNDED_BOOL HEX... required"));
        };
        if first != "true" && first != "false" {
            return Err(error(
                "PROBE_ARGUMENT",
                "rounded flag must be true or false",
            ));
        }
        (first == "true", &args[1..])
    } else {
        (true, args)
    };
    let values = values
        .iter()
        .map(|v| hex(v))
        .collect::<NumericResult<Vec<_>>>()?;
    match op {
        "mean" => numerics::ordered_mean(&values),
        "sd" => numerics::sample_sd(&values, rounded),
        "normal" if values.len() == 4 => {
            numerics::normal(values[0], values[1], values[2], values[3])
        }
        "student-t" if values.len() == 2 => numerics::student_t_quantile(values[0], values[1]),
        "finite" if values.len() == 1 => numerics::checked_finite(values[0]),
        "normal" | "student-t" | "finite" => {
            Err(error("PROBE_ARITY", "incorrect numerical argument count"))
        }
        _ => Err(error(
            "PROBE_OPERATION",
            "unsupported development probe operation",
        )),
    }
}
fn main() {
    let mut argv = std::env::args().skip(1);
    let args: Vec<String> = argv.by_ref().take(4101).collect();
    if argv.next().is_some() || args.len() > 4100 {
        eprintln!("{{\"status\":\"Refused\",\"code\":\"PROBE_ARGUMENT_LIMIT\"}}");
        std::process::exit(2);
    }
    if args.first().is_some_and(|s| s == "--numeric") {
        let Some(op) = args.get(1) else {
            eprintln!("{{\"status\":\"Refused\",\"code\":\"USAGE\"}}");
            std::process::exit(2);
        };
        let result = numeric(op, &args[2..]);
        let inputs = args[2..]
            .iter()
            .map(|v| quote(v))
            .collect::<Vec<_>>()
            .join(",");
        match result {
            Ok(value) => println!(
                "{{\"op\":{},\"inputs\":[{}],\"status\":\"Available\",\"code\":null,\"bits\":\"{:016x}\",\"display\":{},\"scientific_admission\":false}}",
                quote(op),
                inputs,
                value.to_bits(),
                quote(&value.to_string())
            ),
            Err(error) => {
                println!(
                    "{{\"op\":{},\"inputs\":[{}],\"status\":\"Unavailable\",\"code\":{},\"bits\":null,\"message\":{},\"scientific_admission\":false}}",
                    quote(op),
                    inputs,
                    quote(error.code),
                    quote(&error.message)
                );
                std::process::exit(2);
            }
        }
        return;
    }
    if !(1..=2).contains(&args.len()) {
        eprintln!(
            "{{\"status\":\"Refused\",\"code\":\"USAGE\",\"message\":\"realization_vectors SOURCE [STUDY], or --numeric OP ARGS...\"}}"
        );
        std::process::exit(2);
    }
    // Reject existing nonregular surfaces before opening them (notably FIFOs),
    // then recheck the opened handle and bound the read against later growth.
    if !std::fs::metadata(&args[0]).is_ok_and(|m| m.is_file()) {
        eprintln!("{{\"status\":\"Refused\",\"code\":\"SOURCE_IO\"}}");
        std::process::exit(2);
    }
    let file = match std::fs::File::open(&args[0]) {
        Ok(v) => v,
        Err(e) => {
            eprintln!(
                "{{\"status\":\"Refused\",\"code\":\"SOURCE_IO\",\"message\":{}}}",
                quote(&e.to_string())
            );
            std::process::exit(2);
        }
    };
    let metadata = match file.metadata() {
        Ok(v) => v,
        Err(e) => {
            eprintln!(
                "{{\"status\":\"Refused\",\"code\":\"SOURCE_IO\",\"message\":{}}}",
                quote(&e.to_string())
            );
            std::process::exit(2);
        }
    };
    if !metadata.is_file() || metadata.len() > simlang_engine::frontend::MAX_SOURCE_BYTES as u64 {
        eprintln!("{{\"status\":\"Refused\",\"code\":\"SOURCE_LIMIT\"}}");
        std::process::exit(2);
    }
    let mut bytes = Vec::new();
    if let Err(e) = file
        .take(simlang_engine::frontend::MAX_SOURCE_BYTES as u64 + 1)
        .read_to_end(&mut bytes)
    {
        eprintln!(
            "{{\"status\":\"Refused\",\"code\":\"SOURCE_IO\",\"message\":{}}}",
            quote(&e.to_string())
        );
        std::process::exit(2);
    }
    if bytes.len() > simlang_engine::frontend::MAX_SOURCE_BYTES {
        eprintln!("{{\"status\":\"Refused\",\"code\":\"SOURCE_LIMIT\"}}");
        std::process::exit(2);
    }
    let document = match checked::check_and_plan(&bytes, &args[0], args.get(1).map(String::as_str))
    {
        Ok(v) => v,
        Err(e) => {
            eprintln!("{}", e.to_json());
            std::process::exit(2);
        }
    };
    match realization::qualification_realize(&document) {
        Ok(v) => println!("{}", v.to_json()),
        Err(e) => {
            eprintln!("{}", e.to_json());
            std::process::exit(2);
        }
    }
}
