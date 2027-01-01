//! Development-only primitive interoperability exporter; no scientific study.
use simlang_engine::rng::{self, RngError, RngResult};

fn decimal(value: &str) -> RngResult<u32> {
    if value.is_empty() || !value.bytes().all(|b| b.is_ascii_digit()) {
        return Err(RngError::new(
            "INTEGER",
            "unsigned decimal argument required",
        ));
    }
    value
        .parse()
        .map_err(|_| RngError::new("INTEGER", "argument exceeds integer representation"))
}

fn numbers(values: &[u32]) -> String {
    values
        .iter()
        .map(u32::to_string)
        .collect::<Vec<_>>()
        .join(",")
}

fn json_string(value: &str) -> String {
    let mut output = String::new();
    for character in value.chars() {
        match character {
            '"' => output.push_str("\\\""),
            '\\' => output.push_str("\\\\"),
            '\n' => output.push_str("\\n"),
            '\r' => output.push_str("\\r"),
            '\t' => output.push_str("\\t"),
            c if c.is_control() => output.push_str(&format!("\\u{:04x}", u32::from(c))),
            c => output.push(c),
        }
    }
    output
}

fn run() -> RngResult<()> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    if args.len() != 4 {
        return Err(RngError::new("USAGE", "rng_vectors SEED SLOT OFFSET COUNT"));
    }
    let seed = decimal(&args[0])?;
    let slot = decimal(&args[1])?;
    let offset = decimal(&args[2])?;
    let count = decimal(&args[3])?;
    let start = rng::jump(&rng::master(seed)?, slot, offset)?;
    if count > rng::MAX_DRAW_COUNT {
        return Err(RngError::new("INTEGER", "primitive count exceeds 100000"));
    }
    if offset
        .checked_add(count)
        .is_none_or(|end| end > rng::MAX_OFFSET)
    {
        return Err(RngError::new(
            "BUDGET",
            "offset plus count exceeds reference budget",
        ));
    }
    let mut end = start.clone();
    let mut numerators = Vec::with_capacity(count as usize);
    let mut bits = Vec::with_capacity(count as usize);
    for _ in 0..count {
        let primitive = rng::step(&end)?;
        numerators.push(primitive.numerator);
        bits.push(format!("\"{:016x}\"", primitive.uniform.to_bits()));
        end = primitive.state;
    }
    println!(
        "{{\"seed\":{seed},\"slot\":{slot},\"offset\":{offset},\"count\":{count},\"start\":[{}],\"numerators\":[{}],\"uniform_bits\":[{}],\"end\":[{}]}}",
        numbers(&start.words),
        numbers(&numerators),
        bits.join(","),
        numbers(&end.words)
    );
    Ok(())
}

fn main() {
    if let Err(error) = run() {
        eprintln!(
            "{{\"code\":\"{}\",\"message\":\"{}\"}}",
            error.code,
            json_string(&error.message)
        );
        std::process::exit(2);
    }
}
