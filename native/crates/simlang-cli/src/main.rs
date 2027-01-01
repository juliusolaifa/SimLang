use simlang_engine::frontend::{MAX_AST_DEPTH, MAX_PARSE_DEPTH, MAX_SOURCE_BYTES, MAX_TOKENS};
use simlang_engine::{BOOK_COMMIT, BUILD_COMMIT, REFERENCE_COMMIT, REFERENCE_VERSION, VERSION};
use std::env;
use std::ffi::OsString;
use std::fmt::Write as FmtWrite;
use std::fs::File;
use std::io::{self, Read, Write};
use std::path::Path;
use std::process::ExitCode;

const HELP: &str = "SimLang native foundations\n\n\
Usage:\n\
  simlang capabilities\n\
  simlang check --syntax-only FILE\n\
  simlang --help\n\
  simlang --version\n\n\
check inspects native syntax and original source locations.\n\
Scientific typing, execution plans, and study execution are not available in this build.\n\
run returns a structured capability refusal without creating a results store.\n\n\
Exit codes: 0 success, 2 command usage, 3 source/parse refusal,\n\
            4 execution unavailable, 5 input/output failure.\n";

fn quote(value: &str) -> String {
    let mut result = String::with_capacity(value.len() + 2);
    result.push('"');
    for c in value.chars() {
        match c {
            '"' => result.push_str("\\\""),
            '\\' => result.push_str("\\\\"),
            '\n' => result.push_str("\\n"),
            '\r' => result.push_str("\\r"),
            '\t' => result.push_str("\\t"),
            c if c <= '\u{1f}' => {
                let _ = write!(result, "\\u{:04x}", c as u32);
            }
            c => result.push(c),
        }
    }
    result.push('"');
    result
}

fn emit(text: &str, error: bool, code: u8) -> ExitCode {
    let bytes = format!("{text}\n");
    let written = if error {
        io::stderr().lock().write_all(bytes.as_bytes())
    } else {
        io::stdout().lock().write_all(bytes.as_bytes())
    };
    ExitCode::from(if written.is_ok() { code } else { 5 })
}

fn diagnostic(code: &str, stage: &str, message: &str, exit: u8) -> ExitCode {
    emit(
        &format!(
            "{{\"schema\":\"SimLangNativeDiagnostic/v0.1\",\"status\":\"Refused\",\"stage\":{},\"code\":{},\"message\":{},\"scientific_work_started\":false,\"dispatch_authorized\":false}}",
            quote(stage),
            quote(code),
            quote(message)
        ),
        true,
        exit,
    )
}

fn capabilities() -> String {
    format!(
        "{{\"schema\":\"SimLangNativeCapabilities/v0.1\",\"version\":{},\"build_commit\":{},\"reference_version\":{},\"reference_commit\":{},\"book_commit\":{},\"stage\":\"m1-foundations\",\"operations\":[\"source.read\",\"source.syntax_inspection\"],\"randomization_library\":\"MRG32k3a-reference-r1\",\"unicode_profile\":\"15.1.0\",\"bounds\":{{\"source_bytes\":{MAX_SOURCE_BYTES},\"tokens\":{MAX_TOKENS},\"parser_depth\":{MAX_PARSE_DEPTH},\"ast_depth\":{MAX_AST_DEPTH}}},\"scientific_typing\":false,\"plan_ready\":false,\"scientific_execution\":false,\"scientific_admission\":false,\"dispatch_authorized\":false}}",
        quote(VERSION),
        quote(BUILD_COMMIT),
        quote(REFERENCE_VERSION),
        quote(REFERENCE_COMMIT),
        quote(BOOK_COMMIT)
    )
}

fn check(args: &[OsString]) -> ExitCode {
    let mut syntax_only = false;
    let mut after_separator = false;
    let mut source_file: Option<&OsString> = None;
    for arg in args {
        if !after_separator && arg == "--" {
            after_separator = true;
        } else if !after_separator && arg == "--syntax-only" && !syntax_only {
            syntax_only = true;
        } else if !after_separator && arg.to_string_lossy().starts_with('-') {
            return diagnostic("CLI_OPTION", "cli", "Unknown or repeated check option.", 2);
        } else if source_file.replace(arg).is_some() {
            return diagnostic(
                "CLI_SOURCE",
                "cli",
                "check requires exactly one source file.",
                2,
            );
        }
    }
    let Some(source_file) = source_file else {
        return diagnostic("CLI_SOURCE", "cli", "check requires one source file.", 2);
    };
    if !syntax_only {
        return diagnostic(
            "CLI_SCOPE",
            "cli",
            "This build requires check --syntax-only FILE.",
            2,
        );
    }
    let path = Path::new(source_file);
    let before_open = match std::fs::metadata(path) {
        Ok(metadata) => metadata,
        Err(error) => return diagnostic("SOURCE_IO", "source", &error.to_string(), 5),
    };
    if !before_open.is_file() {
        return diagnostic(
            "SOURCE_FILE",
            "source",
            "Source input must be a regular file.",
            5,
        );
    }
    let file = match File::open(path) {
        Ok(file) => file,
        Err(error) => return diagnostic("SOURCE_IO", "source", &error.to_string(), 5),
    };
    let metadata = match file.metadata() {
        Ok(metadata) => metadata,
        Err(error) => return diagnostic("SOURCE_IO", "source", &error.to_string(), 5),
    };
    if !metadata.is_file() {
        return diagnostic(
            "SOURCE_FILE",
            "source",
            "Source input must be a regular file.",
            5,
        );
    }
    if metadata.len() > MAX_SOURCE_BYTES as u64 {
        return diagnostic(
            "SOURCE_LIMIT",
            "source",
            "Source exceeds the 1 MiB inspection bound.",
            3,
        );
    }
    let mut bytes = Vec::with_capacity(metadata.len() as usize);
    if let Err(error) = file
        .take(MAX_SOURCE_BYTES as u64 + 1)
        .read_to_end(&mut bytes)
    {
        return diagnostic("SOURCE_IO", "source", &error.to_string(), 5);
    }
    match simlang_engine::frontend::inspect(&bytes) {
        Ok(inspection) => emit(&inspection.to_json(), false, 0),
        Err(error) => emit(&error.to_json(), true, 3),
    }
}

fn main() -> ExitCode {
    let args: Vec<OsString> = env::args_os().skip(1).collect();
    let Some(command) = args.first().and_then(|arg| arg.to_str()) else {
        return diagnostic(
            "CLI_COMMAND",
            "cli",
            "A UTF-8 command is required. Use --help.",
            2,
        );
    };
    match command {
        "--help" | "-h" if args.len() == 1 => emit(HELP.trim_end(), false, 0),
        "--version" | "-V" if args.len() == 1 => {
            emit(&format!("simlang {VERSION} ({BUILD_COMMIT})"), false, 0)
        }
        "capabilities" if args.len() == 1 || (args.len() == 2 && args[1] == "--json") => {
            emit(&capabilities(), false, 0)
        }
        "check" => check(&args[1..]),
        "run" if args.len() == 2 => diagnostic(
            "NATIVE_EXECUTION_UNAVAILABLE",
            "capability",
            "Study execution requires the checked scientific plan, realization, and evidence services. This foundation build provides syntax inspection only.",
            4,
        ),
        _ => diagnostic(
            "CLI_COMMAND",
            "cli",
            "Unknown command or arguments. Use --help.",
            2,
        ),
    }
}
