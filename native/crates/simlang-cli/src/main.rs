use simlang_engine::checked::{
    MAX_DESCRIPTOR_BYTES, MAX_DRAW_COUNT, MAX_EDGES, MAX_FACTORS, MAX_ID_BYTES, MAX_METHODS,
    MAX_NODES, MAX_REPLICATES, MAX_SCENARIOS, MAX_UNITS, PROFILE_ID,
};
use simlang_engine::exact::{MAX_DECIMAL_DIGITS, MAX_DECIMAL_EXPONENT};
use simlang_engine::frontend::{MAX_AST_DEPTH, MAX_PARSE_DEPTH, MAX_SOURCE_BYTES, MAX_TOKENS};
use simlang_engine::identity::{MAX_CANONICAL_BYTES, MAX_CANONICAL_DEPTH};
use simlang_engine::rng::MAX_SEED;
use simlang_engine::{BOOK_COMMIT, BUILD_COMMIT, REFERENCE_COMMIT, REFERENCE_VERSION, VERSION};
use std::env;
use std::ffi::OsString;
use std::fmt::Write as FmtWrite;
use std::fs::File;
use std::io::{self, Read, Write};
use std::path::Path;
use std::process::ExitCode;

const HELP: &str = concat!(
    "SimLang native engine\n\n",
    "Usage:\n",
    "  simlang capabilities\n",
    "  simlang check FILE [--study NAME]\n",
    "  simlang check --syntax-only FILE\n",
    "  simlang plan FILE [--study NAME]\n",
    "  simlang --help\n",
    "  simlang --version\n\n",
    "check validates the selected scalar scientific planning profile.\n",
    "plan returns its verified inspection descriptor and separate source/request identities.\n",
    "Neither command creates a store, allocates streams, or starts scientific work.\n",
    "run remains unavailable until runtime, admission and evidence services are qualified.\n\n",
    "Exit codes: 0 success, 2 command usage, 3 source/static/plan refusal,\n",
    "            4 capability unavailable, 5 input/output failure.\n",
);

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
        "{{\"schema\":\"SimLangNativeCapabilities/v0.2\",\"version\":{},\"build_commit\":{},\"reference_version\":{},\"reference_commit\":{},\"book_commit\":{},\"stage\":\"m1-evaluation-reports\",\"operations\":[\"source.read\",\"source.syntax_inspection\",\"scientific.check\",\"scientific.plan\"],\"planning_profile\":{},\"source_binding_profile\":\"single-module-explicit-study-v1\",\"randomization_library\":\"MRG32k3a-reference-r1\",\"unicode_profile\":\"15.1.0\",\"bounds\":{{\"source_bytes\":{MAX_SOURCE_BYTES},\"tokens\":{MAX_TOKENS},\"parser_depth\":{MAX_PARSE_DEPTH},\"ast_depth\":{MAX_AST_DEPTH},\"ast_root_depth\":0,\"scenarios\":{MAX_SCENARIOS},\"units\":{MAX_UNITS},\"factors\":{MAX_FACTORS},\"methods\":{MAX_METHODS},\"draw_count\":{MAX_DRAW_COUNT},\"replicates\":{MAX_REPLICATES},\"seed\":{MAX_SEED},\"identity_bytes\":{MAX_ID_BYTES},\"descriptor_bytes\":{MAX_DESCRIPTOR_BYTES},\"canonical_bytes\":{MAX_CANONICAL_BYTES},\"canonical_depth\":{MAX_CANONICAL_DEPTH},\"plan_nodes\":{MAX_NODES},\"plan_edges\":{MAX_EDGES},\"decimal_digits\":{MAX_DECIMAL_DIGITS},\"decimal_exponent_magnitude\":{MAX_DECIMAL_EXPONENT}}},\"numerical_candidate_library\":true,\"occurrence_begin_library\":true,\"governed_generator_invocation_library\":true,\"generator_commitment_library\":true,\"governed_consumer_library\":true,\"serial_study_library\":true,\"evaluation_report_library\":true,\"capability_interface_scope\":\"public_cli_inspection\",\"qualification_driver_only\":true,\"scientific_typing\":true,\"plan_verification\":true,\"plan_ready\":false,\"runtime_ready\":false,\"scientific_execution\":false,\"scientific_admission\":false,\"dispatch_authorized\":false}}",
        quote(VERSION),
        quote(BUILD_COMMIT),
        quote(REFERENCE_VERSION),
        quote(REFERENCE_COMMIT),
        quote(BOOK_COMMIT),
        quote(PROFILE_ID)
    )
}

fn read_source(path: &Path) -> Result<Vec<u8>, ExitCode> {
    let before = std::fs::metadata(path)
        .map_err(|error| diagnostic("SOURCE_IO", "source", &error.to_string(), 5))?;
    if !before.is_file() {
        return Err(diagnostic(
            "SOURCE_FILE",
            "source",
            "Source input must be a regular file.",
            5,
        ));
    }
    let file = File::open(path)
        .map_err(|error| diagnostic("SOURCE_IO", "source", &error.to_string(), 5))?;
    let metadata = file
        .metadata()
        .map_err(|error| diagnostic("SOURCE_IO", "source", &error.to_string(), 5))?;
    if !metadata.is_file() {
        return Err(diagnostic(
            "SOURCE_FILE",
            "source",
            "Source input must be a regular file.",
            5,
        ));
    }
    if metadata.len() > MAX_SOURCE_BYTES as u64 {
        return Err(diagnostic(
            "SOURCE_LIMIT",
            "source",
            "Source exceeds the 1 MiB inspection bound.",
            3,
        ));
    }
    let mut bytes = Vec::with_capacity(metadata.len() as usize);
    file.take(MAX_SOURCE_BYTES as u64 + 1)
        .read_to_end(&mut bytes)
        .map_err(|error| diagnostic("SOURCE_IO", "source", &error.to_string(), 5))?;
    Ok(bytes)
}

fn inspect_request(args: &[OsString], plan: bool) -> ExitCode {
    let mut syntax_only = false;
    let mut after_separator = false;
    let mut source_file: Option<&OsString> = None;
    let mut study: Option<&str> = None;
    let mut index = 0;
    while index < args.len() {
        let arg = &args[index];
        if !after_separator && arg == "--" {
            after_separator = true;
        } else if !after_separator && arg == "--syntax-only" && !syntax_only && !plan {
            syntax_only = true;
        } else if !after_separator && arg == "--study" && study.is_none() {
            index += 1;
            study = args
                .get(index)
                .and_then(|value| value.to_str())
                .filter(|value| !value.is_empty());
            if study.is_none() {
                return diagnostic(
                    "CLI_STUDY",
                    "cli",
                    "--study requires a nonempty UTF-8 name.",
                    2,
                );
            }
        } else if !after_separator && arg.to_string_lossy().starts_with('-') {
            return diagnostic(
                "CLI_OPTION",
                "cli",
                "Unknown or repeated inspection option.",
                2,
            );
        } else if source_file.replace(arg).is_some() {
            return diagnostic(
                "CLI_SOURCE",
                "cli",
                "Inspection requires exactly one source file.",
                2,
            );
        }
        index += 1;
    }
    let Some(source_file) = source_file else {
        return diagnostic(
            "CLI_SOURCE",
            "cli",
            "Inspection requires one source file.",
            2,
        );
    };
    if syntax_only && study.is_some() {
        return diagnostic(
            "CLI_SCOPE",
            "cli",
            "--study applies to scientific checking and planning.",
            2,
        );
    }
    let bytes = match read_source(Path::new(source_file)) {
        Ok(bytes) => bytes,
        Err(exit) => return exit,
    };
    if syntax_only {
        return match simlang_engine::frontend::inspect(&bytes) {
            Ok(inspection) => emit(&inspection.to_json(), false, 0),
            Err(error) => emit(&error.to_json(), true, 3),
        };
    }
    let Some(locator) = source_file.to_str() else {
        return diagnostic(
            "SOURCE_LOCATOR_UTF8",
            "source",
            "Scientific source locators must be UTF-8 in this profile.",
            3,
        );
    };
    match simlang_engine::source::check_and_plan(&bytes, locator, study) {
        Ok(document) => emit(
            &if plan {
                document.to_json()
            } else {
                document.check_json()
            },
            false,
            0,
        ),
        Err(error) => {
            let exit = if error.stage == "capability" { 4 } else { 3 };
            emit(&error.to_json(), true, exit)
        }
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
        "check" => inspect_request(&args[1..], false),
        "plan" => inspect_request(&args[1..], true),
        "run" if args.len() == 2 => diagnostic(
            "NATIVE_EXECUTION_UNAVAILABLE",
            "capability",
            "Public study execution requires qualified orchestration, writable recovery and CLI acceptance. Original-owner evaluation and reporting are available only through the bounded library qualification interface.",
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
