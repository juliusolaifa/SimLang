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
    "  simlang check --targets-only FILE [--study NAME]\n",
    "  simlang plan FILE [--study NAME]\n",
    "  simlang run FILE [--root NEW_ROOT --occurrence ID] [--study NAME]\n",
    "  simlang run --fresh FILE --root NEW_ROOT --occurrence ID [--study NAME]\n",
    "  simlang run --recover FILE --root ORIGINAL_ROOT --occurrence ID [--study NAME]\n",
    "  simlang --help\n",
    "  simlang --version\n\n",
    "check validates the selected scalar scientific planning profile.\n",
    "plan returns its verified inspection descriptor and separate source/request identities.\n",
    "Neither command creates a store, allocates streams, or starts scientific work.\n",
    "Ordinary run needs a new absolute root and occurrence ID. Set both\n",
    "SIMLANG_RUN_ROOT and SIMLANG_RUN_OCCURRENCE, or supply both options.\n",
    "Explicit recovery requires the exact original source, root and occurrence.\n\n",
    "Exit codes: 0 success, 2 command usage, 3 source/static/plan refusal,\n",
    "            4 capability unavailable, 5 input/output failure, 6 recovery refused.\n",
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
        "{{\"schema\":\"SimLangNativeCapabilities/v0.2\",\"version\":{},\"build_commit\":{},\"reference_version\":{},\"reference_commit\":{},\"book_commit\":{},\"stage\":\"m1-public-serial-cli\",\"operations\":[\"source.read\",\"source.syntax_inspection\",\"scientific.check\",\"scientific.plan\",\"scientific.run.fresh\",\"scientific.run.ordinary\",\"scientific.run.recover\"],\"planning_profile\":{},\"source_binding_profile\":\"single-module-explicit-study-v1\",\"randomization_library\":\"MRG32k3a-reference-r1\",\"unicode_profile\":\"15.1.0\",\"bounds\":{{\"source_bytes\":{MAX_SOURCE_BYTES},\"tokens\":{MAX_TOKENS},\"parser_depth\":{MAX_PARSE_DEPTH},\"ast_depth\":{MAX_AST_DEPTH},\"ast_root_depth\":0,\"scenarios\":{MAX_SCENARIOS},\"units\":{MAX_UNITS},\"factors\":{MAX_FACTORS},\"methods\":{MAX_METHODS},\"draw_count\":{MAX_DRAW_COUNT},\"replicates\":{MAX_REPLICATES},\"seed\":{MAX_SEED},\"identity_bytes\":{MAX_ID_BYTES},\"descriptor_bytes\":{MAX_DESCRIPTOR_BYTES},\"canonical_bytes\":{MAX_CANONICAL_BYTES},\"canonical_depth\":{MAX_CANONICAL_DEPTH},\"plan_nodes\":{MAX_NODES},\"plan_edges\":{MAX_EDGES},\"decimal_digits\":{MAX_DECIMAL_DIGITS},\"decimal_exponent_magnitude\":{MAX_DECIMAL_EXPONENT}}},\"numerical_candidate_library\":true,\"occurrence_begin_library\":true,\"governed_generator_invocation_library\":true,\"generator_commitment_library\":true,\"governed_consumer_library\":true,\"serial_study_library\":true,\"evaluation_report_library\":true,\"explicit_fresh_serial_cli\":true,\"same_binding_recovery\":{},\"ordinary_run_enabled\":{},\"capability_interface_scope\":\"public_cli_inspection_and_scoped_serial_execution\",\"qualification_driver_only\":true,\"scientific_typing\":true,\"plan_verification\":true,\"plan_ready\":false,\"runtime_ready\":false,\"scientific_execution\":false,\"scientific_admission\":false,\"dispatch_authorized\":false}}",
        quote(VERSION),
        quote(BUILD_COMMIT),
        quote(REFERENCE_VERSION),
        quote(REFERENCE_COMMIT),
        quote(BOOK_COMMIT),
        quote(PROFILE_ID),
        native_serial_platform(),
        native_serial_platform()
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
    let mut targets_only = false;
    let mut after_separator = false;
    let mut source_file: Option<&OsString> = None;
    let mut study: Option<&str> = None;
    let mut index = 0;
    while index < args.len() {
        let arg = &args[index];
        if !after_separator && arg == "--" {
            after_separator = true;
        } else if !after_separator
            && arg == "--syntax-only"
            && !syntax_only
            && !targets_only
            && !plan
        {
            syntax_only = true;
        } else if !after_separator
            && arg == "--targets-only"
            && !targets_only
            && !syntax_only
            && !plan
        {
            targets_only = true;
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
    if targets_only {
        return match simlang_engine::source::check_targets(&bytes, locator, study) {
            Ok(output) => emit(&output, false, 0),
            Err(error) => emit(
                &error.to_json(),
                true,
                if error.stage == "capability" { 4 } else { 3 },
            ),
        };
    }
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

fn native_serial_platform() -> bool {
    cfg!(all(target_os = "linux", target_arch = "x86_64"))
}

#[derive(PartialEq, Eq)]
enum RunMode {
    Ordinary,
    Fresh,
    Recover,
}

fn run(args: &[OsString]) -> ExitCode {
    let mut source: Option<&OsString> = None;
    let mut root: Option<&OsString> = None;
    let mut occurrence: Option<&str> = None;
    let mut study: Option<&str> = None;
    let mut mode = RunMode::Ordinary;
    let mut positional_only = false;
    let mut i = 0;
    while i < args.len() {
        let arg = &args[i];
        if !positional_only && arg == "--" {
            positional_only = true;
        } else if !positional_only && arg == "--fresh" && mode == RunMode::Ordinary {
            mode = RunMode::Fresh;
        } else if !positional_only && arg == "--recover" && mode == RunMode::Ordinary {
            mode = RunMode::Recover;
        } else if !positional_only && arg == "--root" && root.is_none() {
            i += 1;
            root = args.get(i).filter(|x| !x.is_empty());
            if root.is_none() {
                return diagnostic("CLI_ROOT", "cli", "--root requires a path.", 2);
            }
        } else if !positional_only && arg == "--occurrence" && occurrence.is_none() {
            i += 1;
            occurrence = args
                .get(i)
                .and_then(|x| x.to_str())
                .filter(|x| !x.is_empty());
            if occurrence.is_none() {
                return diagnostic(
                    "CLI_OCCURRENCE",
                    "cli",
                    "--occurrence requires a UTF-8 identifier.",
                    2,
                );
            }
        } else if !positional_only && arg == "--study" && study.is_none() {
            i += 1;
            study = args
                .get(i)
                .and_then(|x| x.to_str())
                .filter(|x| !x.is_empty());
            if study.is_none() {
                return diagnostic("CLI_STUDY", "cli", "--study requires a name.", 2);
            }
        } else if !positional_only && arg.to_string_lossy().starts_with('-') {
            return diagnostic("CLI_OPTION", "cli", "Unknown or repeated run option.", 2);
        } else if source.replace(arg).is_some() {
            return diagnostic(
                "CLI_SOURCE",
                "cli",
                "Exactly one source file is required.",
                2,
            );
        }
        i += 1;
    }
    let Some(source) = source else {
        return diagnostic(
            "CLI_SOURCE",
            "cli",
            "Exactly one source file is required.",
            2,
        );
    };
    let configured_root;
    let configured_occurrence;
    let (root, occurrence) = match (root, occurrence) {
        (Some(root), Some(occurrence)) => (root, occurrence),
        (None, None) if mode == RunMode::Ordinary => {
            configured_root = env::var_os("SIMLANG_RUN_ROOT");
            configured_occurrence = env::var("SIMLANG_RUN_OCCURRENCE").ok();
            match (
                configured_root.as_ref().filter(|value| !value.is_empty()),
                configured_occurrence
                    .as_deref()
                    .filter(|value| !value.is_empty()),
            ) {
                (Some(root), Some(occurrence)) => (root, occurrence),
                _ => {
                    return diagnostic(
                        "NATIVE_EXECUTION_UNAVAILABLE",
                        "configuration",
                        "Supply --root NEW_ROOT and --occurrence ID, or set both SIMLANG_RUN_ROOT and SIMLANG_RUN_OCCURRENCE.",
                        4,
                    );
                }
            }
        }
        _ => {
            return diagnostic(
                "CLI_FRESH_SCOPE",
                "cli",
                "Supply both --root NEW_ROOT and --occurrence ID together.",
                2,
            );
        }
    };
    if mode == RunMode::Recover {
        return recover(Path::new(source), Path::new(root), study, occurrence);
    }

    if !native_serial_platform() {
        return diagnostic(
            "CLI_FRESH_PLATFORM",
            "capability",
            "Fresh serial execution requires qualified Linux x86_64.",
            4,
        );
    }

    let canonical_source;
    let source = if mode == RunMode::Fresh {
        Path::new(source)
    } else {
        canonical_source = match std::fs::canonicalize(source) {
            Ok(path) => path,
            Err(error) => return diagnostic("SOURCE_IO", "source", &error.to_string(), 5),
        };
        &canonical_source
    };
    let Some(locator) = source.to_str() else {
        return diagnostic(
            "SOURCE_LOCATOR_UTF8",
            "source",
            "Source path must be UTF-8.",
            3,
        );
    };
    let bytes = match read_source(source) {
        Ok(bytes) => bytes,
        Err(exit) => return exit,
    };
    let document = match simlang_engine::source::check_and_plan(&bytes, locator, study) {
        Ok(document) => document,
        Err(error) => {
            return emit(
                &error.to_json(),
                true,
                if error.stage == "capability" { 4 } else { 3 },
            );
        }
    };
    let prepared = match simlang_engine::evaluation::prepare(
        &document,
        simlang_engine::occurrence::OccurrenceOptions::new(occurrence),
    ) {
        Ok(prepared) => prepared,
        Err(error) => return emit(&error.to_json(), true, 3),
    };
    let root = Path::new(root);
    let Some(parent) = root.parent() else {
        return diagnostic(
            "CLI_ROOT",
            "configuration",
            "An absolute new child of an existing canonical directory is required.",
            2,
        );
    };
    let canonical_parent = match parent.canonicalize() {
        Ok(path) => path,
        Err(error) => return diagnostic("CLI_ROOT_IO", "storage", &error.to_string(), 5),
    };
    if !root.is_absolute()
        || root
            .file_name()
            .is_none_or(|name| root.as_os_str() != canonical_parent.join(name).as_os_str())
    {
        return diagnostic(
            "CLI_ROOT",
            "configuration",
            "Use the exact absolute filesystem path for the new root.",
            2,
        );
    }
    let mut builder = std::fs::DirBuilder::new();
    #[cfg(unix)]
    {
        use std::os::unix::fs::DirBuilderExt;
        builder.mode(0o700);
    }
    if let Err(error) = builder.create(root) {
        return diagnostic(
            "CLI_ROOT_IO",
            "storage",
            &format!("New root could not be created exclusively: {error}"),
            5,
        );
    }
    // An error leaves all partial evidence intact. Never overwrite a root.
    let execution = match prepared.create_under_root(root) {
        Ok(execution) => execution,
        Err(error) => return emit(&error.to_json(), true, 5),
    };
    finish_run(execution)
}

fn recover(source: &Path, root: &Path, study: Option<&str>, occurrence: &str) -> ExitCode {
    if !native_serial_platform() {
        return diagnostic(
            "RECOVERY_PLATFORM",
            "capability",
            "Recovery requires qualified Linux x86_64.",
            4,
        );
    }
    if !source.is_absolute() || !root.is_absolute() {
        return diagnostic(
            "CLI_RECOVERY_PATH",
            "configuration",
            "Supply the original canonical absolute source and root paths.",
            2,
        );
    }
    match simlang_engine::evaluation::recover_original(
        source,
        root,
        study,
        simlang_engine::occurrence::OccurrenceOptions::new(occurrence),
    ) {
        Ok(execution) => finish_run(execution),
        Err(error) => {
            let exit = match error.code {
                "RECOVERY_PLATFORM" | "RECOVERY_BUILD" | "RECOVERY_STORE_PROFILE" => 4,
                "RECOVERY_SOURCE" => 3,
                "OCCURRENCE_STORE_IO" => 5,
                _ => 6,
            };
            emit(&error.to_json(), true, exit)
        }
    }
}

fn finish_run(mut execution: simlang_engine::evaluation::EvaluationStudy) -> ExitCode {
    let work: Result<String, String> = (|| {
        if execution.producer().reconciliation_json().is_none() {
            let mut producer = execution.producer_mut().map_err(|e| e.to_json())?;
            loop {
                if let Some(unit) = producer.pending_unit_reconciliation() {
                    producer.reconcile_unit(unit).map_err(|e| e.to_json())?;
                }
                let Some(request) = producer.next_request().map_err(|e| e.to_json())? else {
                    break;
                };
                producer.step(&request).map_err(|e| e.to_json())?;
            }
            producer.reconcile().map_err(|e| e.to_json())?;
        }
        loop {
            if let Some(unit) = execution.pending_unit_closure() {
                execution.close_unit(unit).map_err(|e| e.to_json())?;
            }
            let Some(request) = execution.next_request().map_err(|e| e.to_json())? else {
                break;
            };
            execution.evaluate(&request).map_err(|e| e.to_json())?;
        }
        if execution.completed_evaluations() != execution.evaluation_task_count()
            || execution.completed_units() != execution.producer().completed_units()
        {
            return Err(r#"{"schema":"SimLangNativeDiagnostic/v0.1","status":"Incomplete","stage":"execution","code":"CLI_INCOMPLETE_EXECUTION","message":"The complete original roster and unit closures are required."}"#.to_owned());
        }
        let snapshot = execution.seal().map_err(|e| e.to_json())?;
        let report = execution.report(&snapshot).map_err(|e| e.to_json())?;
        execution.verify_report(&report).map_err(|e| e.to_json())?;
        Ok(report.to_json())
    })();
    match work {
        Ok(report) => emit(&report, false, 0),
        Err(diagnostic) => emit(&diagnostic, true, 5),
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
        "run" => run(&args[1..]),
        _ => diagnostic(
            "CLI_COMMAND",
            "cli",
            "Unknown command or arguments. Use --help.",
            2,
        ),
    }
}
