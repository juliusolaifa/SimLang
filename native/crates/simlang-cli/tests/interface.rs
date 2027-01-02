use std::fs;
use std::path::PathBuf;
use std::process::{Command, Output};
use std::sync::atomic::{AtomicUsize, Ordering};

static NEXT: AtomicUsize = AtomicUsize::new(0);

struct Directory(PathBuf);

impl Directory {
    fn new() -> Self {
        let path = std::env::temp_dir().join(format!(
            "simlang-cli-test-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::SeqCst)
        ));
        fs::create_dir(&path).expect("fresh test directory");
        Self(path)
    }

    fn run(&self, args: &[&str]) -> Output {
        Command::new(env!("CARGO_BIN_EXE_simlang"))
            .args(args)
            .current_dir(&self.0)
            .env_clear()
            .env("PATH", "/simlang-no-host-runtimes")
            .output()
            .expect("standalone CLI starts")
    }

    fn names(&self) -> Vec<String> {
        let mut names: Vec<_> = fs::read_dir(&self.0)
            .expect("list test directory")
            .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        names.sort();
        names
    }
}

impl Drop for Directory {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn text(bytes: &[u8]) -> &str {
    std::str::from_utf8(bytes).expect("UTF-8 CLI response")
}

#[test]
fn standalone_discovery_keeps_execution_unavailable() {
    let dir = Directory::new();
    let out = dir.run(&["capabilities"]);
    assert!(out.status.success());
    assert!(out.stderr.is_empty());
    assert!(text(&out.stdout).contains("\"scientific_execution\":false"));
    assert!(text(&out.stdout).contains("\"dispatch_authorized\":false"));
    assert!(text(&out.stdout).contains("\"numerical_candidate_library\":true"));
    assert!(text(&out.stdout).contains("\"occurrence_begin_library\":true"));
    assert!(text(&out.stdout).contains("\"governed_generator_invocation_library\":true"));
    assert!(text(&out.stdout).contains("\"generator_commitment_library\":true"));
    assert!(text(&out.stdout).contains("\"governed_consumer_library\":true"));
    assert!(text(&out.stdout).contains("\"serial_study_library\":true"));
    assert!(text(&out.stdout).contains("\"qualification_driver_only\":true"));
    assert!(text(&out.stdout).contains("\"unicode_profile\":\"15.1.0\""));
    assert!(dir.run(&["--help"]).status.success());
    let version = dir.run(&["--version"]);
    assert!(version.status.success());
    assert!(text(&version.stdout).contains(simlang_engine::VERSION));
    assert!(dir.names().is_empty());
}

#[test]
fn check_is_explicit_and_read_only() {
    let dir = Directory::new();
    let source = include_bytes!("../../../examples/SampleMeanDemo.sl");
    fs::write(dir.0.join("study.sl"), source).unwrap();
    fs::write(dir.0.join("existing-evidence"), b"preserve me").unwrap();
    let before = dir.names();
    let out = dir.run(&["check", "--syntax-only", "study.sl"]);
    assert!(out.status.success(), "{}", text(&out.stderr));
    assert!(text(&out.stdout).contains("\"dispatch_authorized\":false"));
    assert_eq!(dir.names(), before);
    assert_eq!(fs::read(dir.0.join("study.sl")).unwrap(), source);
    assert_eq!(
        fs::read(dir.0.join("existing-evidence")).unwrap(),
        b"preserve me"
    );
    assert_eq!(dir.run(&["check", "study.sl"]).status.code(), Some(0));
    assert_eq!(
        dir.run(&["check", "--syntax-only", "--syntax-only", "study.sl"])
            .status
            .code(),
        Some(2)
    );
}

#[test]
fn run_refuses_before_reading_or_creating_stores() {
    let dir = Directory::new();
    fs::write(dir.0.join("sentinel"), b"existing evidence").unwrap();
    let out = dir.run(&["run", "does-not-exist.sl"]);
    assert_eq!(out.status.code(), Some(4));
    assert!(out.stdout.is_empty());
    assert!(text(&out.stderr).contains("NATIVE_EXECUTION_UNAVAILABLE"));
    assert!(text(&out.stderr).contains("\"scientific_work_started\":false"));
    assert_eq!(dir.names(), vec!["sentinel"]);
    assert_eq!(
        fs::read(dir.0.join("sentinel")).unwrap(),
        b"existing evidence"
    );
}

#[test]
fn invalid_and_bounded_inputs_have_stable_failure_classes() {
    let dir = Directory::new();
    fs::write(dir.0.join("bad.sl"), [0xff, 0x80]).unwrap();
    let invalid = dir.run(&["check", "--syntax-only", "bad.sl"]);
    assert_eq!(invalid.status.code(), Some(3));
    assert!(text(&invalid.stderr).contains("INVALID_UTF8"));
    fs::write(dir.0.join("large.sl"), vec![b' '; 1_048_577]).unwrap();
    let large = dir.run(&["check", "--syntax-only", "large.sl"]);
    assert_eq!(large.status.code(), Some(3));
    assert!(text(&large.stderr).contains("SOURCE_LIMIT"));
    assert_eq!(
        dir.run(&["check", "--syntax-only", "missing.sl"])
            .status
            .code(),
        Some(5)
    );
    let directory = dir.run(&["check", "--syntax-only", "."]);
    assert_eq!(directory.status.code(), Some(5));
    assert!(text(&directory.stderr).contains("SOURCE_FILE"));
    assert_eq!(dir.run(&["unknown"]).status.code(), Some(2));
    assert_eq!(dir.run(&[]).status.code(), Some(2));
}

#[test]
fn option_separator_supports_dash_prefixed_source_paths() {
    let dir = Directory::new();
    fs::write(
        dir.0.join("-study.sl"),
        include_bytes!("../../../examples/SampleMeanDemo.sl"),
    )
    .unwrap();
    let out = dir.run(&["check", "--syntax-only", "--", "-study.sl"]);
    assert!(out.status.success(), "{}", text(&out.stderr));
}

#[test]
fn scientific_checks_and_plans_preserve_stores_without_host_runtimes() {
    let dir = Directory::new();
    let source = include_bytes!("../../../examples/SampleMeanDemo.sl");
    fs::write(dir.0.join("study.sl"), source).unwrap();
    // The declared store's parent is a file. Static planning must not inspect or
    // create it; actual store compatibility belongs to the future runtime gate.
    fs::write(dir.0.join("results"), b"retained store sentinel").unwrap();
    let names = dir.names();
    for command in ["check", "plan"] {
        let out = dir.run(&[command, "study.sl"]);
        assert!(out.status.success(), "{}", text(&out.stderr));
        assert!(out.stderr.is_empty());
        assert!(text(&out.stdout).contains("\"scientific_typing\":true"));
        assert!(text(&out.stdout).contains("\"plan_verified\":true"));
        for flag in [
            "runtime_ready",
            "plan_ready",
            "scientific_admission",
            "dispatch_authorized",
        ] {
            assert!(text(&out.stdout).contains(&format!("\"{flag}\":false")));
        }
        assert_eq!(out.stdout, dir.run(&[command, "study.sl"]).stdout);
    }
    assert_eq!(dir.names(), names);
    assert_eq!(fs::read(dir.0.join("study.sl")).unwrap(), source);
    assert_eq!(
        fs::read(dir.0.join("results")).unwrap(),
        b"retained store sentinel"
    );
}

#[test]
fn explicit_study_selection_and_invalid_option_combinations_are_distinct() {
    let dir = Directory::new();
    fs::write(
        dir.0.join("study.sl"),
        include_bytes!("../../../examples/SampleMeanDemo.sl"),
    )
    .unwrap();
    let selected = dir.run(&["plan", "study.sl", "--study", "SampleMeanDemo"]);
    assert!(selected.status.success(), "{}", text(&selected.stderr));
    assert_eq!(
        dir.run(&["plan", "study.sl", "--study", "MissingStudy"])
            .status
            .code(),
        Some(3)
    );
    for args in [
        vec!["plan", "--syntax-only", "study.sl"],
        vec!["plan", "study.sl", "--study"],
        vec!["plan", "study.sl", "--study", "A", "--study", "B"],
        vec!["check", "--syntax-only", "--study", "A", "study.sl"],
    ] {
        assert_eq!(dir.run(&args).status.code(), Some(2));
    }
}
