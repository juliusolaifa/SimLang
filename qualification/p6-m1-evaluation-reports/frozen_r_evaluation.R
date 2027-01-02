#!/usr/bin/env Rscript
# Frozen numeric reduction component oracle.  No source execution, sampling,
# procedure invocation, stream allocation, admission, report or store is run.
script <- sub("^--file=", "", commandArgs()[startsWith(commandArgs(), "--file=")])
if (length(script) != 1L) stop("Script filename unavailable", call. = FALSE)
directory <- dirname(normalizePath(script))
source(file.path(directory, "..", "p6-m1-native-entry", "reference_common.R"))
source(file.path(directory, "..", "p6-m1-checked-plans", "oracle_common.R"))
opts <- reference_options(c("--repo-root", "--output", "--cases"))
root <- opts[["--repo-root"]]
case_path <- opts[["--cases"]]
if (is.null(case_path)) stop("--cases is required", call. = FALSE)
reference <- checked_reference_open(root)
f <- reference$functions
forbidden_calls <- new.env(parent = emptyenv())
forbidden_calls$values <- list()
forbidden <- c("sl_m1_unit_local", "sl_rc2_unit_local", "sl_m1_admit_method_local",
    "sl_rc2_graph_plan_local", "sl_rc2_sample_local", "sl_rc2_generator_local",
    "sl_rc2_lifecycle_local", "sl_m1_execute", "sl_m1_report", "sl_m1_report_local",
    "sl_m1_run", "sl_execute", "sl_report", "sl_fit", "sl_5a_start", "sl_5a_register",
    "sl_5b_master", "sl_5b_jump", "sl_5b_step", "sl_5b_open", "sl_5b_draw", "sl_5b_draw_local",
    "set.seed", "RNGkind", "runif", "rnorm", "sample", "sample.int")
for (name in forbidden) {
    sentinel <- local({ operation <- name; function(...) {
        forbidden_calls$values[[length(forbidden_calls$values) + 1L]] <- operation
        stop("EVALUATION_ORACLE_FORBIDDEN_CALL: ", operation, call. = FALSE)
    }})
    assign(name, sentinel, envir = f)
}
seed_before <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
    get(".Random.seed", globalenv()) else NULL
hex <- function(value) reference_hex(writeBin(as.double(if (value == 0) 0 else value),
                                              raw(), size = 8L, endian = "big"))
unhex <- function(value) {
    if (!grepl("^[0-9a-f]{16}$", value)) stop("Noncanonical reduction bits", call. = FALSE)
    readBin(as.raw(strtoi(substring(value, seq(1, 15, 2), seq(2, 16, 2)), 16L)),
            "double", n = 1L, size = 8L, endian = "big")
}
split_bits <- function(value) if (!nzchar(value)) character() else strsplit(value, ",", fixed = TRUE)[[1L]]
decode <- function(value) {
    fields <- split_bits(value)
    vapply(fields, function(x) if (x == "NA") NA_real_ else unhex(x), double(1), USE.NAMES = FALSE)
}
cols <- c("id", "scope", "operation", "fixture", "study", "evaluation", "producer", "port",
    "role", "target", "source_sha256", "r_realization_sha256", "scenario_origin_id",
    "factors_json", "operand_bindings_json", "declared", "recorded", "values_bits", "lower_bits",
    "upper_bits", "truth_bits", "expected_status", "expected_reason", "purpose")
raw_cases <- reference_read(case_path)
cases <- read.delim(text = rawToChar(raw_cases), header = TRUE, sep = "\t", quote = "",
                    comment.char = "", colClasses = "character", check.names = FALSE,
                    na.strings = character(), stringsAsFactors = FALSE)
if (!identical(names(cases), cols) || nrow(cases) != 41L || anyDuplicated(cases$id) ||
    sum(cases$scope == "source_primary") != 8L ||
    sum(cases$scope == "reducer_component_control") != 33L)
    stop("Wrong preregistered case projection inventory", call. = FALSE)
if (length(unique(cases$r_realization_sha256[cases$scope == "source_primary"])) != 1L)
    stop("Primary rows must come from one original R realization", call. = FALSE)
call_counts <- list(scalar_reductions = 0L, coverage_reductions = 0L, membership_comparisons = 0L)
results <- lapply(seq_len(nrow(cases)), function(i) {
    row <- as.list(cases[i, , drop = FALSE])
    B <- as.integer(row$declared)
    recorded <- as.integer(row$recorded)
    if (is.na(B) || B < 1L || B > 16L || is.na(recorded) || recorded < 0L || recorded > B ||
        !row$operation %in% c("bias", "rmse", "coverage"))
        stop("Unsupported bounded reducer projection", call. = FALSE)
    truth <- unhex(row$truth_bits)
    if (!is.finite(truth)) stop("Finite represented reference required", call. = FALSE)
    if (row$operation == "coverage") {
        lower <- split_bits(row$lower_bits)
        upper <- split_bits(row$upper_bits)
        if (nzchar(row$values_bits) || length(lower) != B || length(upper) != B ||
            !identical(lower == "NA", upper == "NA"))
            stop("Aligned complete interval cohort required", call. = FALSE)
        values <- vapply(seq_len(B), function(j) {
            if (lower[[j]] == "NA") return(NA_real_)
            call_counts$membership_comparisons <<- call_counts$membership_comparisons + 1L
            as.double(f$sl_w1d3_membership(lower[[j]], upper[[j]], row$truth_bits))
        }, double(1), USE.NAMES = FALSE)
        call_counts$coverage_reductions <<- call_counts$coverage_reductions + 1L
        answer <- f$sl_c4_inferential_binary(values, B, recorded, "coverage")
        contributions <- lapply(values, function(x) if (is.na(x)) NULL else as.integer(x))
    } else {
        values <- decode(row$values_bits)
        if (length(values) != B || nzchar(row$lower_bits) || nzchar(row$upper_bits))
            stop("Aligned complete scalar cohort required", call. = FALSE)
        call_counts$scalar_reductions <<- call_counts$scalar_reductions + 1L
        answer <- f$sl_rc3_scalar_reduce_local(list(operation = row$operation), values, truth, B, recorded)
        contributions <- lapply(values, function(x) {
            if (is.na(x) || !is.finite(x) || !is.finite(x - truth)) return(NULL)
            list(error_bits = hex(x - truth), representation = if (row$operation == "rmse") "error_factor" else "error")
        })
    }
    if (!identical(answer$status, row$expected_status) ||
        !identical(if (is.null(answer$reason)) "" else answer$reason, row$expected_reason))
        stop("Preregistered frozen result disposition mismatch: ", row$id, call. = FALSE)
    list(id = row$id, scope = row$scope, operation = row$operation,
         input = row, declared = B, recorded = recorded, eligible = B,
         evaluable = as.integer(sum(!is.na(values))), status = answer$status,
         reason = answer$reason, denominator = answer$denominator,
         value_bits = if (is.null(answer$value)) NULL else hex(answer$value),
         contributions = contributions, uncertainty = "NotRequested", mcse = NULL,
         representation = "binary64_plugin_not_certified_exact",
         scope_claim = if (row$operation == "coverage") "represented_membership_not_nominal_calibration" else
             "frozen_numeric_reduction_component_only")
})
seed_after <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
    get(".Random.seed", globalenv()) else NULL
if (!identical(seed_before, seed_after) || length(forbidden_calls$values) || length(reference$counts$calls))
    stop("Reducer-only oracle crossed its registered boundary", call. = FALSE)
reference_write(list(schema = "SimLang-M1-FrozenEvaluationReference-v1",
    reference = reference$metadata,
    qualification_profile_sha256 = reference_sha256(file.path(directory, "qualification_profile.json")),
    evaluation_cases_sha256 = reference_sha256(case_path),
    r_realization_sha256 = unique(cases$r_realization_sha256[cases$scope == "source_primary"])[[1L]],
    primary_counts = list(cells = 8L, contributions = 32L, units = 12L, studies = 2L),
    component_control_cases = 33L, call_counts = call_counts,
    new_scientific_work = list(generator_invocations = 0L, primitive_words = 0L,
        method_invocations = 0L, unit_admissions = 0L, unit_closures = 0L,
        report_materializations = 0L, original_campaign_units = 0L),
    forbidden_calls = forbidden_calls$values, global_rng_unchanged = TRUE,
    lifecycle_custody_oracle_claimed = FALSE, results = results), opts[["--output"]])
