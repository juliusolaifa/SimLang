#!/usr/bin/env Rscript
# Independent, source-driven frozen R realization. No scientific admission,
# durable lifecycle, store, report, fitted model, or host/global RNG is invoked.
script <- sub("^--file=", "", commandArgs()[startsWith(commandArgs(), "--file=")])
if (length(script) != 1L) stop("Script filename unavailable", call. = FALSE)
directory <- dirname(normalizePath(script))
source(file.path(directory, "..", "p6-m1-native-entry", "reference_common.R"))
source(file.path(directory, "..", "p6-m1-checked-plans", "oracle_common.R"))
opts <- reference_options(c("--repo-root", "--output", "--cases"))
root <- opts[["--repo-root"]]
case_path <- opts[["--cases"]]
if (is.null(case_path)) case_path <- file.path(directory, "numeric_cases.tsv")
profile_path <- file.path(directory, "numerical_profile.json")
reference <- checked_reference_open(root)
f <- reference$functions
# Restore only the permitted deterministic allocation/primitive/RC2 graph
# entrypoints from the already hash-verified source modules. The original
# function bodies are unchanged. Replace prohibited whole-unit boundaries
# with refusal sentinels again before any source is elaborated.
for (module in c("randomization.R", "backend.R", "rc2-runtime.R"))
    sys.source(file.path(root, "SimLang", "R", module), envir = f, keep.source = FALSE)
counts <- new.env(parent = emptyenv())
counts$primitive_words <- 0L
counts$forbidden_calls <- list()
counts$method_calls <- 0L
counts$role_candidates <- 0L
forbidden <- c("sl_m1_unit_local", "sl_rc2_unit_local", "sl_m1_admit_method_local",
    "sl_m1_execute", "sl_m1_report", "sl_execute", "sl_report", "sl_fit",
    "sl_rc2_lifecycle_local", "sl_rc2_fit_from_state_local", "sl_m1_run",
    "set.seed", "RNGkind", "runif", "rnorm", "sample", "sample.int")
for (name in forbidden) {
    sentinel <- local({ operation <- name; function(...) {
        counts$forbidden_calls[[length(counts$forbidden_calls) + 1L]] <- operation
        stop("REALIZATION_ORACLE_FORBIDDEN_CALL: ", operation, call. = FALSE)
    }})
    assign(name, sentinel, envir = f)
}
frozen_step <- f$sl_5b_step
f$sl_5b_step <- function(state) {
    counts$primitive_words <- counts$primitive_words + 1L
    if (counts$primitive_words > 128L)
        stop("Primary frozen R primitive budget exceeded", call. = FALSE)
    frozen_step(state)
}
profile <- f$sl_installed_profile()
seed_before <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
    get(".Random.seed", globalenv()) else NULL
hex <- function(value) reference_hex(writeBin(as.double(value), raw(), size = 8L, endian = "big"))
unhex <- function(value) {
    if (!grepl("^[0-9a-f]{16}$", value)) stop("Noncanonical numeric probe bits", call. = FALSE)
    readBin(as.raw(strtoi(substring(value, seq(1, 15, 2), seq(2, 16, 2)), 16L)),
            "double", n = 1L, size = 8L, endian = "big")
}
exact_decimal <- function(value) {
    x <- value$exact
    if (is.null(x) || !all(c("sign", "digits", "exponent") %in% names(x)))
        stop("Missing exact source premise", call. = FALSE)
    paste0(if (x$sign < 0L) "-" else "", x$digits, "e", x$exponent)
}
value_projection <- function(result) {
    if (!identical(result$status, "Available")) return(NULL)
    outcome <- result$outcome
    if (identical(outcome$payload$kind, "closed_interval"))
        return(list(kind = "interval", lower_bits = outcome$payload$lower_bits,
                    upper_bits = outcome$payload$upper_bits))
    if (length(outcome$payload$items) != 1L ||
        !identical(outcome$payload$items[[1L]]$kind, "binary64"))
        stop("Unexpected raw role candidate carrier", call. = FALSE)
    list(kind = "scalar", bits = outcome$payload$items[[1L]]$bits)
}

fixture <- function(id, path, study, route) {
    source_bytes <- reference_read(path)
    namespace <- "qualification-native-m1"
    revision <- "freeze-0.0.0.9214"
    context <- if (route == "common_probability")
        f$sl_rc2_graph_plan_local(source_bytes, namespace, revision, study)
    else f$sl_m1_context_local(source_bytes, namespace, revision, study)
    h <- context$plan$identity
    aliases <- context$verified$source_custody$syntax_index$authoring_aliases
    labels <- setNames(lapply(aliases, `[[`, "name"),
        vapply(aliases, function(a) f$sl_key_token(a$key), character(1)))
    label <- function(key) {
        answer <- labels[[f$sl_key_token(key)]]
        if (is.null(answer)) stop("Missing frozen source alias", call. = FALSE)
        answer
    }
    design <- f$sl_reg_get(context$verified$ir$rho, context$verified$ir$B$D[[1L]])$payload
    units <- lapply(seq_len(h$declared_units), function(position) {
        slot <- as.integer(position - 1L)
        task <- f$sl_m1_task_local(context$plan, slot)
        if (route == "common_probability") {
            observation <- f$sl_rc2_generator_local(context, task)
            if (!identical(observation$record$status, "Available"))
                stop("Primary fixture observation was withheld", call. = FALSE)
            sample <- observation$record$records$X$sample
            outcome <- observation$record$observed$X$outcome
            bits <- lapply(outcome$payload$items, `[[`, "bits")
            observed_id <- observation$sha256
            request <- task$streams$X$record$request
            sample_status <- "Available"
            sample_code <- NULL
        } else {
            observation <- f$sl_m1_observe_local(context, slot)
            f$sl_m1_observation_check_local(context, slot, observation, replay = FALSE)
            sample <- observation$sample
            if (!identical(sample$status, "Available"))
                stop("Primary fixture observation was withheld", call. = FALSE)
            bits <- lapply(sample$payload$items, `[[`, "bits")
            observed_id <- observation$receipt_sha256
            request <- task$request
            sample_status <- sample$status
            sample_code <- sample$code
        }
        methods <- lapply(h$methods, function(key) {
            method <- context$verified$scenarios[[task$unit$scenario]]$methods[[f$sl_key_token(key)]]
            if (route == "common_probability") {
                session <- f$sl_rc2_method_session_local(context, task, key, method, observation, list())
                result <- f$sl_m1_realize_method_local(context, task, key, NULL,
                    observed_id, rounded = TRUE, session = session)
            } else {
                x <- unname(vapply(bits, unhex, numeric(1)))
                result <- f$sl_m1_realize_method_local(context, task, key, x,
                    observed_id, rounded = TRUE)
            }
            counts$method_calls <- counts$method_calls + 1L
            ports <- lapply(names(result$outputs), function(name) {
                receipt <- result$outputs[[name]]
                checked <- method$ports[[name]]
                row <- receipt$record
                if (!identical(row$observation_sha256, observed_id))
                    stop("Frozen method changed observation identity", call. = FALSE)
                association <- checked$standard_error
                counts$role_candidates <- counts$role_candidates + 1L
                list(name = name, producer = label(row$port$producer),
                    role = row$role$role, target = label(checked$target),
                    standard_error_for = if (is.null(association)) NULL else
                        list(producer = label(association$producer), output = association$output),
                    status = row$status, code = row$result$outcome$code,
                    value = value_projection(row$result),
                    observation_identity = row$observation_sha256,
                    origin_receipt_sha256 = receipt$sha256)
            })
            list(name = label(key), definition = label(method$definition),
                observation_identity = observed_id, outputs = ports)
        })
        list(scenario_origin_id = task$unit$scenario,
            factors = lapply(design$assignments[[task$unit$scenario]], exact_decimal),
            replicate = task$unit$replicate, slot = slot,
            assignment = c(request$address, list(token = f$sl_5a_token(request$address),
                contract = request$contract, budget = request$budget, slot = slot)),
            primitive = list(seed = h$config$seed, start = as.list(sample$start$state),
                end = as.list(sample$cursor$state), numerators = as.list(sample$numerators),
                uniform_bits = lapply(sample$numerators, function(z) hex(z * f$sl_5b_norm)),
                steps = sample$primitive_steps, offset_start = sample$start$used,
                offset_end = sample$cursor$used),
            observation = list(identity = observed_id, name = "X", status = sample_status,
                code = sample_code, value_bits = bits), methods = methods)
    })
    list(id = id, study = study, route = route, source_sha256 = reference_sha256(path),
        origin_plan_id = context$plan$plan_id, origin_ir_sha256 = h$ir_sha256,
        units = units, scientific_admissions = 0L, scientific_commits = 0L)
}

fixtures <- list(
    fixture("sample_mean", file.path(root, "native", "examples", "SampleMeanDemo.sl"),
        "SampleMeanDemo", "common_probability"),
    fixture("normal_location_variance", file.path(root, "native", "examples", "NormalLocationAndVariance.sl"),
        "NormalLocationAndVariance", "registered_m1"))

# Preserve the completed bounded primary computation even if a later numerical
# control fails. This partial file is never accepted as a complete comparator.
reference_write(list(schema = "SimLang-P6-M1-FrozenSerialPrimaryPartial-v1",
    numerical_profile_sha256 = reference_sha256(profile_path),
    numeric_cases_sha256 = reference_sha256(case_path), fixtures = fixtures,
    primitive_words = counts$primitive_words, method_invocations = counts$method_calls,
    raw_role_candidates = counts$role_candidates), paste0(opts[["--output"]], ".primary-partial.json"))

cases <- read.delim(case_path, sep = "\t", quote = "", comment.char = "", colClasses = "character",
    check.names = FALSE, stringsAsFactors = FALSE, na.strings = NULL)
if (!identical(names(cases), c("id", "operation", "args_bits", "rounded", "expectation", "code", "purpose")) ||
    nrow(cases) > 350L || anyDuplicated(cases$id)) stop("Numeric case schema/resource mismatch", call. = FALSE)
numeric <- lapply(seq_len(nrow(cases)), function(i) {
    row <- cases[i, , drop = FALSE]
    raw_bits <- if (!nzchar(row$args_bits)) character() else strsplit(row$args_bits, ",", fixed = TRUE)[[1L]]
    x <- unname(vapply(raw_bits, unhex, numeric(1)))
    # Native-only envelope/input controls are explicit policy comparisons;
    # they do not relabel R's broader mathematical implementation as refused.
    policy_refusal <- nzchar(row$code) && row$code %in% c("NUMERIC_INPUT", "MEAN_INPUT",
        "SD_INPUT", "REDUCTION_RESOURCE", "NORMAL_INPUT", "QUANTILE_INPUT",
        "RC2_LAW_NUMERICAL_SCOPE", "QUANTILE_NUMERICAL_SCOPE")
    default_R_result <- NULL
    comparator <- list(kind = "unchanged_frozen_operation")
    result <- if (policy_refusal) list(status = "ProfileRefusal", code = row$code, bits = NULL) else {
        z <- if (row$operation == "mean") {
            total <- f$sl_c2_reduce("sum", as.list(x), rep(TRUE, length(x)))
            if (!is.null(total$code)) total else
                f$sl_c4_primitive("binary", "/", list(total$value, as.double(length(x))), c(total$exact, TRUE))
        } else if (row$operation == "sd") {
            out <- f$sl_w1c_sd_kernel(x)
            if (is.null(out$code) && row$rounded == "true" && out$value == 0)
                out <- list(code = "UNRESOLVED_ZERO_SD")
            out
        } else if (row$operation == "normal") f$sl_5c_normal(x[[1L]], x[[2L]], x[[3L]], x[[4L]])
        else if (row$operation == "student-t") {
            df <- x[[1L]]; probability <- x[[2L]]
            original <- stats::qt(probability, df = df)
            default_R_result <- list(status = "Available", code = NULL, bits = hex(original))
            upper <- probability > 0.5
            tail <- if (upper) 1 - probability else probability
            value <- stats::qt(tail, df = df)
            if (upper) value <- -value
            comparator <- list(kind = "frozen_R_direct_small_tail_exact_symmetry",
                target = "StudentT quantile at exact supplied binary64 df and probability",
                input_df_bits = hex(df), input_probability_bits = hex(probability),
                evaluated_probability_bits = hex(tail), output_sign = if (upper) -1L else 1L,
                exact_input_transformation = if (upper) "one_minus_probability_exact_by_binary64_Sterbenz" else "identity",
                default_R_retained_separately = TRUE)
            list(value = value)
        }
        else stop("Unknown numeric probe", call. = FALSE)
        if (!is.null(z$code)) list(status = "Unavailable", code = z$code, bits = NULL)
        else {
            if (!is.finite(z$value)) stop("Nonfinite available R comparator", call. = FALSE)
            list(status = "Available", code = NULL, bits = hex(z$value))
        }
    }
    expected <- if (row$expectation == "available") "Available" else
        if (policy_refusal) "ProfileRefusal" else "Unavailable"
    if (result$status != expected || (row$expectation != "available" && result$code != row$code))
        stop("Preregistered frozen numeric status differs: ", row$id, call. = FALSE)
    list(id = row$id, operation = row$operation, inputs = as.list(raw_bits),
        rounded = row$rounded == "true", comparator = comparator,
        default_R_result = default_R_result, result = result)
})
seed_after <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
    get(".Random.seed", globalenv()) else NULL
if (!identical(seed_before, seed_after) || length(counts$forbidden_calls) ||
    counts$primitive_words != 128L || counts$method_calls != 20L || counts$role_candidates != 44L)
    stop("Frozen oracle accounting or forbidden-effect mismatch", call. = FALSE)
reference$metadata$permitted_source_modules_restored <-
    list("randomization.R", "backend.R", "rc2-runtime.R")
reference$metadata$initial_static_refusal_sentinels <- reference$metadata$refusal_sentinels
reference$metadata$refusal_sentinels <- as.list(forbidden)
reference$metadata$instrumentation <- "delegating primitive counter; forbidden whole-unit/admission/global-RNG sentinels"
result <- list(schema = "SimLang-P6-M1-FrozenSerialRealization-v1",
    reference = reference$metadata,
    numerical_profile_sha256 = reference_sha256(profile_path),
    numeric_cases_sha256 = reference_sha256(case_path),
    primary_fixture_counts = list(units = 12L, normal_scalars = 64L,
        primitive_words = counts$primitive_words, method_invocations = counts$method_calls,
        raw_role_candidates = counts$role_candidates, scientific_admissions = 0L, scientific_commits = 0L),
    forbidden_calls = counts$forbidden_calls, global_rng_unchanged = TRUE,
    fixtures = fixtures, numeric = numeric)
reference_write(result, opts[["--output"]])
cat(sprintf("PASS frozen R realization export: 12 qualification units, 64 Normal scalars, %d words, %d raw role candidates; %d numeric controls; zero scientific admissions/commits\n",
    counts$primitive_words, counts$role_candidates, nrow(cases)))
