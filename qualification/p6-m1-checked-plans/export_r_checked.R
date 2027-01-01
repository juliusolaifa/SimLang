# Independent oracle: unchanged frozen R static elaboration, never execution.
script <- sub("^--file=", "", commandArgs()[startsWith(commandArgs(), "--file=")])
if (length(script) != 1L) stop("Script filename unavailable", call. = FALSE)
directory <- dirname(normalizePath(script))
source(file.path(directory, "..", "p6-m1-native-entry", "reference_common.R"))
source(file.path(directory, "oracle_common.R"))
opts <- reference_options()
root <- opts[["--repo-root"]]
reference <- checked_reference_open(root)
f <- reference$functions
profile <- f$sl_installed_profile()

exact_decimal <- function(value) {
    if (is.null(value)) return(NULL)
    if (identical(value$kind, "boolean")) return(value$value)
    x <- value$exact
    if (is.null(x) || !all(c("sign", "digits", "exponent") %in% names(x)))
        stop("Unrepresented exact oracle premise", call. = FALSE)
    paste0(if (x$sign < 0L) "-" else "", x$digits, "e", x$exponent)
}
type_projection <- function(type) {
    if (identical(type$kind, "set"))
        return(list(kind = "set", domain = type$domain,
                    shape = list(), element = type_projection(type$element)))
    shape <- if (length(type$dimensions)) lapply(type$dimensions, function(d) {
        if (!identical(d$status, "satisfied") || is.null(d$value))
            stop("Unresolved oracle shape", call. = FALSE)
        d$value
    }) else list()
    list(kind = type$kind, domain = type$domain, shape = shape)
}

project <- function(candidate, study) {
    reg <- candidate$ir$rho
    aliases <- candidate$source_custody$syntax_index$authoring_aliases
    by_key <- setNames(lapply(aliases, `[[`, "name"),
                       vapply(aliases, function(a) f$sl_key_token(a$key), character(1)))
    name <- function(key) {
        label <- by_key[[f$sl_key_token(key)]]
        if (is.null(label)) stop("No source label for checked key", call. = FALSE)
        label
    }
    payload <- function(key) f$sl_reg_get(reg, key)$payload
    design <- payload(candidate$ir$B$D[[1L]])
    replication <- payload(candidate$ir$B$R[[1L]])
    generator <- payload(candidate$ir$B$G[[1L]])
    sampler <- f$sl_rc2_sampler_profiles()$Normal
    factors <- lapply(names(design$types), function(n)
        list(name = n, type = type_projection(design$types[[n]]),
             public = n %in% unlist(design$public_requested, use.names = FALSE)))
    targets <- lapply(candidate$ir$B$T, function(key) {
        target <- payload(key)
        list(name = name(key), type = type_projection(target$carrier),
             definition = target$definition, scope = target$scope_kind)
    })
    methods <- function(methods) unname(lapply(methods, function(method) {
        inputs <- lapply(names(method$inputs), function(n) {
            input <- method$inputs[[n]]
            list(name = n, source_form = input$actual$source$form,
                 source_name = input$actual$source$name,
                 expected = type_projection(input$expected),
                 actual = type_projection(input$actual$type),
                 status = input$status, value = exact_decimal(input$actual$value),
                 realized = isTRUE(input$realized_observation))
        })
        target_slots <- lapply(names(method$targets), function(n) {
            target <- method$targets[[n]]
            list(name = n, target = name(target$key), type = type_projection(target$carrier))
        })
        ports <- lapply(names(method$ports), function(n) {
            port <- method$ports[[n]]
            if (is.null(port$role)) stop("Unresolved oracle scientific role", call. = FALSE)
            list(name = n, role = port$role$role, target = name(port$target),
                 type = type_projection(port$role$carrier), status = port$status,
                 admitted = isTRUE(port$admitted), value_available = !is.null(port$value),
                 registered_confidence_metadata = !is.null(port$confidence),
                 confidence_basis = if (is.null(port$confidence)) NULL else port$confidence$basis)
        })
        list(name = name(method$owner), definition = name(method$definition),
             inputs = inputs, targets = target_slots, ports = ports,
             runnable = isTRUE(method$runnable),
             authorization_granted = isTRUE(method$authorization_granted))
    }))
    rows <- lapply(names(candidate$scenarios), function(id) {
        scenario <- candidate$scenarios[[id]]
        assignment <- design$assignments[[id]]
        observed <- lapply(names(scenario$observed), function(n) {
            item <- scenario$observed[[n]]
            list(name = n, type = type_projection(item$type), status = item$status)
        })
        counts <- vapply(observed, function(x) {
            if (length(x$type$shape) != 1L || x$type$domain != "Real")
                stop("Oracle projection requires scalar Normal vectors", call. = FALSE)
            x$type$shape[[1L]]
        }, integer(1))
        list(factors = lapply(assignment, exact_decimal), observed = observed,
             methods = methods(scenario$methods),
             primitive_words_per_unit = sum(counts) * sampler$bound_per_sample)
    })
    evaluations <- lapply(candidate$ir$B$E, function(key) {
        evaluation <- payload(key)
        list(name = name(key), operation = evaluation$template$operation,
             producer = name(evaluation$producer), output = evaluation$output,
             target = name(evaluation$target), uncertainty = evaluation$template$uncertainty,
             value_available = !is.null(evaluation$value))
    })
    list(study = study, factors = factors, targets = targets, scenarios = rows,
         observed_names = generator$observation_names, evaluations = evaluations,
         replication = list(policy = replication$policy, seed = replication$seed,
             replicates = replication$replicates, scope = replication$scope,
             realized = replication$realization != "pending"),
         planned_units = length(rows) * replication$replicates,
         primitive_words_bound = sum(vapply(rows, `[[`, numeric(1), "primitive_words_per_unit")) * replication$replicates,
         primitive_bound_basis = sampler$algorithm,
         scientific_admission = isTRUE(candidate$scientific_admission),
         dispatch_authorized = isTRUE(candidate$dispatch_authorized),
         runnable = isTRUE(candidate$runnable))
}

sample <- rawToChar(reference_read(file.path(root, "native", "examples", "SampleMeanDemo.sl")))
normal <- rawToChar(reference_read(file.path(root, "SimLang", "inst", "examples", "m1", "NormalLocationAndVariance.siml")))
cases <- list()
add <- function(id, source, study = "SampleMeanDemo", route = "common_probability", expected = TRUE) {
    cases[[length(cases) + 1L]] <<- list(id = id, source = source, study = study,
                                      route = route, expected = expected)
}
change <- function(source, before, after) {
    if (!grepl(before, source, fixed = TRUE)) stop("Missing case mutation anchor", call. = FALSE)
    gsub(before, after, source, fixed = TRUE)
}
add("sample_mean", sample)
add("normal_location_variance", normal, "NormalLocationAndVariance", "registered_m1")
add("renamed_sample_method", change(sample, "SampleMean {", "ArbitraryAverage {") |>
    change("= SampleMean(", "= ArbitraryAverage("))
add("renamed_normal_methods", change(normal, "NormalMeanEstimator", "GenericLocation") |>
    change("NormalVarianceEstimator", "GenericDispersion"), "NormalLocationAndVariance", "registered_m1")
add("renamed_sample_local", change(sample, "m = mean(X)", "center = mean(X)") |>
    change("Estimate(T) = m", "Estimate(T) = center"))
add("unknown_method", change(sample, "= SampleMean(", "= AbsentEstimator("), expected = FALSE)
add("unknown_local", change(sample, "m = mean(X)", "m = mean(unknown)"), expected = FALSE)
add("unknown_target", change(sample, "T = targets.location", "T = targets.absent"), expected = FALSE)
add("target_used_as_value", change(sample, "m = mean(X)", "m = mean(X) + T"), expected = FALSE)
add("private_context", change(sample, "        public(n)\n", ""), expected = FALSE)
add("unknown_observation", change(sample, "X = observed.X", "X = observed.absent"), expected = FALSE)
add("shape_mismatch", change(sample, "input X : ℝ(n)", "input X : ℝ(n + 1)"), expected = FALSE)
add("nonpositive_count", change(sample, "n : ℕ₊ = 4", "n : ℕ₊ = 0"), expected = FALSE)
add("nonpositive_variance", change(sample, "v : ℝ₊ = 1", "v : ℝ₊ = 0"), expected = FALSE)
add("coverage_of_estimate", change(normal, "coverage(Location.interval95", "coverage(Location.estimate"),
    "NormalLocationAndVariance", "registered_m1", expected = FALSE)

seed_before <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", globalenv()) else NULL
results <- lapply(cases, function(case) {
    bytes <- charToRaw(enc2utf8(case$source))
    result <- tryCatch({
        candidate <- if (case$route == "registered_m1")
            f$sl_c16a_elaborate(bytes, profile, "qualification-native-m1", "freeze-0.0.0.9214", case$study, m1 = TRUE)
        else f$sl_rc2_static_local(bytes, profile, "qualification-native-m1", "freeze-0.0.0.9214", case$study)
        list(ok = TRUE, schema = candidate$schema, projection = project(candidate, case$study))
    }, error = function(error) {
        if (!any(startsWith(class(error), "simlang_")) || is.null(error$code)) stop(error)
        list(ok = FALSE, code = error$code, message = conditionMessage(error), condition_class = class(error)[[1L]])
    })
    if (!identical(result$ok, case$expected))
        stop("Frozen oracle control has unexpected outcome: ", case$id, " (", result$code, ")", call. = FALSE)
    cat("Frozen static oracle:", case$id, if (result$ok) "PASS" else paste("REFUSAL", result$code), "\n")
    list(id = case$id, study = case$study, route = case$route,
         source_hex = reference_hex(bytes), source_sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE),
         expected_success = case$expected, reference = result)
})
seed_after <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", globalenv()) else NULL
stopifnot(identical(seed_before, seed_after), length(reference$counts$calls) == 0L)
reference_write(list(schema = "SimLang-P6-M1-frozen-checked-oracle-v1",
    reference = reference$metadata,
    scope = "static_source_contract_projection_only_no_historical_identity_equivalence",
    runtime_calls = reference$counts$calls, rng_state_unchanged = TRUE,
    rng_assignments = 0L, primitive_draws = 0L, scientific_units_executed = 0L,
    fits_executed = 0L, result_stores_created = 0L, cases = results), opts[["--output"]])
cat("Frozen static checked-plan oracle complete:", length(results), "controls\n")
