# One native scientific plan. All dispatch uses the public serial lifecycle.
args <- commandArgs(TRUE)
stopifnot(length(args) == 4L)
phase <- args[[1L]]
out <- normalizePath(args[[2L]], mustWork = TRUE)
library(SimLang, lib.loc = normalizePath(args[[3L]], mustWork = TRUE))
f <- function(name) get(name, envir = asNamespace("SimLang"))
stopifnot(as.character(packageVersion("SimLang")) == "0.0.0.9207",
    as.character(getRversion()) == "4.5.2", R.version$platform == "x86_64-pc-linux-gnu",
    as.character(packageVersion("digest")) == "0.6.39")
manifest <- "7286a592f504d40da8b449b9938677a65c9f824c694f4c1f8045e202ceedb318"
source_hash <- "97af1f8428e79d7af5600f599041692c89fe49df72af61e484ccc97e62b57751"
plan_id <- "6df8087a59c1939d22efaf8c6b3aac90015168629d389bc953a50c338cf58656"
sha <- function(file) digest::digest(file = file, algo = "sha256", serialize = FALSE)
native <- sl_read(args[[4L]])
stopifnot(identical(sha(args[[4L]]), source_hash),
    identical(sha(system.file("provenance/integrated-source.sha256", package = "SimLang")), manifest))
plan <- readRDS(file.path(out, "original-A1-prospective-plan.rds"))
stopifnot(identical(plan$plan_id, plan_id), identical(f("sl_w1e4_hash")(plan$identity), plan_id))
h <- plan$identity
resources <- list(max_scenarios = 18, max_units = 180, max_streams = 180,
    max_elements_per_unit = 100, max_observations = 8400, max_elements = 8400,
    max_primitives = 16800, max_methods = 540, max_shared = 180, max_fits = 0,
    max_attempts = 1, reserve_units = 0)
store <- "results/a1-estimator-comparison"
label <- "a1-estimator-comparison"
public <- list(native, NULL, NULL, "a1r1-qualification", "r1", "common_probability", store, label)
ledger <- file.path(out, "ledger")
run <- function(action, ...) do.call(sl_execute, c(public,
    list(path = ledger, resources = resources, action = action, ...)))
report <- function() do.call(sl_report, c(public, list(path = ledger, resources = resources)))
seal <- function(directory, action, ...) do.call(sl_snapshot, c(public,
    list(seal_store = directory, resources = resources, action = action, ...)))
bind <- function() do.call(sl_bind_requests, c(public, list(resources = resources)))
log_row <- function(name, x) {
    path <- file.path(out, name)
    write.table(x, path, sep = "\t", quote = FALSE, row.names = FALSE,
        append = file.exists(path), col.names = !file.exists(path))
}
rss <- function(kind) {
    match <- grep(paste0("^", kind, ":"), readLines("/proc/self/status", warn = FALSE), value = TRUE)
    as.integer(sub(".*?([0-9]+) kB.*","\\1",match))
}
sizes <- function() {
    files <- list.files(ledger, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    n <- file.info(files)$size
    stopifnot(length(n) >= 1L, all(is.finite(n)))
    c(events = sum(grepl("^e-[0-9]{6}[.]rds$", basename(files))), ledger_bytes = sum(n),
        largest_ledger_file = max(n))
}
timed <- function(name, slots, expr) {
    cat(format(Sys.time(), tz = "UTC", usetz = TRUE), phase, name, slots, "\n")
    flush.console()
    timing <- system.time(result <- force(expr))
    log_row("measurements.tsv", data.frame(phase, stage = name, slots, elapsed_seconds = timing[["elapsed"]],
        user_seconds = timing[["user.self"]], system_seconds = timing[["sys.self"]],
        rss_kib = rss("VmRSS"), peak_rss_kib = rss("VmHWM"),
        events = if (dir.exists(ledger)) sizes()[["events"]] else 0,
        ledger_bytes = if (dir.exists(ledger)) sizes()[["ledger_bytes"]] else 0,
        largest_ledger_file = if (dir.exists(ledger)) sizes()[["largest_ledger_file"]] else 0))
    result
}
check_state <- function(x, recorded) {
    s <- x$state
    stopifnot(identical(s$header$plan_id, plan_id), s$header$max_attempts == 1L,
        x$declared == 180L, x$recorded == recorded, x$attempts == recorded,
        s$sequence == 2L * recorded, is.null(s$active), !length(s$orphans),
        identical(which(s$status == "Recorded"), seq_len(recorded)),
        all(s$status %in% c("Pending", "Recorded")), sizes()[["events"]] == s$sequence)
}
prefix_report_check <- function(x, recorded) {
    stopifnot(identical(x$identity$plan_id, plan_id), identical(x$identity$source_sha256, source_hash),
        length(x$rows) == 18L, length(x$identity$request$columns) == 24L)
    ids <- x$identity$request$columns
    is_uncertainty <- endsWith(ids, "MCSE")
    for (i in seq_along(x$rows)) {
        r <- x$rows[[i]]
        stopifnot(identical(r$scenario, h$scenario_order[[i]]), identical(names(r$cells), ids), r$declared == 10L)
        n <- r$status_counts[["Recorded"]]
        if (n != 10L) {
            stopifnot(all(vapply(r$cells, function(c) identical(c$status, "Withheld") && is.null(c$denominator), logical(1))))
            next
        }
        for (j in seq_along(r$cells)) {
            c <- r$cells[[j]]
            expected <- if (is_uncertainty[[j]]) "ModelBasedMCSEAvailable" else "Available"
            if (!identical(c$status, expected) || !identical(c$denominator, 10L))
                stop("A1_SCIENTIFIC_DISPOSITION at recorded prefix ", recorded, ", scenario ", i,
                    ", column ", ids[[j]], ": ", c$status, " / ", c$reason)
        }
    }
}
if (phase == "preflight") {
    stopifnot(!dir.exists(ledger), identical(h$software_manifest_sha256, manifest),
        identical(h$source_sha256, source_hash), h$declared_units == 180L,
        h$config$seed == 20260301L, h$config$capacity == 180L, h$declared_streams == 180L)
    ctx <- timed("reconstruct exact plan and allocation", "none",
        f("sl_rc2_lifecycle_local")(native, public[[4L]], public[[5L]], resources = resources)$context)
    stopifnot(identical(ctx$plan, plan),
        identical(unlist(h$resources$declared_work), c(observations = 8400, elements = 8400,
            primitives = 16800, methods = 540, shared = 180, fits = 0)),
        h$resources$roster$max_events == 360)
    tokens <- f("sl_5a_check")(h$allocation)
    stopifnot(length(tokens) == 180L, !anyDuplicated(tokens))
    saveRDS(list(plan_id = plan_id, source_sha256 = source_hash, package_manifest_sha256 = manifest,
        allocation_sha256 = f("sl_w1e4_hash")(h$allocation), address_tokens = tokens), file.path(out, "preflight-identities.rds"))
    witness <- setNames(lapply(h$scenario_order, function(sid) {
        scenario <- ctx$verified$scenarios[[sid]]
        models <- lapply(scenario$methods, function(m) {
            port <- m$ports$point$role$qualifiers$port
            model <- f("sl_rc3_affine_model_local")(ctx, sid, port)
            stopifnot(!is.null(model))
            list(proof = model, basis_sha256 = f("sl_w1e4_hash")(model$basis),
                input = m$inputs$statistic$actual$source)
        })
        stopifnot(length(models) == 3L, length(unique(vapply(models, `[[`, character(1), "basis_sha256"))) == 1L)
        models
    }), h$scenario_order)
    saveRDS(witness, file.path(out, "applicability-witnesses.rds"))
    requests <- timed("bind requests", "none", bind())
    stopifnot(identical(requests$status, "RequestsBound"), !requests$filesystem_action,
        !requests$request$dispatch_authorized, identical(requests$request$plan_id, plan_id))
    saveRDS(requests, file.path(out, "bound-requests.rds"))
    check_state(timed("start empty ledger", "none", run("start")), 0L)
    empty <- timed("read empty report", "none", report())
    saveRDS(empty, file.path(out, "empty-report.rds"))
    prefix_report_check(empty, 0L)
    cat("PREFLIGHT PASS: exact qualified plan, 180 unique allocations and 54 source witnesses; zero dispatch.\n")
    quit(save = "no")
}

batches <- switch(phase, first = 1L, middle = 2:4, last = 5:8, stop("Unknown phase"))
stopifnot(file.exists(file.path(out, "preflight-identities.rds")))
seed_before <- if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) get(".Random.seed", .GlobalEnv) else NULL
rng_before <- RNGkind()
.a1_meter <- new.env(parent = emptyenv())
.a1_meter$counts <- c(draws = 0L, observations = 0L, primitives = 0L, shared = 0L, methods = 0L)
.a1_meter$limits <- .a1_meter$counts
bump <- function(field, value = 1L) {
    meter <- .a1_meter
    stopifnot(meter$counts[[field]] + value <= meter$limits[[field]])
    meter$counts[[field]] <- meter$counts[[field]] + value
}
suppressMessages(trace("sl_rc2_sample_local", where = asNamespace("SimLang"), print = FALSE, tracer = quote({
    stopifnot(identical(D$type$law, "Normal"), D$payload$rc2$steps == 2L, is.integer(count))
    get("bump", .GlobalEnv)("draws")
    get("bump", .GlobalEnv)("observations", count)
})))
for (pair in list(c("sl_5b_step", "primitives"), c("sl_rc1_shared_realize_local", "shared"),
    c("sl_m1_realize_method_local", "methods"))) {
    tr <- substitute(get("bump", .GlobalEnv)(field), list(field = pair[[2L]]))
    suppressMessages(trace(pair[[1L]], tracer = tr, where = asNamespace("SimLang"), print = FALSE))
}
suppressMessages(trace("sl_rc2_fit_from_state_local", where = asNamespace("SimLang"), print = FALSE,
    tracer = quote(stop("A1_FIT_FORBIDDEN"))))
for (batch in batches) {
    begin <- 24L * (batch - 1L)
    end <- min(24L * batch, 180L)
    slots <- seq.int(begin, end - 1L)
    text <- paste0(begin, "-", end - 1L)
    size <- sizes()
    stopifnot(size[["events"]] == 2L * begin, size[["ledger_bytes"]] <= 32 * 1024^2,
        size[["largest_ledger_file"]] <= 1024^2)
    if (begin > 0L)
        stopifnot(file.exists(file.path(out, sprintf("anchor-%03d.rds", begin))))
    expected_obs <- sum(vapply(slots, function(slot) h$allocation$records[[slot + 1L]]$request$budget / 2, numeric(1)))
    previous <- .a1_meter$counts
    .a1_meter$limits <- previous + c(draws = length(slots), observations = expected_obs,
        primitives = 2 * expected_obs, shared = length(slots), methods = 3 * length(slots))
    x <- timed("dispatch", text, run("run", slots = slots))
    got <- .a1_meter$counts - previous
    log_row("batch-accounting.tsv", data.frame(batch, first_slot = begin, last_slot = end - 1L,
        planned = length(slots), recorded_total = x$recorded, attempts_total = x$attempts,
        interrupted = x$counts[["Interrupted"]], draws = got[["draws"]], observations = got[["observations"]],
        primitives = got[["primitives"]], shared = got[["shared"]], methods = got[["methods"]],
        fits = 0L, replacements = 0L, retries = 0L, scientific_replays = 0L))
    cat("ACTUAL A1 ACCOUNTING", text, paste(names(got), got, sep = "=", collapse = " "), "\n")
    directory <- file.path(out, sprintf("checkpoint-%03d", end))
    stopifnot(dir.create(directory))
    anchor <- timed("seal and native readback", text, seal(directory, "seal", path = ledger))
    saved <- file.path(directory, paste0(label, ".rds"))
    saveRDS(anchor, file.path(out, sprintf("anchor-%03d.rds", end)))
    stopifnot(identical(sha(saved), anchor$sha256))
    snapshot <- readRDS(saved)
    log_row("checkpoint-accounting.tsv", data.frame(batch, recorded = x$recorded,
        events = length(snapshot$events) - 1L, retained_event_bytes = sum(lengths(snapshot$events)),
        checkpoint_bytes = file.info(saved)$size, snapshot_id = anchor$snapshot_id, sha256 = anchor$sha256))
    check_state(x, end)
    stopifnot(all(.a1_meter$limits == .a1_meter$counts))
    prefix_report_check(snapshot$report, end)
    cat("SEALED A1 PREFIX", end, anchor$sha256, "ledger_bytes", sizes()[["ledger_bytes"]], "\n")
    flush.console()
    if (end == 180L) {
        z <- timed("restore final report", text, seal(directory, "restore", anchor = anchor))
        stopifnot(identical(z, snapshot$report))
        saveRDS(z, file.path(out, "final-report.rds"))
        export_file <- file.path(out, "public-report-export.rds")
        ex <- function(action, ...) do.call(sl_export_report, c(public, list(export_path = export_file,
            action = action, seal_store = directory, snapshot_anchor = anchor, resources = resources, ...)))
        e <- timed("publish public report projection", text, ex("publish"))
        verified <- timed("verify public report projection", text, ex("verify", anchor = e))
        stopifnot(isTRUE(verified$verified), identical(verified$anchor, e), identical(sha(export_file), e$sha256))
        saveRDS(verified, file.path(out, "public-report-verification.rds"))
    }
}
seed_after <- if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) get(".Random.seed", .GlobalEnv) else NULL
stopifnot(identical(seed_before, seed_after), identical(RNGkind(), rng_before))
cat("A1 PHASE PASS:", phase, "\n")
