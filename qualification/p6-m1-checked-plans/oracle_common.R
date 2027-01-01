# Frozen-source custody and refusal sentinels for independent static qualification.
# All scientific functions below come from unchanged SimLang 0.0.0.9214 files.
checked_reference_open <- function(root) {
    if (!requireNamespace("digest", quietly = TRUE) ||
        !identical(as.character(packageVersion("digest")), "0.6.39"))
        stop("The exact digest 0.6.39 oracle dependency is required", call. = FALSE)
    reference <- reference_open(root, character())
    manifest <- file.path(root, "SimLang", "inst", "provenance", "integrated-source.sha256")
    rows <- readLines(manifest, warn = FALSE)
    if (length(rows) != 218L || any(!grepl("^[0-9a-f]{64}  [^[:cntrl:]]+$", rows)))
        stop("Frozen source manifest shape mismatch", call. = FALSE)
    relative <- substring(rows, 67L)
    expected <- substring(rows, 1L, 64L)
    if (anyDuplicated(relative) || any(grepl("(^/|(^|/)\\.\\.(/|$))", relative)))
        stop("Unsafe or duplicate frozen manifest entry", call. = FALSE)
    for (i in seq_along(relative)) {
        path <- file.path(root, "SimLang", relative[[i]])
        if (!identical(reference_sha256(path), expected[[i]]))
            stop("Frozen source hash mismatch: ", relative[[i]], call. = FALSE)
    }
    description <- read.dcf(file.path(root, "SimLang", "DESCRIPTION"))
    collate <- scan(text = unname(description[1L, "Collate"]), what = "", quiet = TRUE)
    if (length(collate) != 157L || anyDuplicated(collate) ||
        !setequal(paste0("R/", collate), relative[startsWith(relative, "R/")]))
        stop("Frozen Collate/source manifest mismatch", call. = FALSE)
    env <- reference$functions
    for (module in collate)
        sys.source(file.path(root, "SimLang", "R", module), envir = env, keep.source = FALSE)
    # The sole adapter maps installed-resource requests to the hash-verified
    # source package's inst directory; it does not alter scientific functions.
    env$sl_installed_resource <- function(...) {
        path <- file.path(root, "SimLang", "inst", ...)
        if (!file.exists(path)) stop("Frozen resource missing: ", path, call. = FALSE)
        path
    }
    witness <- file.path(root, "SimLang", "inst", "examples", "m1", "NormalLocationAndVariance.siml")
    if (!identical(reference_sha256(witness),
        "8a84aa63ec9a1102fdae0d721007283159adda904abab56b46f3d2ef17ce8182"))
        stop("Frozen Normal procedure witness changed", call. = FALSE)
    counts <- new.env(parent = emptyenv())
    counts$calls <- list()
    traps <- c("sl_5a_start", "sl_5a_register", "sl_5b_master", "sl_5b_jump",
        "sl_5b_step", "sl_5b_open", "sl_5b_draw", "sl_5b_draw_local",
        "sl_rc2_graph_plan_local", "sl_rc2_sample_local", "sl_rc2_generator_local",
        "sl_rc2_unit_local", "sl_rc2_lifecycle_local", "sl_m1_execute", "sl_m1_report",
        "sl_execute", "sl_report", "sl_fit")
    present <- traps[vapply(traps, exists, logical(1), envir = env, inherits = FALSE)]
    for (name in present) {
        sentinel <- local({
            operation <- name
            function(...) {
                counts$calls[[length(counts$calls) + 1L]] <- operation
                stop("STATIC_ORACLE_RUNTIME_CALL: ", operation, call. = FALSE)
            }
        })
        assign(name, sentinel, envir = env)
    }
    reference$metadata$verified_manifest_entries <- length(rows)
    reference$metadata$verified_R_modules <- length(collate)
    reference$metadata$digest_version <- "0.6.39"
    reference$metadata$resource_adapter <- "hash_verified_source_package_inst_directory"
    reference$metadata$refusal_sentinels <- as.list(present)
    reference$counts <- counts
    reference
}
