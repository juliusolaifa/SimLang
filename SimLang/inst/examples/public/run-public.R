# Installed executable example. Uses only exported SimLang functions.
# Native study/request files are intentionally reduced, not production runs.
run_public_examples <- function() {
    stopifnot(requireNamespace("SimLang", quietly = TRUE))
    work <- tempfile("simlang-public-")
    dir.create(work)
    on.exit(unlink(work, recursive = TRUE), add = TRUE)
    exdir <- system.file("examples", "public", package = "SimLang")
    read <- function(n, k) SimLang::sl_read(file.path(exdir, paste0(n, ".", k, ".siml")))
    caps <- SimLang::sl_capabilities()
    stopifnot(length(caps$validation) == 12L, !caps$dispatch_authorized)
    s <- read("ComposedMean", "study")
    e <- read("ComposedMean", "execute")
    r <- read("ComposedMean", "report")
    stopifnot(is.list(SimLang::sl_parse_source(s)))
    common <- list(source=s, execute_source=e, report_source=r,
        namespace="wave2", revision="r1", capability="composition",
        store="results/11-composition", snapshot_label="snapshot-001")
    val <- SimLang::sl_validate(s, "wave2", "r1", "composition")
    stopifnot(val$status == "ProspectivePlanValidated")
    bind <- do.call(SimLang::sl_bind_requests, common)
    stopifnot(bind$status == "RequestsBound", !bind$dispatch_authorized)
    live <- file.path(work, "live")
    act <- function(action, ...) do.call(SimLang::sl_execute,
        c(common, list(path=live, action=action), list(...)))
    stopifnot(act("start")$recorded == 0L)
    stopifnot(act("run", slots=0:1)$recorded == 2L)
    stopifnot(act("restore")$recorded == 2L, act("audit", slots=0L)$recorded == 2L)
    report <- do.call(SimLang::sl_report, c(common, list(path=live)))
    inspect <- do.call(SimLang::sl_inspect_report, c(common, list(path=live)))
    stopifnot(identical(report$report_id, inspect$report_id),
        identical(report$rows[[1L]]$cells[[1L]], inspect$rows[[1L]]$cells[[1L]]$record))
    export <- file.path(work, "report.rds")
    a <- do.call(SimLang::sl_export_report, c(common, list(path=live, export_path=export, action="publish")))
    verified <- do.call(SimLang::sl_export_report, c(common, list(path=live, export_path=export, action="verify", anchor=a)))
    stopifnot(isTRUE(verified$verified), !verified$scientific_admission)
    common4 <- list(source=read("BootstrapMean","study"), execute_source=read("BootstrapMean","execute"),
        report_source=read("BootstrapMean","report"), namespace="wave4", revision="r1",
        capability="nested_bootstrap", store="results/06-bootstrap", snapshot_label="snapshot-001")
    live4 <- file.path(work,"bootstrap"); seals <- file.path(work,"seals");dir.create(seals)
    do.call(SimLang::sl_execute,c(common4,list(path=live4,action="start")))
    do.call(SimLang::sl_execute,c(common4,list(path=live4,action="run",slots=0L)))
    sa <- do.call(SimLang::sl_snapshot,c(common4,list(seal_store=seals,action="seal",path=live4)))
    saved <- do.call(SimLang::sl_snapshot,c(common4,list(seal_store=seals,action="restore",anchor=sa)))
    historical <- do.call(SimLang::sl_inspect_report,c(common4,list(seal_store=seals,snapshot_anchor=sa)))
    stopifnot(identical(historical$identity$snapshot_id,saved$snapshot$snapshot_id))
    common5 <- list(old_source=read("ExtensionBase","study"),new_source=read("ExtensionNext","study"),
        execute_source=read("ExtensionNext","execute"),report_source=read("ExtensionNext","report"),
        namespace="wave5",old_revision="r1",new_revision="r2",
        old_store="results/10-extension-base",store="results/10-extension-next",snapshot_label="snapshot-001")
    checkpoint <- file.path(work,"origin")
    pa <- do.call(SimLang::sl_extend,c(common5,list(action="publish_origin",origin_slots=0L,checkpoint=checkpoint)))
    dest <- do.call(SimLang::sl_extend,c(common5,list(action="extend_retained",destination_slots=c(0L,2L),
        checkpoint=checkpoint,expected_sha256=pa$value$sha256)))
    counts <- dest$value$execution$identity$counts
    stopifnot(counts[["origin_data"]]==0L,counts[["reused_data"]]==1L,counts[["destination_data"]]==1L,
        !dest$scientific_admission)
    parallel <- common5
    parallel$execute_source <- read("ExtensionNext.parallel","execute")
    refused <- tryCatch(do.call(SimLang::sl_extend,c(parallel,list(action="evaluate_fresh",origin_slots=0L,destination_slots=0L))),error=identity)
    stopifnot(inherits(refused,"error"),identical(refused$code,"PUBLIC_EXTENSION_BACKEND"))
    list(fixed_recorded=report$recorded, snapshot_recorded=saved$snapshot$recorded,
        extension_counts=counts, verified=verified$verified, parallel_refused=TRUE)
}
