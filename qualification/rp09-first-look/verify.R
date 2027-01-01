args <- commandArgs(TRUE)
stopifnot(length(args)==6L)
root <- normalizePath(args[[1L]])
out <- normalizePath(args[[2L]])
lib <- normalizePath(args[[3L]])
executed <- normalizePath(args[[4L]])
anchor_dir <- normalizePath(args[[5L]])
here <- normalizePath(args[[6L]])
library(SimLang,lib.loc=lib)
source(file.path(here,"common.R"))

forbidden <- 0L
stop_science <- function(...) {
    forbidden <<- forbidden+1L
    stop("Scientific work is forbidden during anchored report verification.",call.=FALSE)
}
ns <- asNamespace("SimLang")
for(name in c("sl_w4d2_core_local","sl_fixed_normal_sample_local","sl_5b_at","sl_5b_draw_local","sl_5b_step",
              "sl_w2f2_method_local","sl_c5_event_append_local","sl_regression_host_local"))
    suppressMessages(trace(name,tracer=stop_science,where=ns,print=FALSE))

timing <- list()
timed <- function(label,expr){
    t <- proc.time()[["elapsed"]]
    value <- force(expr)
    timing[[length(timing)+1L]] <<- data.frame(operation=label,seconds=proc.time()[["elapsed"]]-t)
    write_table(do.call(rbind,timing),"verification-timing.tsv")
    value
}
native_timing <- list()
phase <- "predispatch"
duration <- function(name,started){
    label <- paste(phase,name,sep=":")
    prior <- native_timing[[label]]
    if(is.null(prior))prior <- c(0,0)
    native_timing[[label]] <<- prior+c(1,proc.time()[["elapsed"]]-started)
}
for(fn in c("sl_c5_event_scan_local","sl_w4d3b_snapshot_local","sl_c4_sequence_counts","sl_w4d2_validate_local")){
    suppressMessages(trace(fn,tracer=quote({rp09_replay_clock <- proc.time()[["elapsed"]]}),
        exit=substitute(duration(NAME,rp09_replay_clock),list(NAME=fn)),where=ns,print=FALSE))
}
tab <- function(n)read.delim(file.path(executed,n),stringsAsFactors=FALSE,colClasses="character")
seed <- get0(".Random.seed",.GlobalEnv,inherits=FALSE)
kind <- RNGkind()
plan <- source_contract()
look <- tab("first-look.tsv")
ids <- tab("plan-identities.tsv")
per_unit <- tab("independent-unit-audit.tsv")
natives <- list.files(file.path(executed,"unit-evidence"),pattern="^native-[0-9]{4}[.]rds$")
archive <- file.path(executed,"live-store")
boundary_path <- file.path(anchor_dir,"FIRST_LOOK_BOUNDARY.json")
need(file.exists(file.path(out,"external-custody-verification.json")),"independent external anchor verified before native read")
eq(sha(boundary_path),readLines(file.path(out,"accepted-boundary.sha256")),"exact independently retained boundary")
eq(plan,reading("plan.rds",executed),"complete restored plan matches .9214 producer")
eq(length(natives),1000L,"complete retained native realization bundle")
phase <- "restore"
z <- timed("native_restore_external_live_store",invoke(sl_execute,path=archive,action="restore"))
eq(z[["binding_id"]],look[["binding_id"]],"same bound request as producer")
eq(z[["plan_id"]],look[["plan_id"]],"same scientific plan as producer")
eq(z[["tip"]],look[["tip"]],"same independently immutable ledger tip")
eq(z[["sequence"]],2000L,"exact persisted event count")
eq(z[["recorded"]],1000L,"all 1000 original receipts")
eq(z[["attempts"]],1000L,"no replay or retries")
eq(z[["active"]],NULL,"closed first-look boundary")
eq(z[["state"]][["orphans"]],character(),"no orphan files")
eq(z[["state"]][["header"]],reading("original-header.rds",executed),"same original ledger header")
eq(which(z[["state"]][["status"]]=="Recorded"),seq_len(1000L),"exact ordered authorized cohort")
monitor <- z[["state"]][["monitors"]][[1L]]
eq(monitor,reading("original-monitor.rds",executed),"byte-equivalent restored original monitor")
eq(monitor[["next_look"]],2000L,"restoration leaves second look pending")
eq(monitor[["status"]],"AwaitingLook","nonterminal original disposition")
phase <- "archived_receipt_audit"
timed("check_each_original_issued_receipt",{
    for(j in seq_len(1000L)){
        compact <- z[["state"]][["terminal"]][[j]]
        full <- reading(file.path("unit-evidence",natives[[j]]),executed)
        eq(compact[["sha256"]],per_unit[["compact_sha256"]][[j]],"independently checked original compact receipt")
        eq(hash(full),compact[["record"]][["native_receipt_sha256"]],"authenticated full receipt by original compact version")
        eq(full[["slot"]],j-1L,"exact original native scientific unit")
        eq(full[["receipt"]][["sample"]][["cursor"]][["record"]][["slot"]],j-1L,"same registered randomization slot")
    }
})
r <- grid(1000L,sum(as.integer(per_unit[["membership"]])))
eq(c(r[["K"]],r[["lower"]],r[["upper"]],r[["width"]]),
    unname(as.integer(unlist(look[1L,c("K","lower_tick","upper_tick","width_ticks")]))),"independent restored decision from all retained units")

phase <- "native_report"
report <- timed("native_scientific_report",invoke(sl_report,path=archive))
eq(report[["status"]],"AdaptiveInProgress","whole unchanged study remains incomplete")
eq(report[["recorded"]],1000L,"report records only first scenario")
eq(report[["attempts"]],1000L,"report attempts")
eq(report[["prospective_capacity"]],600000L,"original scientific capacity in report")
eq(report[["identity"]][["operational_tip"]],look[["tip"]],"report anchored to original ledger tip")
need(!report[["scientific_admission"]]&&!report[["dispatch_authorized"]],"preserved native scoped report flags")
eq(report[["columns"]],c("C","U"),"original report columns")
for(row in report[["rows"]]){
    eq(row[["cells"]][["C"]][["status"]],"Withheld","nonterminal coverage report point withheld")
    eq(row[["cells"]][["U"]][["status"]],"Withheld","stopped fixed-sample MCSE withheld")
    eq(row[["cells"]][["C"]][["denominator"]],NULL,"no nonterminal point denominator")
    eq(row[["cells"]][["U"]][["denominator"]],NULL,"no MCSE denominator")
}
for(summary in report[["summary"]][-1L]){
    eq(summary[["recorded"]],0L,"no outcome from other scenarios in final report")
    eq(summary[["next_look"]],1000L,"untouched scenarios retain original first look")
}
m <- report[["summary"]][[1L]]
eq(m[["next_look"]],2000L,"native report preserved next look")
eq(m[["status"]],"AwaitingLook","native report preserved scope")
eq(m[["look_history"]],monitor[["history"]],"native report retained full registered history")
eq(m[["last_qualified_look"]],monitor[["last_qualified_look"]],"native report preserved exact confidence sequence")
put(report,"native-scientific-report.rds")

export_path <- file.path(out,"rp09-first-look-public.rds")
phase <- "report_publication"
producer <- timed("public_report_publish",invoke(sl_export_report,path=archive,export_path=export_path,action="publish"))
put(producer,"public-report-anchor.rds")
phase <- "report_verification"
verified <- timed("public_report_verify",invoke(sl_export_report,path=archive,export_path=export_path,action="verify",anchor=producer))
need(isTRUE(verified[["verified"]]),"actual public verification accepted")
eq(verified[["anchor"]],producer,"exact native export anchor")
eq(sha(export_path),producer[["sha256"]],"exact verified report bytes")
eq(producer[["snapshot_id"]],report[["identity"]][["snapshot_id"]],"public report exact selected snapshot")
exported <- readRDS(export_path)[["report"]]
eq(exported,report,"published native report exact structural parity")
unique_names <- function(value)!is.list(value)||(!anyDuplicated(names(value))&&all(vapply(value,unique_names,logical(1L))))
need(unique_names(exported),"all public report fields have unique names")
eq(forbidden,0L,"restore, reporting and verification performed zero scientific work")
eq(get0(".Random.seed",.GlobalEnv,inherits=FALSE),seed,"restoration left host RNG unchanged")
eq(RNGkind(),kind,"restoration left host RNG kind unchanged")
write_table(do.call(rbind,lapply(names(native_timing),function(n)
    data.frame(operation=n,calls=native_timing[[n]][[1L]],seconds=native_timing[[n]][[2L]]))),"native-verification-timing.tsv")
write_table(data.frame(verified=TRUE,snapshot=producer[["snapshot_id"]],report=producer[["report_id"]],sha256=producer[["sha256"]],
    bytes=file.size(export_path),restored_sequence=z[["sequence"]],restored_tip=z[["tip"]],scientific_work=0L),"public-report-verification.tsv")
writeLines("RP09 ANCHORED RESTORE AND PUBLIC REPORT PASS",file.path(out,"VERIFICATION_PASS"))
cat(sprintf("RP09 ANCHORED RESTORE AND PUBLIC REPORT PASS. %d assertions. Zero scientific work.\n",checks))
