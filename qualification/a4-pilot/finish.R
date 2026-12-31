# Complete only report verification and publication from trusted retained bytes.
args <- commandArgs(TRUE)
stopifnot(length(args)==4L)
root <- normalizePath(args[[1L]])
retained <- normalizePath(args[[2L]])
out <- normalizePath(args[[3L]])
library(SimLang,lib.loc=normalizePath(args[[4L]]))
ns <- asNamespace("SimLang")
f <- function(n)get(n,ns)
hash <- f("sl_w1e4_hash")
sha <- function(p)digest::digest(file=p,algo="sha256",serialize=FALSE)
read <- function(n)readRDS(file.path(retained,n))
put <- function(x,n)saveRDS(x,file.path(out,n))
tab <- function(x,n,append=FALSE) {
    path <- file.path(out,n)
    new <- !append||!file.exists(path)
    write.table(x,path,sep="\t",quote=FALSE,row.names=FALSE,col.names=new,append=!new,na="")
}
assertions <- 0L
check <- function(ok,label=deparse(substitute(ok))){
    if(!isTRUE(ok))stop(sprintf("A4 custody assertion %d failed. %s",assertions+1L,paste(label,collapse=" ")),call.=FALSE)
    assertions <<- assertions+1L
}
near <- function(actual,reference,tol=2e-8,label=deparse(substitute(actual))){
    a <- as.double(actual)
    b <- as.double(reference)
    check(length(a)==length(b)&&all(is.finite(a))&&all(is.finite(b))&&
        all(abs(a-b)<=tol*pmax(1,abs(b))),paste(label,"actual",paste(a,collapse=","),"reference",paste(b,collapse=",")))
}
driver <- file.path(root,"qualification/a4-pilot")
for(file in c("finish.R","reference.R","report-reference.R")){
    parsed <- utils::getParseData(parse(file.path(driver,file),keep.source=TRUE))
    check(!any(parsed[["terminal"]]&parsed[["text"]]==intToUtf8(36)),paste(file,"uses exact field extraction"))
    if(file!="finish.R")source(file.path(driver,file))
}
local_parity <- identical(Sys.getenv("A4_LOCAL_PARITY_ONLY"),"1")
check((identical(Sys.info()[["sysname"]],"Linux")&&identical(R.version[["platform"]],"x86_64-pc-linux-gnu"))||local_parity)
check(as.character(getRversion())=="4.5.2"&&as.character(packageVersion("SimLang"))=="0.0.0.9212"&&
    as.character(packageVersion("digest"))=="0.6.39")
id <- read("pilot-identities.rds")
plan <- id[["plan"]]
h <- plan[["identity"]]
manifest <- "726e07ca148d2d7b5d908327a3c5c62a2be5d6a5518658edaf3f35ac81eb1074"
source_sha <- "3c9a739ed77a61c672107975e6fbed1d5a1ae8fe8d66b3498c016752b4ea573e"
tar_sha <- "b84563d06b77611a44c0f375f3dee8f1816099bd24c4c27feeb671e17ace8f57"
label <- "a4-statistical-inference"
source_file <- file.path(root,"qualification/a4/A4_StatisticalInference.siml")
check(identical(sha(f("sl_installed_manifest")()),manifest)&&
    identical(sha(source_file),source_sha)&&identical(h[["source_sha256"]],source_sha)&&
    identical(h[["software_manifest_sha256"]],manifest)&&identical(hash(h),plan[["plan_id"]])&&
    identical(plan[["plan_id"]],"be64fc7dd1062358a5d4b9b707c51c22f1f726736b966e4c57b900fc51a3582c")&&
    identical(hash(h[["allocation"]]),"116dbbbd4b293bdbdb00fce8ff4e061f436a421689d62d2a4b55a59c2c403db2")&&
    identical(sha(file.path(retained,"SimLang_0.0.0.9212.tar.gz")),tar_sha))
tasks <- lapply(0:31,function(j)f("sl_rc2_task_local")(plan,j))
guarded_calls <- 0L
deny_work <- function(){
    guarded_calls <<- guarded_calls+1L
    stop("Final report custody forbids fresh scientific work",call.=FALSE)
}
guarded <- c("sl_execute","sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_step",
    "sl_5c_replay","sl_5d_replay","sl_rc2_fit_from_state_local",
    "sl_regression_fit_local","sl_regression_host_local","sl_w3d3_fit_local")
for(name in guarded)
    suppressMessages(trace(name,quote(deny_work()),where=ns,print=FALSE))
tab(data.frame(entry_point=guarded,policy="forbidden"),"read-only-guards.tsv")
seed <- get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
kind <- RNGkind()
prior <- read.delim(file.path(retained,"computational-accounting.tsv"))
check(nrow(prior)==1L&&prior[["recorded_units"]]==32L&&prior[["attempts"]]==32L&&prior[["draws"]]==32L&&
    prior[["response_rows"]]==960L&&prior[["primitives"]]==1440L&&prior[["native_fits"]]==48L&&prior[["procedures"]]==64L&&
    prior[["independent_optimizer_calls"]]==0L&&prior[["scientific_replays"]]==0L&&prior[["retries"]]==0L&&prior[["replacement_datasets"]]==0L)
check(!file.exists(file.path(retained,"FINAL_ACCEPTANCE_PASS"))&&
    identical(readLines(file.path(retained,"POPULATED_GATE_PASS")),read("gate-native-report.rds")[["snapshot_id"]]))
final_anchor <- read("continuation-07-checkpoint-anchor.rds")
seal_store <- file.path(retained,"checkpoints","continuation-07")
ledger <- file.path(retained,"continued-ledger")
seal_file <- file.path(seal_store,paste0(label,".rds"))
view <- read("final-native-report.rds")
sealed <- readRDS(seal_file)
identity <- view[["identity"]]
check(identical(sha(seal_file),final_anchor[["sha256"]])&&identical(sealed[["report"]],view)&&
    identical(view[["snapshot_id"]],final_anchor[["snapshot_id"]])&&identity[["sequence"]]==64L)
files <- c("header.rds",sort(list.files(ledger,pattern="^e-[0-9]+[.]rds$"),method="radix"))
check(length(files)==65L&&identical(files,names(sealed[["events"]])),"exact live and sealed file roster")
ledger_paths <- file.path(ledger,files)
ledger_digests <- vapply(ledger_paths,sha,character(1))
for(i in seq_along(files)){
    path <- ledger_paths[[i]]
    live_bytes <- readBin(path,"raw",as.integer(file.info(path)[["size"]]))
    check(identical(live_bytes,sealed[["events"]][[i]]),paste("exact sealed ledger file",files[[i]]))
}
tab(data.frame(file=files,sha256=unname(ledger_digests)),"live-and-sealed-ledger-sha256.tsv")
state <- read("continuation-07-state.rds")
check(identical(state[["header"]],id[["header"]])&&all(state[["status"]]=="Recorded")&&all(state[["attempts"]]==1L)&&
    identical(state[["tip"]],view[["identity"]][["prefix_tip"]])&&identical(view[["identity"]][["receipt_versions"]],lapply(state[["terminal"]],"[[","sha256")))
unit_refs <- lapply(0:31,function(j){
    ref <- read(sprintf("verified-unit-%02d.rds",j))
    raw <- read(sprintf("computed-unit-%02d.rds",j))
    observed <- read(sprintf("observation-%02d.rds",j))
    task <- tasks[[j+1L]]
    check(identical(raw,state[["terminal"]][[j+1L]])&&identical(raw[["sha256"]],hash(raw[["record"]]))&&
        identical(raw[["sha256"]],ref[["unit_sha256"]])&&identical(raw[["record"]][["unit"]],task[["unit"]])&&
        identical(raw[["record"]][["unit"]],ref[["unit"]])&&identical(raw[["record"]][["observation"]],observed)&&
        identical(observed[["sha256"]],hash(observed[["record"]]))&&identical(observed[["sha256"]],ref[["observation_sha256"]]))
    for(n in names(raw[["record"]][["methods"]][[1L]][["admission"]])){
        m <- raw[["record"]][["methods"]][[1L]][["admission"]][[n]]
        a <- ref[["output_checks"]][ref[["output_checks"]][["port"]]==n,]
        check(nrow(a)==1L&&identical(m[["status"]],a[["status"]])&&identical(m[["output_sha256"]],a[["output_sha256"]]))
    }
    ref
})
# The failed check confused the missing singular field with the plural field.
sc <- scenario(h[["blocks"]][[3L]])
q <- one_metric("wald","size",sc,unit_refs[9:12])
p <- view[["rows"]][[3L]][["cells"]][["WaldSize"]]
without_value <- q[setdiff(names(q),"value")]
check(!"value"%in%names(without_value)&&"values"%in%names(without_value)&&
    identical(without_value[["values"]],c(0,0,0,0))&&is.null(without_value[["value",exact=TRUE]])&&
    "value"%in%names(q)&&is.null(q[["value",exact=TRUE]])&&!"value"%in%names(p))
match_report_cell(p,without_value,"absent singular value and present plural values")
check(identical(q[["descriptive_denominator"]],p[["descriptive_denominator"]])&&
    identical(q[["descriptive_complete_cohort_rate"]],p[["descriptive_complete_cohort_rate"]]))
with_value <- p
with_value[["value"]] <- without_value[["values"]][[1L]]
# A genuine numeric value must still be caught even when its value is zero.
rejected <- tryCatch({
    match_report_cell(with_value,without_value,"negative control supplied a primary value")
    FALSE
},error=function(e)endsWith(conditionMessage(e),"negative control supplied a primary value"))
check(rejected,"reject a supplied value when only the plural field is expected")
tab(data.frame(scenario=view[["rows"]][[3L]][["scenario"]],metric="WaldSize",failed_assertion=24586L,
    status=p[["status"]],reason=p[["reason"]],primary_value_present="value"%in%names(p),
    descriptive_rate=p[["descriptive_complete_cohort_rate"]],descriptive_denominator=p[["descriptive_denominator"]],
    exact_reference_value_is_null=is.null(without_value[["value",exact=TRUE]]),
    plural_contributions=paste(without_value[["values"]],collapse=","),
    forged_primary_value_rejected=rejected),"FINAL_VERIFIER_ROOT_CAUSE.tsv")
cat("A4 EXACT FIELD NEGATIVE CONTROL PASS. Absent value with present values, and rejection of a forged zero.\n")

run <- function(){
    on.exit({
        tab(data.frame(new_units=0L,new_attempts=0L,native_fits=0L,independent_optimizer_calls=0L,
            primitive_transitions=0L,scientific_replays=0L,blocked_scientific_calls=guarded_calls,
            assertions=assertions),"read-only-accounting.tsv")
        cat("A4 FINAL CUSTODY WORK",assertions,"assertions and",guarded_calls,"blocked scientific calls.\n")
    })
    verify_report(view,0:31,"final")
    check(identical(seed,get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE))&&identical(kind,RNGkind()))
    cat("A4 RETAINED FINAL PARITY PASS.",assertions,"assertions. Native values and dispositions verified.\n")
    if(local_parity)return(invisible(NULL))

    public <- list(source=sl_read(source_file),execute_source=NULL,report_source=NULL,namespace=label,revision="r1",
        capability="common_probability",store=paste0("results/",label),snapshot_label=label,resources=h[["resources"]][["limits"]])
    for(mode in c("live","anchored")){
        cat("A4 FINAL PUBLIC REPORT",mode,"publish and verify.\n")
        flush.console()
        custody <- if(mode=="live")list(path=ledger)else list(seal_store=seal_store,snapshot_anchor=final_anchor)
        path <- file.path(out,paste0("final-",mode,"-public-report.rds"))
        export <- function(action,...)do.call(sl_export_report,c(public,custody,list(export_path=path,action=action,...)))
        a <- export("publish")
        put(a,paste0("final-",mode,"-export-anchor.rds"))
        v <- export("verify",anchor=a)
        put(v,paste0("final-",mode,"-export-verification.rds"))
        z <- readRDS(path)
        q <- z[["report"]]
        check(isTRUE(v[["verified"]])&&identical(v[["anchor"]],a)&&identical(sha(path),a[["sha256"]])&&
            identical(q[["rows"]],view[["rows"]])&&identical(q[["identity"]][names(identity)],identity)&&
            identical(q[["status"]],"CompleteRecorded")&&q[["declared"]]==32L&&q[["attempts"]]==32L&&q[["recorded"]]==32L&&
            identical(q[["identity"]][["snapshot_anchor"]],if(mode=="live")NULL else final_anchor)&&
            identical(q[["evidence_assurance"]],if(mode=="live")"current_common_event_prefix"else
                "independently_anchored_common_event_prefix")&&
            identical(q[["snapshot_id"]],view[["snapshot_id"]])&&identical(q[["snapshot_id"]],a[["snapshot_id"]])&&
            identical(q[["report_id"]],a[["report_id"]])&&identical(hash(q[["identity"]]),q[["report_id"]])&&unique_fields(z))
        tab(data.frame(stage="final",mode,report_id=a[["report_id"]],snapshot_id=a[["snapshot_id"]],
            sha256=a[["sha256"]],verified=v[["verified"]],recorded=q[["recorded"]],bytes=file.size(path)),
            "final-public-export-verification.tsv",TRUE)
    }
    check(guarded_calls==0L&&identical(seed,get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE))&&identical(kind,RNGkind())&&
        identical(sha(seal_file),final_anchor[["sha256"]])&&
        identical(vapply(ledger_paths,sha,character(1)),ledger_digests))
    tab(do.call(rbind,lapply(unit_refs,"[[","observation")),"verified-observations.tsv")
    tab(do.call(rbind,lapply(unit_refs,"[[","output_checks")),"verified-ports.tsv")
    cat("A4 READ-ONLY FINAL CUSTODY PASS.",assertions,"assertions. Same-build live and anchored public exports verified.\n")
    writeLines(view[["snapshot_id"]],file.path(out,"FINAL_CUSTODY_PASS"))
}
run()
