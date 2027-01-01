# Independent reconstruction from issued receipts, with science disabled.
a <- commandArgs(TRUE)
stopifnot(length(a)==4L)
root <- normalizePath(".")
here <- file.path(root,"qualification","rp09-first-look")
out <- normalizePath(a[[1L]])
executed <- normalizePath(a[[2L]])
library(SimLang,lib.loc=a[[3L]])
source(file.path(here,"common.R"))
deny <- function(...) stop("Science forbidden in the independent receipt audit.",call.=FALSE)
ns <- asNamespace("SimLang")
for(name in c("sl_w4d2_core_local","sl_fixed_normal_sample_local","sl_5b_step","sl_5b_at",
              "sl_w2f2_method_local","sl_c5_event_append_local","sl_regression_host_local"))
    suppressMessages(trace(name,tracer=deny,where=ns,print=FALSE))
seed <- get0(".Random.seed",.GlobalEnv,inherits=FALSE)
plan <- source_contract()
eq(reading("plan.rds",executed),plan,"exact issuing plan")
file <- if(a[[4L]]=="third") "third-look.tsv" else "campaign-look.tsv"
tab <- function(file)read.delim(file.path(executed,file),stringsAsFactors=FALSE,colClasses="character")
look <- tab(file)
units <- tab("independent-unit-audit.tsv")
archive <- file.path(executed,"live-store")
plan_id <- plan[["plan_id"]]
n <- as.integer(look[["N"]])
first <- as.integer(look[["retained_N"]])
previous <- look[["predecessor_tip"]]
eq(nrow(units),1000L,"exact new observations of coverage")
eq(as.integer(units[["scientific_slot"]]),seq.int(first,n-1L),"complete new scientific roster")
t <- proc.time()[["elapsed"]]
for(i in seq_len(nrow(units))){
    slot <- first+i-1L
    path <- function(seq) file.path(archive,"ledger",sprintf("e-%08d.rds",seq))
    begin <- readRDS(path(2L*slot+1L)); finish <- readRDS(path(2L*slot+2L))
    eq(begin[["record"]],list(sequence=2L*slot+1L, previous_sha256=previous, plan_id=plan_id,
        kind="begin",slot=slot,attempt=1L,detail=list(retry=FALSE)),"exact event start and no retry")
    eq(hash(begin[["record"]]),begin[["sha256"]],"start event hash")
    terminal <- finish[["record"]]; compact <- terminal[["detail"]]; r <- compact[["record"]]
    eq(terminal[["previous_sha256"]],begin[["sha256"]],"event linkage")
    eq(terminal[["sequence"]],2L*slot+2L,"exact finish address")
    eq(terminal[["plan_id"]],plan_id,"exact event issuing plan")
    eq(terminal[["slot"]],slot,"exact event issuing slot")
    eq(terminal[["kind"]],"finish","exact recorded outcome")
    eq(terminal[["attempt"]],1L,"one authorized attempt")
    eq(hash(terminal),finish[["sha256"]],"finish event hash")
    eq(hash(r),compact[["sha256"]],"compact receipt hash")
    eq(compact[["sha256"]],units[["compact_sha256"]][[i]],"independent compact membership")
    full <- reading(sprintf("unit-evidence/native-%04d.rds",slot),executed)
    eq(hash(full),r[["native_receipt_sha256"]],"exact full receipt identity")
    eq(hash(full[["receipt"]]),full[["receipt_sha256"]],"scientific receipt hash")
    eq(full[["slot"]],slot,"scientific slot")
    actual <- full[["receipt"]][["sample"]]
    eq(actual[["cursor"]][["record"]][["slot"]],slot,"original RNG address")
    observed <- vapply(actual[["payload"]][["items"]],function(x)num(x[["bits"]]),numeric(1L))
    eq(length(observed),20L,"complete supplied original observations")
    primitives <- as.numeric(strsplit(units[["numerators"]][[i]],",",fixed=TRUE)[[1L]])/4294967088
    independent_obs <- 2*sqrt(-2*log(primitives[seq.int(1L,39L,2L)]))*cos(2*pi*primitives[seq.int(2L,40L,2L)])
    near(observed,independent_obs,"independent Normal reconstruction")
    ci <- mean(observed)+c(-1,1)*stats::qt(.975,19)*stats::sd(observed)/sqrt(20)
    evidence <- r[["evidence"]]
    near(ci,c(num(evidence[["lower_bits"]]),num(evidence[["upper_bits"]])),"independent Student interval")
    eq(evidence[["membership"]],as.integer(ci[[1L]]<=0&&0<=ci[[2L]]),"independent coverage")
    eq(evidence[["membership"]],as.integer(units[["membership"]][[i]]),"matching retained contribution")
    previous <- finish[["sha256"]]
}
eq(previous,look[["tip"]],"audited suffix has the registered tip")
write_table(data.frame(operation="independent_native_receipt_audit",seconds=proc.time()[["elapsed"]]-t),
            "native-audit-timing.tsv")
if(identical(look[["adaptive_terminal"]],"TRUE")){
    t <- proc.time()[["elapsed"]]
    z <- invoke(sl_execute,path=archive,action="restore")
    eq(z[["tip"]],look[["tip"]],"terminal complete native restoration")
    eq(z[["sequence"]],2L*n,"terminal native ledger membership")
    eq(which(z[["state"]][["status"]]=="Recorded"),seq_len(n),"only selected original roster")
    eq(z[["attempts"]],n,"all completed units attempted once")
    monitor <- z[["state"]][["monitors"]][[1L]]
    eq(monitor[["status"]],look[["status"]],"restored terminal disposition")
    eq(monitor[["next_look"]],NULL,"native stop prohibits next look")
    eq(monitor[["covered"]],as.integer(look[["K"]]),"restored covered count")
    history <- monitor[["history"]]
    eq(length(history),n%/%1000L,"complete registered look history")
    memberships <- vapply(z[["state"]][["terminal"]][seq_len(n)],
        function(x) x[["record"]][["evidence"]][["membership"]],integer(1L))
    cumulative <- cumsum(memberships)
    for(j in seq_along(history)){
        item <- history[[j]]
        checkpoint <- j*1000L
        eq(item[["N"]],checkpoint,"registered monitoring look")
        eq(item[["K"]],cumulative[[checkpoint]],"independent cumulative coverage")
        g <- grid(checkpoint,cumulative[[checkpoint]])
        eq(item[["set"]][["lower_tick"]],g[["lower"]],"independent lower endpoint")
        eq(item[["set"]][["upper_tick"]],g[["upper"]],"independent upper endpoint")
        consistent <- if(j<length(history)) "AwaitingLook" else look[["status"]]
        independently <- if(g[["width"]]<=100L) "PrecisionAchieved" else
            if(checkpoint==100000L) "BudgetExhausted" else "AwaitingLook"
        eq(item[["disposition"]],consistent,"prior look never stopped")
        eq(independently,consistent,"first registered terminal boundary")
    }
    report_file <- file.path(out,"SIMLANG_RP09_TERMINAL_PUBLIC_REPORT.rds")
    anchor <- invoke(sl_export_report,path=archive,export_path=report_file,action="publish")
    v <- invoke(sl_export_report,path=archive,export_path=report_file,action="verify",anchor=anchor)
    eq(v[["verified"]],TRUE,"actual terminal public export verification")
    eq(v[["anchor"]],anchor,"exact terminal public report anchor")
    eq(sha(report_file),anchor[["sha256"]],"exact terminal report digest")
    report <- readRDS(report_file)[["report"]]
    eq(report[["recorded"]],n,"terminal report scope")
    eq(report[["identity"]][["operational_tip"]],look[["tip"]],"terminal report tip")
    eq(report[["summary"]][[1L]][["status"]],look[["status"]],"selected scenario terminal report")
    need(all(vapply(report[["summary"]][-1L],function(x)x[["recorded"]]==0L,logical(1))),
         "remaining five scenarios untouched")
    eq(report[["rows"]][[1L]][["cells"]][["C"]][["denominator"]],n,"selected scenario admitted denominator")
    eq(report[["rows"]][[1L]][["cells"]][["U"]][["status"]],"Withheld","adaptive MCSE remains withheld")
    write_table(data.frame(operation="complete_native_restore_and_public_report",seconds=proc.time()[["elapsed"]]-t),
                "terminal-timing.tsv")
    put(anchor,"terminal-public-report-anchor.rds")
    writeLines("RP09 TERMINAL NATIVE PUBLIC REPORT PASS",file.path(out,"TERMINAL_PASS"))
}
eq(get0(".Random.seed",.GlobalEnv,inherits=FALSE),seed,"independent audit left host RNG unchanged")
cat(sprintf("NATIVE ISSUED-RECEIPT AUDIT PASS. %d assertions. Zero scientific work.\n",checks))
