args <- commandArgs(TRUE)
stopifnot(length(args)==3L)
root <- normalizePath(args[[1L]])
out <- normalizePath(args[[2L]])
library(SimLang,lib.loc=normalizePath(args[[3L]]))
ns <- asNamespace("SimLang")
f <- function(n)get(n,ns)
hash <- f("sl_w1e4_hash")
sha <- function(p)digest::digest(file=p,algo="sha256",serialize=FALSE)
put <- function(x,n)saveRDS(x,file.path(out,n))
tab <- function(x,n,append=FALSE) {
    path <- file.path(out,n)
    new <- !append||!file.exists(path)
    write.table(x,path,sep="\t",quote=FALSE,row.names=FALSE,col.names=new,append=!new,na="")
}
assertions <- 0L
check <- function(ok,label=deparse(substitute(ok))){
    assertions <<- assertions+1L
    if(!isTRUE(ok))stop(sprintf("A4 assertion %d failed. %s",assertions,paste(label,collapse=" ")),call.=FALSE)
}
near <- function(actual,reference,tol=2e-8,label=deparse(substitute(actual))){
    a <- as.double(actual)
    b <- as.double(reference)
    check(length(a)==length(b)&&all(is.finite(a))&&all(is.finite(b))&&
        all(abs(a-b)<=tol*pmax(1,abs(b))),paste(label,"actual",paste(a,collapse=","),"reference",paste(b,collapse=",")))
}
for(file in c("reference.R","report-reference.R","meter.R"))
    source(file.path(root,"qualification/a4-pilot",file))

static <- identical(Sys.getenv("A4_STATIC_ONLY"),"1")
linux <- identical(Sys.info()[["sysname"]],"Linux")
manifest <- "726e07ca148d2d7b5d908327a3c5c62a2be5d6a5518658edaf3f35ac81eb1074"
source_sha <- "3c9a739ed77a61c672107975e6fbed1d5a1ae8fe8d66b3498c016752b4ea573e"
tar_sha <- "b84563d06b77611a44c0f375f3dee8f1816099bd24c4c27feeb671e17ace8f57"
prior_sha <- "06e8514dd1509eb21db586e50fd53ca4507b12b9c4589d544557ab42837fa238"
origin_manifest <- "63cbc4455adc4874b1ca431616d39acba6631fc8b0adbaa3f8593c7beb137382"
source_file <- file.path(root,"qualification/a4/A4_StatisticalInference.siml")
prior_file <- file.path(out,"retained-prospective-plan.rds")
check(static||(linux&&identical(R.version$platform,"x86_64-pc-linux-gnu")))
check(as.character(getRversion())=="4.5.2"&&as.character(packageVersion("SimLang"))=="0.0.0.9212"&&
    as.character(packageVersion("digest"))=="0.6.39")
check(identical(sha(f("sl_installed_manifest")()),manifest)&&identical(sha(source_file),source_sha)&&
    identical(sha(prior_file),prior_sha)&&identical(sha(file.path(out,"SimLang_0.0.0.9212.tar.gz")),tar_sha))
prior <- readRDS(prior_file)
check(identical(prior$plan_id,hash(prior$identity))&&
    identical(prior$identity$software_manifest_sha256,origin_manifest))
native <- sl_read(source_file)
label <- "a4-statistical-inference"
resources <- list(max_scenarios=8,max_units=32,max_streams=32,max_elements_per_unit=80,
    max_observations=960,max_elements=1920,max_primitives=1440,max_methods=32,max_shared=0,
    max_fits=48,max_attempts=1,reserve_units=0,max_procedures=64)
public <- list(source=native,execute_source=NULL,report_source=NULL,namespace=label,revision="r1",
    capability="common_probability",store=paste0("results/",label),snapshot_label=label,resources=resources)
trace_call <- function(n,tracer=NULL,exit=NULL)
    suppressMessages(trace(n,tracer=tracer,exit=exit,where=ns,print=FALSE))
forbidden <- c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_step",
    "sl_regression_host_local","sl_w3d3_fit_local")
for(n in forbidden)trace_call(n,quote(stop("Predispatch forbids scientific work",call.=FALSE)))
life <- f("sl_rc2_lifecycle_local")(native,label,"r1",resources=resources)
plan <- life$context$plan
h <- plan$identity
check(identical(plan$plan_id,hash(h))&&identical(h$software_manifest_sha256,manifest)&&
    identical(h$source_sha256,source_sha)&&!plan$dispatch_authorized&&!plan$scientific_admission)
# Build-specific request contracts carry the package manifest. Validate that
# this is the only change in each allocation and corresponding block template.
p <- prior$identity
check(identical(names(p),names(h)))
changed <- names(h)[!vapply(names(h),function(n)identical(h[[n]],p[[n]]),logical(1))]
check(all(changed%in%c("software_manifest_sha256","environment","blocks","allocation","trusted_adapters")))
normalized <- function(x,manifest_from,manifest_to){
    x$software_manifest_sha256 <- manifest_to
    for(i in seq_along(x$allocation$records)){
        request <- x$allocation$records[[i]]$request
        check(grepl(manifest_from,request$contract,fixed=TRUE))
        x$allocation$records[[i]]$request$contract <- sub(manifest_from,manifest_to,request$contract,fixed=TRUE)
    }
    for(i in seq_along(x$blocks)){
        template <- x$blocks[[i]]$streams$y$request_template
        check(grepl(manifest_from,template$contract,fixed=TRUE))
        x$blocks[[i]]$streams$y$request_template$contract <- sub(manifest_from,manifest_to,template$contract,fixed=TRUE)
    }
    x
}
old_bindings <- normalized(p,origin_manifest,manifest)
ignore <- if(linux)character()else c("environment","trusted_adapters")
fields <- setdiff(names(h),ignore)
check(identical(old_bindings[fields],h[fields]),"retained assignments, plan and exactly reconciled build bindings")
check(h$declared_units==32L&&h$declared_streams==32L&&h$config$seed==20260404L&&
    h$config$capacity==32L&&h$replication$replicates==4L&&h$resources$roster$max_events==64&&
    length(h$scenario_order)==8L&&length(h$methods)==1L&&length(h$evaluations)==44L)
check(identical(unlist(h$resources$declared_work),c(observations=960,elements=1920,primitives=1440,
    methods=32,shared=0,fits=48,procedures=64)))
profiles <- f("sl_rc2_sampler_profiles")(rows=TRUE)
check(identical(profiles$IndependentRows$algorithm,"ordered-selected-rows-v1")&&
    identical(profiles$Normal$algorithm,"normal-box-muller-represented-v1")&&
    identical(profiles$Poisson$algorithm,"poisson-inverse-cdf-v1"))
tokens <- f("sl_5a_check")(h$allocation)
check(length(tokens)==32L&&!anyDuplicated(tokens))
starters <- h$allocation$records
tasks <- lapply(0:31,function(j)f("sl_rc2_task_local")(plan,j))
roster <- do.call(rbind,lapply(tasks,function(t){
    sid <- t$unit$scenario
    b <- h$blocks[[sid]]
    a <- scenario(b)
    s <- t$streams$y
    primitives <- a$n*if(a$family=="Normal")2L else 1L
    check(identical(s$record,starters[[t$slot+1L]])&&s$record$slot==t$slot&&
        s$record$request$budget==primitives&&s$primitive_bound==primitives&&
        s$response_rows==a$n&&identical(s$row_family,a$family))
    data.frame(slot=t$slot,scenario=sid,replicate=t$unit$replicate,family=a$family,n=a$n,
        beta0=a$beta[[1L]],beta1=a$beta[[2L]],primitives,max_fits=if(a$family=="Normal")1L else 2L)
}))
check(sum(roster$n)==960L&&sum(roster$primitives)==1440L&&sum(roster$max_fits)==48L&&
    nrow(unique(roster[c("family","n","beta1")]))==8L)
gate <- with(roster,c(slot[family=="Normal"&n==20L&beta1==0],slot[family=="Poisson"&n==20L&beta1==0][[1L]]))
check(identical(gate,c(0:3,8L)))
roster$populated_gate <- roster$slot%in%gate
tab(roster,"registered-roster.tsv")
budget <- c(attempts=32,draws=32,produced_units=32,response_rows=960,primitives=1440,
    fit_boundaries=48,native_fits=48,methods=32,procedures=64)
tab(data.frame(category=c(names(budget),"independent_optimizer_calls","retries","replacements","native_replays"),
    ceiling=c(unname(budget),0L,0L,0L,0L)),"registered-budget.tsv")
bound <- do.call(sl_bind_requests,public)
check(identical(bound$status,"RequestsBound")&&!bound$filesystem_action&&!bound$request$dispatch_authorized&&
    identical(bound$request$plan_id,plan$plan_id))
allocation_sha <- hash(h$allocation)
put(list(plan=plan,header=life$header,requests=bound$request,allocation_sha256=allocation_sha,
    manifest_sha256=manifest,source_sha256=source_sha,tarball_sha256=tar_sha,prior_plan_id=prior$plan_id,
    build_specific_changes=changed,gate_slots=gate),"pilot-identities.rds")
tab(data.frame(key=c("plan","allocation","manifest","native_source","tarball","prior_prospective_plan"),
    value=c(plan$plan_id,allocation_sha,manifest,source_sha,tar_sha,prior$plan_id)),"scientific-identities.tsv")
tab(theoretical(),"population-references.tsv")
unit_refs <- vector("list",32L)
empty_state <- f("sl_c5_event_base")(life$header)
verify_report(f("sl_m1_report_local")(life,empty_state),integer(),"predispatch")
cat("A4 PREDISPATCH PASS.",assertions,"assertions. Plan",plan$plan_id,"allocation",allocation_sha,
    "gate slots",paste(gate,collapse=","),". Zero scientific dispatch.\n")
if(static)quit(save="no")
for(n in setdiff(forbidden,"sl_w3d3_fit_local"))suppressMessages(untrace(n,where=ns))

meter <- new.env(parent=emptyenv())
meter$used <- setNames(numeric(length(budget)),names(budget))
meter$limit <- meter$used
meter$dispatch <- FALSE
meter$replaying <- FALSE
meter$host_calls <- list()
meter$host <- NULL
meter$active_slot <- NA_integer_
meter$observation <- NULL
meter$recorded <- 0L
starts <- stream_initial(h$config$seed,32L)
initial_seed <- get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
initial_kind <- RNGkind()
record_work <- function(){
    tab(data.frame(as.list(meter$used),recorded_units=meter$recorded,independent_optimizer_calls=0L,
        retries=0L,replacement_datasets=0L,scientific_replays=0L,assertions=assertions),"computational-accounting.tsv")
    if(length(meter$host_calls))tab(do.call(rbind,meter$host_calls),"trusted-host-calls.tsv")
}
bump <- function(field,n=1L){
    k <- meter$used[[field]]+n
    check(isTRUE(meter$dispatch)&&!isTRUE(meter$replaying)&&k<=meter$limit[[field]]&&k<=budget[[field]],
        paste("registered cap and dispatch authority",field,k))
    meter$used[[field]] <- k
}
pristine <- list(stats=stats_implementations(),profiles=trusted_profiles())
install_host_meter()
check(identical(trusted_profiles(),pristine$profiles)&&identical(stats_implementations(),pristine$stats))
tab(data.frame(profile=names(pristine$profiles),entry_sha256=vapply(pristine$profiles,hash,character(1))),
    "trusted-profile-fingerprints.tsv")
trace_call("sl_5b_step",quote(bump("primitives")))
trace_call("sl_rc2_sample_local",quote({
    t0 <- tasks[[meter$active_slot+1L]]
    law0 <- D$payload$rc2
    check(identical(stream$record,t0$streams$y$record)&&identical(allocation,h$allocation)&&
        identical(D$type$law,"IndependentRows")&&law0$steps==stream$primitive_bound&&
        identical(law0$family,stream$row_family)&&count==1L)
    bump("draws")
}))
trace_call("sl_rc2_generator_local",exit=quote({
    ans <- returnValue()
    if(!is.null(ans)){
        put(ans,sprintf("observation-%02d.rds",task$slot))
        if(identical(ans$record$status,"Available")){
            bump("produced_units")
            bump("response_rows",task$streams$y$response_rows)
        }
        meter$observation <- check_observation(ans,task,plan,starts,task$slot)
    }
}))
trace_call("sl_regression_fit_local",quote(bump("fit_boundaries")))
trace_call("sl_m1_realize_method_local",quote(if(!meter$replaying)bump("methods")))
trace_call("sl_inf_realize_port_local",quote({
    if(port$kind=="PValue"&&isTRUE(port$active)&&!meter$replaying)bump("procedures")
}))
trace_call("sl_rc2_receipt_check_local",quote({meter$replaying<-TRUE}),quote({meter$replaying<-FALSE}))
trace_call("sl_c5_executor_reason",quote({
    message("A4 unexpected execution failure at slot ",meter$active_slot,". ",conditionMessage(q))
    put(list(slot=meter$active_slot,condition=conditionMessage(q),code=q$code,work=meter$used),"unexpected-outcome.rds")
}))

ledger <- file.path(out,"gate-ledger")
checkpoints <- file.path(out,"checkpoints")
exports <- file.path(out,"exports")
bytes <- function(path)sum(file.size(list.files(path,recursive=TRUE,full.names=TRUE)))
inventory <- function(path){
    files <- list.files(path,recursive=TRUE,full.names=TRUE)
    setNames(vapply(files,sha,character(1)),basename(files))
}
milestone <- function(stage,expr){
    t0 <- proc.time()
    on.exit({
        t <- proc.time()-t0
        rss <- readLines("/proc/self/status")
        kib <- function(n)as.integer(sub("^[^:]+:[[:space:]]*([0-9]+) kB.*","\\1",grep(paste0("^",n,":"),rss,value=TRUE)))
        events <- list.files(ledger,pattern="^e-[0-9]+[.]rds$",full.names=TRUE)
        tab(data.frame(stage,elapsed_s=t[["elapsed"]],user_s=t[["user.self"]],system_s=t[["sys.self"]],
            RSS_kib=kib("VmRSS"),peak_RSS_kib=kib("VmHWM"),events=length(events),ledger_bytes=bytes(ledger),
            max_event_bytes=max(c(0,file.size(events))),checkpoint_bytes=bytes(checkpoints),
            recorded=meter$recorded,attempts=meter$used[["attempts"]]),"resources.tsv",TRUE)
    })
    cat(format(Sys.time(),tz="UTC",usetz=TRUE),stage,"\n")
    flush.console()
    force(expr)
}
call_snapshot <- function(action,folder,path=NULL,anchor=NULL)do.call(sl_snapshot,
    c(public,list(action=action,seal_store=folder,path=path,anchor=anchor)))
execute_slot <- function(slot){
    stopifnot(!slot%in%attempted_slots)
    attempted_slots <<- c(attempted_slots,slot)
    meter$active_slot <- slot
    meter$observation <- NULL
    on.exit(record_work())
    bump("attempts")
    ans <- f("sl_rc2_unit_local")(life$context,slot)
    put(ans,sprintf("computed-unit-%02d.rds",slot))
    unit_refs[[slot+1L]] <<- verify_unit(ans,slot)
    put(unit_refs[[slot+1L]],sprintf("verified-unit-%02d.rds",slot))
    cat("A4 unit independently verified",slot,"assertions",assertions,"\n")
    ans
}
attempted_slots <- integer()
completed <- integer()
dispatch <- function(state,slots,stage){
    check(is.null(state$active)&&all(state$status[slots+1L]=="Pending")&&
        identical(hash(h$allocation),allocation_sha))
    b <- roster[match(slots,roster$slot),]
    n <- length(slots)
    prior <- meter$used
    delta <- c(attempts=n,draws=n,produced_units=n,response_rows=sum(b$n),primitives=sum(b$primitives),
        fit_boundaries=sum(b$max_fits),native_fits=sum(b$max_fits),methods=n,procedures=2*n)
    meter$limit <- pmin(prior+delta,budget)
    meter$dispatch <- TRUE
    next_state <- milestone(stage,{
        on_step <- function(s,slot){
            meter$recorded <- sum(s$status=="Recorded")
            record_work()
            files <- list.files(ledger,full.names=TRUE)
            sizes <- file.size(files)
            stopifnot(s$sequence<=2048L,all(sizes<=1024^2),sum(sizes)<=32*1024^2)
            TRUE
        }
        f("sl_c5_event_run_local")(ledger,plan,state,slots,FALSE,life$validator,execute_slot,continue_after=on_step)
    })
    meter$dispatch <- FALSE
    meter$recorded <- sum(next_state$status=="Recorded")
    spent <- meter$used-prior
    tab(data.frame(stage,slots=paste(slots,collapse=","),as.list(spent),recorded=meter$recorded,
        interrupted=sum(next_state$status=="Interrupted"),sequence=next_state$sequence),"batch-accounting.tsv",TRUE)
    put(next_state,paste0(stage,"-state.rds"))
    check(all(next_state$status[slots+1L]=="Recorded")&&identical(which(next_state$status=="Recorded")-1L,
        sort(c(completed,slots)))&&next_state$sequence==2L*(length(completed)+n)&&is.null(next_state$active),
        paste("stop at interrupted or incomplete batch",stage))
    exact <- setdiff(names(delta),"native_fits")
    check(all(spent[exact]==delta[exact])&&meter$used[["native_fits"]]==
        sum(vapply(unit_refs,function(u)length(u$fits),integer(1))),"exact metering and fit reuse")
    completed <<- c(completed,slots)
    next_state
}
seal <- function(state,stage){
    folder <- file.path(checkpoints,stage)
    check(dir.create(folder))
    a <- milestone(paste(stage,"seal checkpoint"),call_snapshot("seal",folder,ledger))
    path <- file.path(folder,paste0(label,".rds"))
    check(identical(sha(path),a$sha256))
    put(a,paste0(stage,"-checkpoint-anchor.rds"))
    view <- readRDS(path)$report
    check(identical(view$snapshot_id,a$snapshot_id)&&
        identical(view$identity$software_manifest_sha256,manifest)&&
        identical(view$identity$prefix_tip,state$tip)&&identical(view$identity$sequence,state$sequence)&&
        identical(view$identity$receipt_versions,lapply(state$terminal,"[[","sha256")))
    tab(data.frame(stage,events=state$sequence,ledger_bytes=bytes(ledger),checkpoint_bytes=file.size(path),
        checkpoint_sha256=a$sha256,snapshot_id=a$snapshot_id),"checkpoint-accounting.tsv",TRUE)
    list(folder=folder,anchor=a,report=view,path=path)
}
export <- function(sealed,stage,mode){
    custody <- if(mode=="live")list(path=ledger)else
        list(seal_store=sealed$folder,snapshot_anchor=sealed$anchor)
    path <- file.path(exports,paste0(stage,"-",mode,".rds"))
    invoke <- function(action,...)do.call(sl_export_report,c(public,custody,list(export_path=path,action=action,...)))
    a <- milestone(paste(stage,mode,"public publish"),invoke("publish"))
    put(a,paste0(stage,"-",mode,"-export-anchor.rds"))
    v <- milestone(paste(stage,mode,"public verify"),invoke("verify",anchor=a))
    put(v,paste0(stage,"-",mode,"-export-verification.rds"))
    z <- readRDS(path)
    q <- z$report
    view <- sealed$report
    check(isTRUE(v$verified)&&identical(a,v$anchor)&&identical(a$sha256,sha(path))&&
        identical(q$report_id,a$report_id)&&identical(hash(q$identity),a$report_id)&&
        identical(a$snapshot_id,view$snapshot_id)&&identical(q$snapshot_id,view$snapshot_id)&&
        identical(q$identity[names(view$identity)],view$identity)&&identical(q$rows,view$rows)&&
        identical(q$identity$snapshot_anchor,if(mode=="live")NULL else sealed$anchor)&&
        q$recorded==length(completed)&&q$declared==32L&&q$attempts==length(completed)&&
        identical(q$status,if(length(completed)==32L)"CompleteRecorded"else"Incomplete")&&
        identical(q$evidence_assurance,if(mode=="live")"current_common_event_prefix"else
            "independently_anchored_common_event_prefix")&&unique_fields(z))
    tab(data.frame(stage,mode,report_id=a$report_id,snapshot_id=a$snapshot_id,sha256=a$sha256,
        verified=v$verified,recorded=q$recorded,bytes=file.size(path)),"public-export-verification.tsv",TRUE)
}
run <- function(){
    on.exit({
        record_work()
        cat("A4 NATIVE WORK",paste(names(meter$used),meter$used,sep="=",collapse=" "),
            "recorded",meter$recorded,"assertions",assertions,"\n")
    })
    check(!file.exists(ledger)&&dir.create(checkpoints)&&dir.create(exports))
    state <- milestone("initialize ledger",f("sl_c5_event_start_local")(ledger,life$header))
    state <- dispatch(state,gate,"initial-batch")
    first <- seal(state,"gate")
    put(first$report,"gate-native-report.rds")
    milestone("gate independent report verification",verify_report(first$report,completed,"gate"))
    gaussian <- first$report$rows[[1L]]$cells
    poisson <- first$report$rows[[3L]]$cells
    check(gaussian$WaldLength$status=="Available"&&gaussian$StudentLength$status=="Available"&&
        gaussian$WaldLength$value>0&&gaussian$StudentLength$value>0&&
        poisson$WaldLength$status=="Withheld"&&poisson$WaldLength$available>=1L&&
        unit_refs[[9L]]$reference$wald$status=="Admitted","populated Student/Wald means and an available Poisson interval")
    export(first,"gate","live")
    export(first,"gate","anchored")
    prefix <- inventory(ledger)
    check(identical(sha(first$path),first$anchor$sha256))
    next_path <- file.path(out,"continued-ledger")
    resumed <- milestone("verified gate continuation",call_snapshot("continue",first$folder,next_path,first$anchor))
    check(identical(resumed,first$report)&&identical(inventory(next_path),prefix))
    ledger <<- next_path
    state <- milestone("verify continued ledger state",f("sl_c5_event_scan_local")(ledger,plan,life$header,life$validator))
    check(identical(state$tip,first$report$identity$prefix_tip)&&identical(hash(h$allocation),allocation_sha)&&
        identical(which(state$attempts==1L)-1L,sort(gate)))
    writeLines(first$report$snapshot_id,file.path(out,"POPULATED_GATE_PASS"))
    cat("A4 POPULATED EXPORT GATE PASS.",assertions,"assertions. Five original units. No additional dispatch before gate.\n")
    flush.console()
    remaining <- setdiff(0:31,gate)
    batches <- split(remaining,ceiling(seq_along(remaining)/4))
    for(i in seq_along(batches)){
        stage <- sprintf("continuation-%02d",i)
        state <- dispatch(state,batches[[i]],stage)
        last <- seal(state,stage)
    }
    check(identical(sort(attempted_slots),0:31)&&all(state$attempts==1L)&&meter$recorded==32L&&
        meter$used[["response_rows"]]==960&&meter$used[["primitives"]]==1440&&meter$used[["procedures"]]==64&&
        identical(prefix,inventory(file.path(out,"gate-ledger")))&&
        identical(inventory(ledger)[names(prefix)],prefix)&&
        identical(get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE),initial_seed)&&identical(RNGkind(),initial_kind))
    put(last$report,"final-native-report.rds")
    milestone("final independent report verification",verify_report(last$report,completed,"final"))
    restored <- milestone("restore final checkpoint",call_snapshot("restore",last$folder,anchor=last$anchor))
    check(identical(restored,last$report))
    export(last,"final","live")
    export(last,"final","anchored")
    tab(do.call(rbind,lapply(unit_refs,"[[","observation")),"verified-observations.tsv")
    tab(do.call(rbind,lapply(unit_refs,"[[","output_checks")),"verified-ports.tsv")
    writeLines(last$report$snapshot_id,file.path(out,"FINAL_ACCEPTANCE_PASS"))
    cat("A4 ORIGINAL ACCEPTANCE PASS.",assertions,"assertions. 32 unique original units, 960 responses,",
        "1440 primitives, 64 procedures and verified native live and anchored exports.\n")
}
run()
