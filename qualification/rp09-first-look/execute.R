args <- commandArgs(TRUE)
stopifnot(length(args) %in% c(5L,6L,8L))
root <- normalizePath(args[[1L]])
out <- normalizePath(args[[2L]])
lib <- normalizePath(args[[3L]])
mode <- args[[4L]]
here <- normalizePath(args[[5L]])

campaign <- mode %in% c("campaign","campaign-static")
stopifnot(mode %in% c("execute","static","second","second-static","third","third-static")||campaign)
third <- mode %in% c("third","third-static")
continuation <- campaign||mode %in% c("second","second-static","third","third-static")
stopifnot(length(args)==if(campaign) 8L else if(continuation) 6L else 5L)
parent_path <- if(continuation) normalizePath(args[[6L]]) else NULL
slot_offset <- if(campaign) as.integer(args[[7L]]) else if(third) 2000L else if(continuation) 1000L else 0L
if(campaign) stopifnot(!is.na(slot_offset),slot_offset>=3000L,slot_offset<=99000L,slot_offset%%1000L==0L,
                     grepl("^[a-f0-9]{64}$",args[[8L]]))
block_size <- 1000L
last_slot <- slot_offset+block_size-1L
look_size <- last_slot+1L
plan_slots <- seq.int(slot_offset,last_slot)
look_file <- if(campaign) "campaign-look.tsv" else if(third) "third-look.tsv" else if(continuation) "second-look.tsv" else "first-look.tsv"
look_label <- if(campaign) "CAMPAIGN LOOK" else if(third) "THIRD LOOK" else if(continuation) "SECOND LOOK" else "FIRST LOOK"
library(SimLang,lib.loc=lib)
source(file.path(here,"common.R"))
dir.create(file.path(out,"unit-evidence"))
store_path <- file.path(out,"live-store")
expected <- c(attempts=1000L,units=1000L,sample_blocks=1000L,observations=20000L,
              primitives=40000L,students=1000L,contributions=1000L,commits=1000L)
used <- setNames(rep(0L,length(expected)),names(expected))
meter <- new.env(parent=emptyenv())
meter[["enabled"]] <- FALSE
meter[["slot"]] <- NULL
meter[["native"]] <- NULL
meter[["blocked"]] <- 0L
meter[["ready"]] <- FALSE
phase <- "predispatch"
journal <- file(file.path(out,"computation-journal.tsv"),"wt")
writeLines("slot\tcounter\tincrement\tcumulative",journal)
timing <- list()
rows <- vector("list",block_size)
t_now <- function() proc.time()[["elapsed"]]
account <- function(){
    write_table(as.data.frame(c(as.list(used),list(fits=0L,retries=0L,replacements=0L,
        scientific_replays=0L,forbidden_calls=meter[["blocked"]],assertions=checks))),"computational-accounting.tsv")
    if(length(timing)){
        times <- do.call(rbind,lapply(names(timing),function(n)
            data.frame(operation=n,calls=timing[[n]][[1L]],seconds=timing[[n]][[2L]])))
        write_table(times,"phase-timing.tsv")
    }
    flush(journal)
}
measured <- function(key,start){
    v <- timing[[key]]
    if(is.null(v))v <- c(0,0)
    timing[[key]] <<- v+c(1,t_now()-start)
}
block <- function(label){
    meter[["blocked"]] <- meter[["blocked"]]+1L
    stop(paste("RP09 forbidden invocation:",label),call.=FALSE)
}
bump <- function(counter,n=1L,limit=1L){
    if(!isTRUE(meter[["enabled"]])||is.null(meter[["slot"]]))block(counter)
    proposed <- used[[counter]]+n
    if(proposed>expected[[counter]]||proposed-meter[["start_counts"]][[counter]]>limit)block(counter)
    used[[counter]] <<- proposed
    writeLines(paste(meter[["slot"]],counter,n,proposed,sep="\t"),journal)
    if(counter!="primitives"||proposed%%40L==0L)flush(journal)
}
bound_slot <- function(slot) {
    if(!isTRUE(meter[["enabled"]])||!identical(slot,meter[["slot"]]))block("wrong registered slot")
}
ns <- asNamespace("SimLang")
trace_here <- function(name,entry,exit=NULL){
    if(is.null(exit)) invisible(suppressMessages(trace(name,tracer=entry,where=ns,print=FALSE)))
    else invisible(suppressMessages(trace(name,tracer=entry,exit=exit,where=ns,print=FALSE)))
}
timer <- function(name,label){
    trace_here(name,quote({rp09_clock <- t_now()}),
        substitute(measured(paste(phase,KEY,sep=":"),rp09_clock),list(KEY=label)))
}
for(name in c("sl_regression_host_local","sl_regression_fit_local","sl_w4d3_audit",
             "sl_5c_replay","sl_w4d2_execute","sl_w4c4_run"))
    trace_here(name,substitute(block(N),list(N=name)))
timer("sl_w4d2_validate_local","compact_receipt_validation")
timer("sl_w1g3_publish","event_file_write_readback_rename")
timer("sl_c5_event_scan_local","full_ledger_scan_including_validation")
timer("sl_c4_sequence_counts","registered_grid_inversion")
timer("sl_w4d3b_snapshot_local","monitor_and_report_reconciliation")
trace_here("sl_fixed_normal_sample_local",quote({
    bound_slot(slot)
    if(!identical(stream_slot,slot))block("wrong Normal stream")
    bump("sample_blocks")
    rp09_sampling <- t_now()
}),quote({
    measured("dispatch:scientific_sampling",rp09_sampling)
    z <- returnValue()
    if(is.list(z)&&identical(z[["sample"]][["status"]],"Available"))bump("observations",20L,20L)
}))
trace_here("sl_5b_draw_local",quote({
    bound_slot(cursor[["record"]][["slot"]])
    if(!identical(n,40L)||!identical(cursor[["record"]][["request"]][["budget"]],40L)||
       !identical(cursor[["used"]],0L)||!identical(cursor[["config"]][["seed"]],2026L))block("wrong RNG budget or seed")
}))
trace_here("sl_5b_step",quote({bump("primitives",1L,40L)}))
trace_here("sl_w2f2_method_local",quote({
    bound_slot(u[["replicate"]]-1L)
    if(!identical(which,"regular")||length(x)!=20L||!identical(h[["regular"]][["name"]],"Student"))block("wrong Student input")
    bump("students")
    rp09_student <- t_now()
}),quote({measured("dispatch:student_evaluation",rp09_student)}))
trace_here("sl_w4c4_unit_local",quote({
    bound_slot(slot)
    bump("units")
    rp09_realize <- t_now()
}),quote({
    measured("dispatch:scientific_unit_including_sampling_and_student",rp09_realize)
    q <- returnValue()
    if(is.list(q)&&identical(q[["slot"]],slot)){
        meter[["native"]] <- q
        put(q,sprintf("unit-evidence/native-%04d.rds",slot))
    }
}))
trace_here("sl_c5_event_append_local",quote({
    if(!isTRUE(meter[["enabled"]])||!identical(plan[["plan_id"]],meter[["plan"]])||!identical(attempt,1L))
        block("event admission")
    if(identical(kind,"begin")){
        if(!is.null(meter[["slot"]])||!identical(slot,slot_offset+used[["commits"]])||slot>last_slot||
           !identical(detail,list(retry=FALSE)))block("non-original begin")
        meter[["slot"]] <- slot
        meter[["start_counts"]] <- used
        meter[["native"]] <- NULL
        bump("attempts")
    }
    bound_slot(slot)
    rp09_event <- t_now()
}),quote({
    measured("dispatch:event_append_including_validation_and_write",rp09_event)
    z <- returnValue()
    if(identical(kind,"finish")&&is.list(z)&&identical(z[["status"]][[slot+1L]],"Recorded")){
        bump("commits")
        meter[["audit"]](slot,z[["terminal"]][[slot+1L]])
        meter[["slot"]] <- NULL
        account()
    }
}))
trace_here("sl_c5_executor_reason",quote({
    put(list(message=conditionMessage(q),code=q[["code"]],counters=used,slot=meter[["slot"]]),"unexpected-native-error.rds")
}))

audit_receipt <- function(slot,compact){
    t <- t_now()
    on.exit(measured("dispatch:independent_unit_audit_and_evidence",t),add=TRUE)
    q <- meter[["native"]]
    need(is.list(q)&&identical(q[["slot"]],slot),"captured actual native realization")
    r <- q[["receipt"]]; e <- compact[["record"]]; ev <- e[["evidence"]]
    sample <- r[["sample"]]; method <- r[["method"]]; reference <- r[["reference"]]
    h <- plan[["identity"]]
    task <- f("sl_w4d1_task_local")(plan,slot)
    assigned <- task[["identity"]][["streams"]][[1L]][["record"]]
    eq(e[["plan_id"]],plan[["plan_id"]],"compact issuing plan")
    eq(e[["task_id"]],task[["task_id"]],"compact task identity")
    eq(q[["plan_id"]],h[["native_plan_id"]],"actual issuing science plan")
    eq(e[["native_receipt_sha256"]],hash(q),"normalized unit is bound to actual full scientific receipt")
    eq(q[["receipt_sha256"]],hash(r),"full scientific receipt hash")
    eq(compact[["sha256"]],hash(e),"compact hash")
    eq(e[["slot"]],slot,"native compact slot")
    unit <- list(study=h[["study"]],scenario=h[["scenario_order"]][[1L]],replicate=slot+1L)
    eq(r[["unit"]],unit,"registered scientific unit")
    eq(e[["unit"]],unit,"compact same unit")
    eq(sample[["status"]],"Available","available original Normal sample")
    eq(sample[["count"]],20L,"exact input sample size")
    eq(sample[["payload"]][["shape"]],list(20L),"retained observation shape")
    eq(sample[["algorithm"]],"normal-box-muller-cos-two-uniform-r1","sampler algorithm")
    law <- sample[["law"]][["outcome"]][["payload"]]
    near(vapply(law[["parameters"]],function(x)num(x[["payload"]][["items"]][[1L]][["bits"]]),numeric(1L)),
        c(0,4),"registered Normal mean and variance")
    start <- sample[["start"]]; cursor <- sample[["cursor"]]
    eq(start[["record"]],assigned,"exact ordinal and registered allocation")
    eq(cursor[["record"]],assigned,"cursor preserves allocation")
    eq(start[["config"]],h[["config"]],"original registered randomization configuration")
    eq(cursor[["config"]],h[["config"]],"cursor registered randomization configuration")
    eq(start[["used"]],0L,"new task at primitive offset zero")
    eq(cursor[["used"]],40L,"original primitive width")
    eq(sample[["primitive_steps"]],40L,"retained primitive count")
    eq(e[["streams"]][[1L]][["sample_sha256"]],hash(sample),"compact stream binds complete sample")
    eq(ev[["observation_sha256"]],hash(sample[["payload"]]),"compact observation digest")
    eq(ev[["method_sha256"]],hash(method),"compact Student digest")
    eq(ev[["reference_sha256"]],hash(reference),"compact reference digest")
    obs_bits <- vapply(sample[["payload"]][["items"]],function(x)x[["bits"]],character(1L))
    observed <- vapply(obs_bits,num,numeric(1L),USE.NAMES=FALSE)
    nums <- sample[["numerators"]]
    need(is.double(nums)&&length(nums)==40L&&all(nums==trunc(nums)&nums>0&nums<=4294967087),"retained primitive integer numerators")
    u <- nums * 0x1.000000d00000bp-32
    refobs <- 2*sqrt(-2*log(u[seq.int(1L,39L,2L)]))*cos(2*pi*u[seq.int(2L,40L,2L)])
    near(observed,refobs,"independent Box-Muller transform over retained primitive values")
    eq(method[["status"]],"Valid","valid Student interval")
    eq(method[["access"]][["status"]],"authorized","limited registered method access")
    eq(method[["access"]][["oracle"]],FALSE,"no oracle in Student method")
    center <- mean(observed)
    spread <- stats::sd(observed)
    critical <- stats::qt(.975,19)
    ci <- center+c(-1,1)*critical*spread/sqrt(20)
    near(scalar(method[["locals"]][["m"]]),center,"independent sample mean")
    near(scalar(method[["locals"]][["s"]]),spread,"independent sample standard deviation")
    near(scalar(method[["locals"]][["c"]]),critical,"independent Student threshold")
    near(scalar(method[["estimate"]]),center,"independent point estimate")
    bits <- method[["interval"]][["outcome"]][["payload"]]
    eq(ev[["lower_bits"]],bits[["lower_bits"]],"compact lower endpoint")
    eq(ev[["upper_bits"]],bits[["upper_bits"]],"compact upper endpoint")
    bounds <- c(num(ev[["lower_bits"]]),num(ev[["upper_bits"]]))
    near(bounds,ci,"independent Student endpoints")
    eq(reference[["status"]],"ExactRepresentedReference","exact authorized reference")
    eq(ev[["truth_bits"]],hex(0),"literal scenario mean zero")
    included <- as.integer(bounds[[1L]]<=0&&0<=bounds[[2L]])
    eq(included,as.integer(ci[[1L]]<=0&&0<=ci[[2L]]),"independent interval coverage")
    eq(r[["membership"]][["membership"]],included,"native inclusive membership")
    eq(ev[["membership"]],included,"compact inclusive membership")
    eq(ev[["state"]],if(included==1L)"Covered" else "Uncovered","exact membership disposition")
    bump("contributions")
    eq(unname(used-meter[["start_counts"]]),c(1L,1L,1L,20L,40L,1L,1L,1L),"exact work for this unit")
    rows[[slot-slot_offset+1L]] <<- data.frame(scientific_slot=slot,stream_slot=assigned[["slot"]],seed=start[["config"]][["seed"]],
        used=cursor[["used"]],start=words(start[["state"]]),end=words(cursor[["state"]]),numerators=words(nums),
        unit_id=hash(unit),task_id=task[["task_id"]],compact_sha256=compact[["sha256"]],native_sha256=hash(q),
        observation_max_abs_error=max(abs(observed-refobs)),interval_max_abs_error=max(abs(bounds-ci)),
        lower_bits=ev[["lower_bits"]],upper_bits=ev[["upper_bits"]],truth_bits=ev[["truth_bits"]],membership=included)
    cat(sprintf("RECORDED %04d membership %d\n",slot,included),file=file.path(out,"unit-progress.log"),append=TRUE)
    if((slot-slot_offset+1L)%%100L==0L) {
        cat(sprintf("RP09 %d new original units complete.\n",slot-slot_offset+1L));flush.console()
    }
}
run <- function(){
    on.exit({
        meter[["enabled"]] <- FALSE
        account()
        eligible <- Filter(Negate(is.null),rows)
        if(length(eligible))write_table(do.call(rbind,eligible),"independent-unit-audit.tsv")
        close(journal)
    },add=TRUE)
    plan_source <- source_contract()
    plan <<- plan_source
    h <- plan[["identity"]]
    if(campaign) eq(h[["scenario_order"]][[1L]],
        "8:scenario1:n15:PositiveInteger1:11:21:12:μ4:Real1:01:01:02:σ12:PositiveReal1:11:21:0",
        "exact original selected campaign scenario")
    meter[["plan"]] <- plan[["plan_id"]]
    meter[["audit"]] <- audit_receipt
    seed <- get0(".Random.seed",.GlobalEnv,inherits=FALSE)
    kind <- RNGkind()
    put(plan,"plan.rds")
    t <- lapply(plan_slots,function(slot)f("sl_w4d1_task_local")(plan,slot))
    allocation <- unname(vapply(t,function(task) hash(task[["identity"]][["streams"]][[1L]][["record"]]),character(1L)))
    eq(length(unique(allocation)),1000L,"distinct source-bound stream addresses")
    for(j in seq_along(t)){
        a <- t[[j]][["identity"]]
        need(identical(a[["selector"]][["scenario"]],h[["scenario_order"]][[1L]])&&
            identical(a[["selector"]][["replicate"]],plan_slots[[j]]+1L)&&
            identical(a[["streams"]][[1L]][["count"]],20L)&&
            identical(a[["streams"]][[1L]][["record"]][["slot"]],plan_slots[[j]])&&
            identical(a[["streams"]][[1L]][["record"]][["request"]][["budget"]],40L),"original slot, observation and primitive reservation")
    }
    write_table(data.frame(slot=plan_slots,assignment_sha256=allocation,
        task_id=vapply(t,`[[`,character(1L),"task_id")),"allocation.tsv")
    parent_k <- 0L
    parent_history <- list()
    parent_receipts <- list()
    if(continuation){
        anchor_name <- if(campaign) "ACCEPTED_BOUNDARY.json" else if(third) "SECOND_LOOK_BOUNDARY.json" else "FIRST_LOOK_BOUNDARY.json"
        anchor_hash <- if(campaign) args[[8L]] else if(third) "9f2c31b349a851280e236fe240d535d83ad4d75fdd738e6e9c9a8768ad8a4ef7" else
            "a10b78405915fe78e0a9facf688b9be4a8b7ffa1770b459a6ebb8620b36b3d62"
        anchor_file <- file.path(out,"predecessor",anchor_name)
        eq(sha(anchor_file),anchor_hash,"accepted independently issued predecessor boundary")
        parent_look <- if(campaign) "registered-parent.tsv" else if(third) "second-look.tsv" else "first-look.tsv"
        boundary <- read.delim(file.path(parent_path,parent_look),stringsAsFactors=FALSE,colClasses="character")
        eq(plan,reading("plan.rds",parent_path),"same authorized scientific plan and environment")
        if(identical(mode,"campaign")){
            # The controller has already authenticated every parent byte by the independent
            # anchor. The native run_look still restores and validates the entire prefix.
            monitor <- reading("original-monitor.rds",parent_path)
            eq(monitor[["covered"]],as.integer(boundary[["K"]]),"exact independently accepted coverage")
            eq(monitor[["recorded"]],slot_offset,"exact independently accepted roster")
            eq(monitor[["status"]],"AwaitingLook","accepted pending native disposition")
            eq(boundary[["plan_id"]],plan[["plan_id"]],"exact independently accepted plan")
            eq(as.integer(boundary[["sequence"]]),2L*slot_offset,"exact independently accepted event count")
            z <- list(tip=boundary[["tip"]],binding_id=boundary[["binding_id"]],sequence=2L*slot_offset,
                      attempts=slot_offset,recorded=slot_offset,state=list(monitors=list(monitor)))
            parent_history <- monitor[["history"]]
        }else{
            phase <<- "predispatch_parent_restore"
            start_restore <- t_now()
            z <- invoke(sl_execute,path=store_path,action="restore")
            measured("predispatch:restore_accepted_prefix",start_restore)
            eq(z[["tip"]],boundary[["tip"]],"accepted exact original event tip")
            eq(z[["binding_id"]],boundary[["binding_id"]],"accepted exact original binding")
            eq(z[["plan_id"]],boundary[["plan_id"]],"accepted plan identity")
            eq(z[["state"]][["header"]],reading("original-header.rds",parent_path),"accepted original header")
            monitor <- z[["state"]][["monitors"]][[1L]]
            eq(monitor,reading("original-monitor.rds",parent_path),"accepted original monitor")
            eq(monitor[["covered"]],if(campaign) as.integer(boundary[["K"]]) else if(third)1897L else 949L,"accepted actual cumulative coverage")
            eq(monitor[["status"]],"AwaitingLook","accepted nonterminal status")
            eq(which(z[["state"]][["status"]]=="Recorded"),seq_len(slot_offset),"exact immutable recorded prefix")
            eq(z[["state"]][["attempts"]][seq_len(slot_offset)],rep(1L,slot_offset),"original one attempt per retained slot")
            need(all(z[["state"]][["attempts"]][-seq_len(slot_offset)]==0L),"pending attempts are untouched")
            eq(z[["active"]],NULL,"no previously active attempt")
            eq(z[["state"]][["orphans"]],character(),"no original orphan events")
            parent_history <- monitor[["history"]]
            parent_receipts <- z[["state"]][["terminal"]][seq_len(slot_offset)]
        }
        parent_k <- monitor[["covered"]]
    }else{
        z <- invoke(sl_execute,path=store_path,action="start")
    }
    eq(z[["recorded"]],slot_offset,"first authorized pending slot")
    eq(z[["attempts"]],slot_offset,"no extra original attempts")
    eq(z[["state"]][["monitors"]][[1L]][["next_look"]],look_size,"exact authorized look endpoint")
    eq(z[["sequence"]],2L*slot_offset,"exact starting event prefix")
    write_table(data.frame(plan_id=plan[["plan_id"]],generation_plan_id=h[["generation_plan_id"]],native_plan_id=h[["native_plan_id"]],
        sequence_contract_id=h[["sequence_contract_id"]],binding_id=z[["binding_id"]],software=h[["software_manifest_sha256"]],
        source=source_hashes[[1L]],namespace=h[["namespace"]],revision=h[["revision"]],seed=h[["config"]][["seed"]]),"plan-identities.tsv")
    eq(get0(".Random.seed",.GlobalEnv,inherits=FALSE),seed,"predispatch host RNG state unchanged")
    cat(sprintf("RP09 PREDISPATCH PASS. %d assertions. Zero scientific work.\n",checks))
    if(mode %in% c("static","second-static","third-static","campaign-static"))return(invisible())
    phase <<- "dispatch"
    meter[["enabled"]] <- TRUE
    t0 <- t_now()
    after <- tryCatch(invoke(sl_execute,path=store_path,action="run_look",slots=last_slot,retry=FALSE),
        finally={meter[["enabled"]]<-FALSE;measured("dispatch:entire_registered_look",t0);account()})
    phase <<- "completed_look"
    eq(used,expected,"exact authorized limits, no excess")
    eq(meter[["blocked"]],0L,"zero forbidden calls")
    eq(after[["recorded"]],look_size,"exact cumulative completed units")
    eq(after[["attempts"]],look_size,"exact cumulative original attempts")
    eq(after[["sequence"]],2L*look_size,"complete cumulative event sequence")
    if(campaign){
        eq(after[["binding_id"]],boundary[["binding_id"]],"restored binding matches accepted controller boundary")
        eq(after[["plan_id"]],boundary[["plan_id"]],"restored plan matches accepted controller boundary")
    }
    eq(after[["active"]],NULL,"no active attempt")
    eq(after[["state"]][["orphans"]],character(),"no orphan event files")
    eq(length(Filter(Negate(is.null),rows)),1000L,"1000 independent contributions")
    eq(get0(".Random.seed",.GlobalEnv,inherits=FALSE),seed,"host RNG unchanged")
    eq(RNGkind(),kind,"host RNG kind unchanged")
    state <- after[["state"]]; monitor <- state[["monitors"]][[1L]]
    need(all(vapply(state[["monitors"]][-1L],function(x)x[["recorded"]]==0L&&x[["next_look"]]==1000L,logical(1))),"other five scenarios untouched")
    new_k <- sum(vapply(rows,`[[`,integer(1L),"membership"))
    K <- parent_k+new_k
    ref <- grid(look_size,K)
    if(continuation){
        eq(head(monitor[["history"]],length(parent_history)),parent_history,"accepted look history retained exactly")
        if(!identical(mode,"campaign"))
            eq(state[["terminal"]][seq_len(slot_offset)],parent_receipts,"all originally admitted compact receipts retained exactly")
    }
    eq(which(state[["status"]]=="Recorded"),seq_len(look_size),"original ordered cohort with only authorized suffix")
    z <- monitor[["last_qualified_look"]]
    eq(z[["K"]],K,"independent membership total")
    eq(z[["N"]],look_size,"exact registered look")
    eq(z[["lower_tick"]],ref[["lower"]],"exact independent confidence-sequence lower tick")
    eq(z[["upper_tick"]],ref[["upper"]],"exact independent confidence-sequence upper tick")
    eq(z[["width_ticks"]],ref[["width"]],"exact independent confidence-sequence width")
    expected_status <- if(!campaign) "AwaitingLook" else if(ref[["width"]]<=100L)
        "PrecisionAchieved" else if(look_size==100000L) "BudgetExhausted" else "AwaitingLook"
    pending <- identical(expected_status,"AwaitingLook")
    next_look <- if(pending) look_size+block_size else NULL
    eq(monitor[["status"]],expected_status,"exact registered look disposition")
    eq(monitor[["next_look"]],next_look,"exact next registered look or terminal refusal")
    eq(length(monitor[["history"]]),as.integer(look_size/block_size),"exactly one newly registered look")
    result <- data.frame(N=look_size,K=K,lower_tick=ref[["lower"]],upper_tick=ref[["upper"]],
        width_ticks=ref[["width"]],status=monitor[["status"]],next_look=if(pending)next_look else NA_integer_,adaptive_terminal=!pending,
        binding_id=after[["binding_id"]],plan_id=after[["plan_id"]],sequence=after[["sequence"]],tip=after[["tip"]])
    if(continuation){
        result[["retained_N"]] <- slot_offset
        result[["retained_K"]] <- parent_k
        result[["new_N"]] <- block_size
        result[["new_K"]] <- new_k
        result[["predecessor_tip"]] <- boundary[["tip"]]
    }
    write_table(result,look_file)
    put(monitor,"original-monitor.rds")
    put(after[["state"]][["header"]],"original-header.rds")
    writeLines(paste("RP09",look_label,"NATIVE EXECUTION PASS"),file.path(out,"EXECUTION_PASS"))
    cat(sprintf("RP09 %s NATIVE EXECUTION PASS. %d assertions, K = %d, ticks %d to %d, width %d. %s.\n",
                look_label,checks,K,ref[["lower"]],ref[["upper"]],ref[["width"]],expected_status))
}
run()
