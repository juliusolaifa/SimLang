# An operational attempt has its own receipt. Scientific replay never
# reuses or predicts physical timings. Interrupted attempts stay in C5.
sl_finite_cost_context_local <- function(source,namespace,revision,contract) {
    need <- sl_w1b_need
    need(identical(contract,"warm_serial_shared_Statistics_v1"),"FINITE_COST_CONTRACT",
        "explicit registered serial timing contract required")
    p <- sl_installed_profile()
    shared <- sl_w2g1_compile(source,p,namespace,revision)
    h <- shared$identity
    need(identical(h$capability,"composition")&&h$declared_units<=24L,
        "FINITE_COST_SCOPE","bounded declared shared Statistics roster required")
    q <- sl_w2d1_contracts(source,p,namespace,revision)
    profile <- list(contract=contract,unit="seconds",clock="R_proc_time_elapsed",
        shared="one Statistics producer computation per successful measured attempt",
        incremental="one consumer call reusing that exact Statistics result",
        standalone="separate fresh producer plus consumer replay on the same observations",
        interrupted="withhold incomplete attempts, retain operational attempt history",
        excluded="generation, source planning, setup outside measurement and receipt validation",
        environment=list(R=R.version.string,platform=R.version$platform,arch=R.version$arch,
            system=unname(Sys.info()[["sysname"]]),machine=unname(Sys.info()[["machine"]])))
    header <- sl_w1g3_header(shared)
    header$schema <- "SimLang-finite-cost-ledger-v1"
    header$retention <- "trusted_full_timing_attempts"
    header$cost_contract <- profile
    list(plan=shared,native=shared$native,contracts=q,profile=p,header=header)
}

sl_finite_cost_execute_local <- function(ctx,slot,attempt) {
    trace <- list()
    measure <- function(stage,value) {
        sl_w1b_need(is.null(trace[[stage]]),"FINITE_COST_DOUBLE_CHARGE","scope already measured")
        start <- unname(as.double(proc.time()[["elapsed"]]))
        realized <- force(value)
        end <- unname(as.double(proc.time()[["elapsed"]]))
        trace[[stage]] <<- list(start=start,end=end,
            duration=sl_c7_runtime_duration_local(start,end,"Completed"))
        realized
    }
    scientific <- sl_w2d2_unit_local(ctx$native,ctx$contracts,ctx$profile,slot,measure)
    record <- list(plan_id=ctx$plan$plan_id,slot=slot,attempt=attempt,trace=trace,
        scientific=scientific,operation_sha256=scientific$receipt$method$operation_sha256,
        contract=ctx$header$cost_contract)
    list(record=record,sha256=sl_w1e4_hash(record))
}

sl_finite_cost <- function(source,namespace,revision,path,contract,action,slots=NULL,
        retry=FALSE,reason=NULL) {
    ctx <- sl_finite_cost_context_local(source,namespace,revision,contract)
    p <- ctx$plan
    need <- sl_w1b_need
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&
        action %in% c("start","run","recover","report","audit"),
        "FINITE_COST_ACTION","explicit time-ledger action required")
    if(action %in% c("run","audit")){
        sl_c5_roster_batch(slots,"FINITE_COST_SLOTS","distinct exact slot indices required")
        sl_w1g1_locations(p,slots)
    }else need(is.null(slots),"FINITE_COST_SLOTS","slots only for run or audit")
    need(is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&
        (!retry||identical(action,"run")&&length(slots)==1L),"FINITE_COST_RETRY","explicit interrupted retry required")
    if(action!="recover")need(is.null(reason),"FINITE_COST_REASON","reason only for recovery")
    validate <- function(x,plan,slot) {
        r <- x$record
        need(identical(r$slot,slot)&&identical(r$plan_id,p$plan_id)&&
            identical(x$sha256,sl_w1e4_hash(r))&&identical(r$contract,ctx$header$cost_contract)&&
            identical(r$scientific$plan_id,ctx$native$plan_id)&&
            identical(r$scientific$receipt_sha256,sl_w1e4_hash(r$scientific$receipt)),
            "FINITE_COST_CUSTODY","exact effective cost, attempt and scientific receipt required")
        fields <- if(identical(r$scientific$receipt$status,"GeneratorUnavailable")) NULL else c("shared","incremental","standalone")
        need(identical(names(r$trace),fields)&&
            identical(r$operation_sha256,r$scientific$receipt$method$operation_sha256)&&
            (is.null(fields)||identical(r$operation_sha256,sl_w1e4_hash(r$scientific$receipt$operation))),
            "FINITE_COST_DOUBLE_CHARGE","exact shared operation and cache evidence required")
        for(stage in r$trace)
            need(identical(stage$duration,sl_c7_runtime_duration_local(stage$start,stage$end,"Completed")),
                "FINITE_COST_CLOCK","exact scoped elapsed accounting required")
        invisible(TRUE)
    }
    apply <- function(s,plan,event,v) {
        e <- event$record
        if(identical(e$kind,"finish"))need(identical(e$attempt,e$detail$record$attempt),
            "FINITE_COST_ATTEMPT","cost receipt attempt must match the effective event")
        sl_w1g3_apply_local(s,plan,event,v)
    }
    if(action=="start")return(sl_c5_event_start_local(path,ctx$header))
    s <- sl_c5_event_scan_local(path,p,ctx$header,validate,apply)
    if(action=="run")return(sl_c5_event_run_local(path,p,s,slots,retry,validate,
        function(slot)sl_finite_cost_execute_local(ctx,slot,as.integer(s$attempts[[slot+1L]]+1L)),apply))
    if(action=="recover"){
        sl_i3_id(reason)
        need(!is.null(s$active),"FINITE_COST_ATTEMPT","active attempt required")
        return(sl_c5_event_append_local(path,p,s,"interrupt",s$active$slot,s$active$attempt,
            list(reason=reason),validate,apply))
    }
    if(action=="audit")for(slot in slots){
        r <- s$terminal[[slot+1L]]$record
        need(!is.null(r)&&identical(r$scientific,sl_w2d2_unit_local(ctx$native,ctx$contracts,ctx$profile,slot)),
            "FINITE_COST_SCIENCE","scientific replay must agree without measuring time")
    }
    stages <- c("standalone","shared","incremental")
    costs <- lapply(stages,function(stage){
        observed <- vapply(s$terminal,function(x){
            d <- x$record$trace[[stage]]$duration
            if(is.null(d)||d$status!="Available")NA_real_ else d$value
        },numeric(1))
        sl_c7_runtime_reduce_local(observed,p$identity$declared_units,as.integer(sum(s$status=="Recorded")))
    })
    names(costs) <- stages
    identity <- list(plan_id=p$plan_id,prefix_tip=s$tip,contract=ctx$header$cost_contract,
        attempts=s$attempts,status=s$status,receipts=lapply(s$terminal,function(x)x$sha256))
    list(identity=identity,report_id=sl_w1e4_hash(identity),costs=costs,
        measurements=lapply(s$terminal,function(x)x$record$trace),
        shared_path_cost=costs$shared$contributions+costs$incremental$contributions)
}
