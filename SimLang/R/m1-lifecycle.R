# U01: bind the native module's selected requests before any host action.
sl_m1_requests_local <- function(context,study) {
    need <- sl_w1b_need
    one <- function(tag) {
        declarations <- Filter(function(d) d$tag==tag,context$ast)
        need(length(declarations)==1L && identical(declarations[[1L]]$name,study),
            "M1_REQUEST_STUDY","exactly one matching native request of each kind required")
        declarations[[1L]]
    }
    field <- function(x,name,tag) {
        y <- sl_b_ungroup(x$expression)
        need(identical(x$tag,"binding") && identical(x$name,name) && is.null(x$type) &&
            identical(y$tag,tag),"M1_REQUEST_FIELD","unsupported native policy or report field")
        if(tag=="name")y$name else y$value
    }
    execute <- one("execute_declaration")
    report <- one("report_declaration")
    need(length(execute$body)==2L && length(report$body)==3L,
        "M1_REQUEST_SCOPE","serial backend, stores, snapshot and one table required")
    backend <- field(execute$body[[1L]],"backend","name")
    need(identical(backend,"serial"),"M1_BACKEND","only explicit serial backend supported")
    store <- sl_i3_id(field(execute$body[[2L]],"store","string"))
    snapshot <- field(report$body[[2L]],"snapshot","string")
    need(identical(store,field(report$body[[1L]],"store","string")) &&
        grepl("^[A-Za-z0-9][A-Za-z0-9_-]{0,63}$",snapshot),
        "M1_REPORT_BINDING","matching store and simple snapshot label required")
    table <- sl_b_ungroup(report$body[[3L]]$expression)
    keys <- context$plan$identity$evaluations
    need(report$body[[3L]]$tag=="report_expression" && sl_f_call(table,"table",length(keys)),
        "M1_REPORT_TABLE","one table of all registered evaluation names required")
    columns <- vapply(table$arguments,function(a){
        x <- sl_b_ungroup(a$expression)
        need(x$tag=="name","M1_REPORT_COLUMN","explicit evaluation name required")
        x$name
    },character(1),USE.NAMES=FALSE)
    h <- context$plan$identity
    scope <- sl_i3_path(h$namespace,"study",study)
    aliases <- context$verified$source_custody$syntax_index$authoring_aliases
    actual <- lapply(columns,function(n)sl_resolve(context$verified$ir$rho,aliases,scope,"evaluation",n))
    need(identical(actual,keys),"M1_REPORT_COLUMN","evaluation keys and source order must match")
    list(execute_sha256=sl_m1_source_hash(charToRaw(enc2utf8(sl_5d_text(context$text,execute)))),
        report_sha256=sl_m1_source_hash(charToRaw(enc2utf8(sl_5d_text(context$text,report)))),
        backend=backend,store=store,snapshot=snapshot,columns=columns,keys=keys)
}

sl_m1_lifecycle_local <- function(source,namespace,revision,study,m2=FALSE) {
    ctx <- sl_m1_context_local(source,namespace,revision,study,m2=m2)
    request <- sl_m1_requests_local(ctx,study)
    header <- sl_w1g3_header(ctx$plan)
    header$schema <- if(m2)"SimLang-M2-ledger-v1"else"SimLang-M1-ledger-v1"
    header$retention <- "full_bounded_represented_evidence"
    header$request <- request
    list(context=ctx,header=header,validator=function(receipt,plan,slot){
        sl_w1b_need(identical(plan$plan_id,ctx$plan$plan_id),"M1_LEDGER_PLAN","exact plan required")
        sl_m1_unit_check_local(ctx,slot,receipt)
    })
}

sl_m1_execute_local <- function(source,namespace,revision,study,path,action,slots,retry,reason,m2,lifecycle=NULL) {
    need <- sl_w1b_need
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&
        action %in% c("start","run","restore","recover","audit"),"M1_ACTION","explicit lifecycle action required")
    need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path),
        "M1_STORE","explicit trusted local path required")
    need(is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&
        (!retry||identical(action,"run")&&length(slots)==1L),
        "M1_RETRY","explicit retry of one interrupted slot required")
    if(action %in% c("run","audit"))sl_c5_roster_batch(slots,"M1_SLOTS","distinct exact slot indices required")
    else need(is.null(slots),"M1_SLOTS","slots only for run or audit")
    if(action=="recover")sl_i3_id(reason)else need(is.null(reason),"M1_REASON","reason only for explicit recovery")
    if(is.null(lifecycle))lifecycle <- sl_m1_lifecycle_local(source,namespace,revision,study,m2=m2)
    ctx <- lifecycle$context
    p <- ctx$plan
    v <- lifecycle$validator
    if(!is.null(p$identity$resources))need(action!="audit","RC2_RESOURCE_AUDIT",
        "the explicit work envelope does not authorize scientific replay")
    if(!is.null(slots))sl_c5_roster_location(p,slots)
    if(action=="start")return(sl_c5_event_start_local(path,lifecycle$header))
    s <- sl_c5_event_scan_local(path,p,lifecycle$header,v)
    realize <- if(isTRUE(ctx$rc2))sl_rc2_unit_local else if(isTRUE(ctx$graph))sl_finite_graph_unit_local else sl_m1_unit_local
    if(action=="run")return(sl_c5_event_run_local(path,p,s,slots,retry,v,
        function(slot)realize(ctx,slot)))
    if(action=="recover"){
        need(!is.null(s$active),"M1_ACTIVE","an active attempt is required")
        return(sl_c5_event_append_local(path,p,s,"interrupt",s$active$slot,s$active$attempt,list(reason=reason),v))
    }
    if(action=="audit")for(slot in slots){
        need(s$status[[slot+1L]]=="Recorded","M1_AUDIT","only recorded slots replay")
        need(identical(s$terminal[[slot+1L]],realize(ctx,slot)),
            "M1_REPLAY","record differs from exact same-build recomputation")
    }
    s
}

# L03/U02: one effective contribution per admitted unit. Neither reporting
# nor export re-executes a method or supplies missing numerical operands.
sl_m1_evaluation_cell_local <- function(context,s,sid,indices,key) {
    ir <- context$verified$ir
    reg <- ir$rho
    evaluation <- sl_reg_get(reg,key,"evaluation")$payload
    use <- evaluation$template$operation
    expected <- context$verified$scenarios[[sid]]$evaluations[[sl_key_token(key)]]
    sl_m1_access_local(context,key,"reference_request")
    target <- sl_d_instance_check(reg,expected$truth$identity)
    design <- sl_reg_get(reg,ir$B$D[[1L]],"design")$payload
    if(isTRUE(context$rc1)){
        sl_c3_reference_check(reg,expected$reference,expected$truth$identity)
        truth<-sl_rc1_reference_outcome_local(context$verified,context$profile,expected$truth$identity)
    }else{
        factor <- names(target$context_schema)[[1L]]
        truth <- sl_m1_exact_scalar_local(target$carrier,design$assignments[[sid]][[factor]],factor)
    }
    truth_bits <- truth$payload$items[[1L]]$bits
    reference <- list(target=expected$truth$identity,form="Exact",bits=truth_bits,
        source_sha256=context$plan$identity$source_sha256,use=key)
    reference$sha256 <- sl_w1e4_hash(reference)
    uses <- lapply(seq_along(indices),function(j){
        i <- indices[[j]]
        unit <- if(is.null(context$report_roster))sl_m1_task_local(context$plan,as.integer(i-1L))$unit else
            context$report_roster[[j]]
        if(s$status[[i]]!="Recorded")return(list(unit=unit,status=s$status[[i]],value=NA_real_))
        r <- s$terminal[[i]]$record
        m <- r$methods[[sl_key_token(evaluation$producer)]]
        if(is.null(m))return(list(unit=unit,status="GeneratorUnavailable",value=NA_real_))
        admitted <- m$admission[[evaluation$output]]
        out <- m$outputs[[evaluation$output]]
        sl_w1b_need(identical(admitted$role,expected$estimate) &&
            identical(admitted$unit,unit) && identical(admitted$output_sha256,out$sha256),
            "M1_EVALUATION_CUSTODY","exact role, unit and selected output required")
        val <- NA_real_
        if(admitted$status=="Admitted"){
            if(use!="coverage") val <- sl_m1_numeric_bits_local(out$record$result,"M1_EVALUATION_SCALAR")
            else{
                bits <- out$record$result$outcome$payload
                val <- sl_w1d3_membership(bits$lower_bits,bits$upper_bits,truth_bits)
            }
        }
        list(unit=unit,status=admitted$status,reason=admitted$reason,value=val,
            output_sha256=out$sha256,reference_sha256=reference$sha256)
    })
    values <- vapply(uses,function(x)as.double(x$value),numeric(1))
    declared <- as.integer(length(indices))
    recorded <- as.integer(sum(s$status[indices]=="Recorded"))
    result <- if(use=="coverage")sl_c4_inferential_binary(values,declared,recorded,"coverage")
        else sl_rc3_scalar_reduce_local(evaluation$template,values,sl_a4_unhex(truth_bits),declared,recorded)
    cell <- list(evaluation=key,target=expected$truth$identity,port=expected$estimate$qualifiers$port,
        reference=reference,procedure=sl_reg_get(reg,evaluation$producer,"method")$payload$procedure,
        population="complete_declared_eligible_scenario",declared=declared,eligible=declared,recorded=recorded,
        evaluable=as.integer(sum(!is.na(values))),denominator=result$denominator,
        status=result$status,reason=result$reason,value=result$value,contributions=uses,
        scope="represented_procedure_not_ideal_calibration",uncertainty="NotRequested")
    if(!is.null(result$contribution_values))cell$metric_contributions <- result$contribution_values
    if(!identical(evaluation$template_key$id,sl_i3_path("M1",use))){
        statuses <- vapply(uses,function(u)u$status,character(1))
        cell$cohort <- list(registered=declared,eligible=declared,ineligible=0L,unknown_eligibility=0L,
            recorded=recorded,pending=as.integer(sum(statuses=="Pending")),
            interrupted=as.integer(sum(statuses=="Interrupted")),running=as.integer(sum(statuses=="Running")),
            generator_unavailable=as.integer(sum(statuses=="GeneratorUnavailable")),
            valid_port=as.integer(sum(statuses=="Admitted")),
            scientific_failure=as.integer(sum(statuses=="TerminalScientificFailure")),
            evaluable=as.integer(sum(!is.na(values))),
            denominator_policy="complete_declared_eligible_cohort")
    }
    cell
}

sl_m1_report_local <- function(lifecycle,s) {
    ctx <- lifecycle$context
    h <- ctx$plan$identity
    request <- lifecycle$header$request
    rows <- lapply(h$blocks,function(b){
        indices <- seq.int(b$first_slot,b$last_slot)+1L
        if(!is.null(h$resources)){
            ctx$report_roster<-lapply(indices,function(i)sl_rc2_unit_key_local(ctx$plan,as.integer(i-1L)))
            ctx$report_records<-s$terminal[indices]
            ports<-unlist(lapply(ctx$verified$scenarios[[b$scenario]]$methods,function(m)
                lapply(m$ports,function(p)p$role$qualifiers$port)),recursive=FALSE,use.names=FALSE)
            ctx$report_models<-setNames(lapply(ports,function(p)sl_rc3_affine_model_local(ctx,b$scenario,p)),
                vapply(ports,sl_rc3_port_token_local,character(1)))
        }
        if(!is.null(h$evaluation_profile)){
            ports<-unlist(lapply(ctx$verified$scenarios[[b$scenario]]$methods,function(m)
                lapply(m$ports,function(p)p$role$qualifiers$port)),recursive=FALSE,use.names=FALSE)
            ctx$report_conditional_models<-setNames(lapply(ports,function(p)
                sl_rc3_affine_model_local(ctx,b$scenario,p,conditional_count=TRUE)),
                vapply(ports,sl_rc3_port_token_local,character(1)))
        }
        cells <- list()
        scoped<-list()
        for(k in request$keys){
            reg<-ctx$verified$ir$rho
            e<-sl_reg_get(reg,k,"evaluation")$payload
            token<-sl_key_token(k)
            if(!is.null(e$reference_contract)||isTRUE(e$scientific_scalar)){
                result<-sl_sr_cell_local(ctx,s,b$scenario,indices,e,scoped)
                scoped[[token]]<-result
                cells[token]<-list(result$report)
                next
            }
            if(isTRUE(ctx$rc2)&&e$form=="inferential_metric"){
                cells[token]<-list(sl_inf_metric_local(ctx,s,b$scenario,indices,e))
                next
            }
            if(isTRUE(ctx$rc2)&&(identical(e$method,"paired_inference")||
                identical(e$method,"registered_inferential_mcse"))){
                cells[token]<-list(sl_inf_dependent_local(e,cells))
                next
            }
            if(isTRUE(ctx$rc2)&&e$form=="failure_rate"){
                cells[token]<-list(sl_rc3_failure_cell_local(ctx,s,b$scenario,indices,e))
                next
            }
            if(isTRUE(ctx$rc2)&&e$form!="metric"){
                cell<-sl_rc3_dependent_cell_local(ctx,b$scenario,indices,k,e,cells,request$keys)
                cells[token]<-list(cell)
                next
            }
            structured<-ctx$m2
            if(isTRUE(ctx$rc1)){
                e<-ctx$verified$scenarios[[b$scenario]]$evaluations[[sl_key_token(k)]]
                structured<-identical(e$truth$carrier$kind,"array")
            }
            evaluate <- if(isTRUE(ctx$graph))sl_finite_graph_cell_local else if(structured)
                sl_m2_evaluation_cell_local else sl_m1_evaluation_cell_local
            cells[token]<-list(evaluate(ctx,s,b$scenario,indices,k))
        }
        names(cells) <- request$columns
        list(scenario=b$scenario,declared=b$replications,attempts=sum(s$attempts[indices]),
            status_counts=table(factor(s$status[indices],levels=c("Pending","Running","Interrupted","Recorded"))),
            cells=cells)
    })
    identity <- list(schema=if(isTRUE(ctx$rc2))"SimLang-RC2-report-v1"else if(isTRUE(ctx$rc1))"SimLang-RC1-report-v1"else if(isTRUE(ctx$graph))"SimLang-finite-graph-report-v1"else if(ctx$m2)"SimLang-M2-report-v1"else"SimLang-M1-report-v1",plan_id=ctx$plan$plan_id,source_sha256=h$source_sha256,
        software_manifest_sha256=h$software_manifest_sha256,request=request,prefix_tip=s$tip,sequence=s$sequence,
        receipt_versions=lapply(s$terminal,function(x)x$sha256),rows_sha256=sl_w1e4_hash(rows))
    list(identity=identity,snapshot_id=sl_w1e4_hash(identity),rows=rows)
}

sl_m1_report_entry_local <- function(source,namespace,revision,study,path,m2,l=NULL) {
    if(is.null(l))l <- sl_m1_lifecycle_local(source,namespace,revision,study,m2=m2)
    s <- sl_c5_event_scan_local(path,l$context$plan,l$header,l$validator)
    sl_m1_report_local(l,s)
}

sl_m1_verify_export_local <- function(l,x) {
    sl_i3_fields(x,c("identity","events","report"))
    s <- sl_c5_seal_event_restore_local(x$events,l$header,l$context$plan,l$validator,
        sl_w1g3_apply_local,sl_c5_event_base)
    report <- sl_m1_report_local(l,s)
    expected <- list(schema=if(isTRUE(l$context$graph))"SimLang-finite-graph-export-v1"else if(l$context$m2)"SimLang-M2-export-v1"else"SimLang-M1-export-v1",label=l$header$request$snapshot,
        snapshot_id=report$snapshot_id,event_bytes_sha256=sl_w1e4_hash(x$events))
    sl_w1b_need(identical(x$identity,expected)&&identical(x$report,report),
        "M1_EXPORT_CUSTODY","exact anchored event prefix and report required")
    invisible(s)
}

sl_m1_export_entry_local <- function(source,namespace,revision,study,path,store,m2,l=NULL) {
    if(is.null(l))l <- sl_m1_lifecycle_local(source,namespace,revision,study,m2=m2)
    sl_w1b_need(dir.exists(store)&&dir.exists(path)&&
        !identical(normalizePath(store),normalizePath(path)),"M1_EXPORT_STORE","distinct existing export directory required")
    s <- sl_c5_event_scan_local(path,l$context$plan,l$header,l$validator)
    events <- sl_c5_seal_event_bytes_local(path,s)
    report <- sl_m1_report_local(l,s)
    label <- l$header$request$snapshot
    x <- list(identity=list(schema=if(isTRUE(l$context$graph))"SimLang-finite-graph-export-v1"else if(l$context$m2)"SimLang-M2-export-v1"else"SimLang-M1-export-v1",label=label,snapshot_id=report$snapshot_id,
        event_bytes_sha256=sl_w1e4_hash(events)),events=events,report=report)
    sl_c5_seal_write_local(store,label,x,function(q)sl_m1_verify_export_local(l,q))
}

sl_m1_inspect_entry_local <- function(source,namespace,revision,study,store,anchor,m2,l=NULL) {
    if(is.null(l))l <- sl_m1_lifecycle_local(source,namespace,revision,study,m2=m2)
    x <- sl_c5_seal_read_local(store,anchor,function(q)sl_m1_verify_export_local(l,q))
    x$report
}

sl_m1_execute <- function(source,namespace,revision,study,path,action,slots=NULL,retry=FALSE,reason=NULL)
    sl_m1_execute_local(source,namespace,revision,study,path,action,slots,retry,reason,m2=FALSE)

sl_m1_report <- function(source,namespace,revision,study,path)
    sl_m1_report_entry_local(source,namespace,revision,study,path,m2=FALSE)

sl_m1_export <- function(source,namespace,revision,study,path,store)
    sl_m1_export_entry_local(source,namespace,revision,study,path,store,m2=FALSE)

sl_m1_inspect_export <- function(source,namespace,revision,study,store,anchor)
    sl_m1_inspect_entry_local(source,namespace,revision,study,store,anchor,m2=FALSE)

sl_m2_execute <- function(source,namespace,revision,study,path,action,slots=NULL,retry=FALSE,reason=NULL)
    sl_m1_execute_local(source,namespace,revision,study,path,action,slots,retry,reason,m2=TRUE)

sl_m2_report <- function(source,namespace,revision,study,path)
    sl_m1_report_entry_local(source,namespace,revision,study,path,m2=TRUE)

sl_m2_export <- function(source,namespace,revision,study,path,store)
    sl_m1_export_entry_local(source,namespace,revision,study,path,store,m2=TRUE)

sl_m2_inspect_export <- function(source,namespace,revision,study,store,anchor)
    sl_m1_inspect_entry_local(source,namespace,revision,study,store,anchor,m2=TRUE)
