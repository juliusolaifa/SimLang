# Computational plan projections retain authority in the verified common IR.
sl_rc1_plan_contracts_local <- function(verified,rc2=FALSE) {
    operations <- sl_rc1_registry_local(rc2)
    lapply(verified$scenarios,function(s){
        methods <- lapply(s$methods,function(m){
            expressions <- c(m$locals,m$ports)
            result<-list(definition=m$definition,procedure=m$procedure,inputs=m$inputs,
                targets=m$targets,ports=lapply(m$ports,function(p)p$role),
                realizations=lapply(expressions,function(e)
                    if(identical(e$kind,"ConfidenceSet"))list()else
                        sl_rc1_expression_contract_local(e$expression$contract,operations,rc2=rc2)))
            if(!is.null(m$inference))result$inference<-list(procedures=m$inference,
                locals=lapply(m$locals,function(e)list(active=e$active,guard=e$guard)),
                ports=lapply(m$ports,function(e)list(active=e$active,guard=e$guard)))
            result
        })
        shared <- lapply(s$operations,function(op)lapply(op$ports,function(p)
            list(port=p$port,type=p$type,inputs=p$inputs,
                realizations=sl_rc1_expression_contract_local(p$contract,operations,rc2=rc2))))
        targets <- lapply(s$instances,function(i){
            t <- sl_d_target_get(verified$ir$rho,i$key)
            realization <- if(t$class=="hypothesis")list()else if(!is.null(t$exact_vector_expression)){
                realizations <- sl_rc1_expression_contract_local(t$exact_vector_expression,operations,rc2=rc2)
                realizations
            }else if(is.null(t$rc1_expression)){
                a<-sl_b_ungroup(t$definition)
                list(operations[[sl_i3_path("call",a$callee$name)]])
            }else sl_rc1_expression_contract_local(t$rc1_expression,operations)
            list(identity=i,carrier=t$carrier,definition=t$definition,realizations=realization)
        })
        list(methods=methods,shared=shared,observed=s$observed,targets=targets)
    })
}

sl_rc1_reference_outcome_local <- function(verified,profile,identity) {
    target <- sl_d_instance_check(verified$ir$rho,identity)
    if(identical(target$carrier$kind,"array")){
        if(!is.null(target$exact_vector_expression))
            return(sl_rc1_exact_vector_reference_local(target,profile,identity))
        constructed <- sl_c7_structured_target_value_local(target,sl_d_context_values(identity))
        value <- sl_c4_realize(constructed$carrier,lapply(constructed$value$items,function(x)x$literal),
            "literal","rc1-structured-reference",sl_c4_shape(constructed$carrier))
        sl_w1b_need(identical(value$status,"Available") &&
            all(vapply(value$payload$items,function(x)identical(x$relation,"exact"),logical(1))),
            "RC1_REFERENCE","exact represented structured reference required")
        return(value)
    }
    inputs <- sl_d_context_values(identity)
    types <- target$context_schema
    values <- setNames(lapply(names(types),function(n)sl_m1_exact_scalar_local(types[[n]],inputs[[n]],n)),
        names(types))
    base <- sl_e4_start(lapply(types,sl_c_binding,authorized=TRUE),values,profile)
    state <- sl_e4_replay(base,profile)
    result <- sl_e4_core("scenario-reference",profile,state$env,state$store,"rc1-scenario-reference",
        target$definition)
    sl_w1b_need(identical(result$status,"Available") && sl_d4_exact(result),
        "RC1_REFERENCE","exact represented reference required for the bounded bias route")
    v <- sl_m1_numeric_bits_local(result,"RC1_REFERENCE")
    outcome <- sl_a4_realize(target$carrier,list(v),"native","rc1-scenario-reference")
    sl_w1b_need(identical(outcome$status,"Available"),"RC1_TARGET_MEMBERSHIP",
        "reference violates declared target carrier")
    outcome
}

sl_rc1_admit_estimates_local <- function(reg,outputs) {
    lapply(outputs,function(receipt){
        row <- receipt$record
        role <- row$role
        target <- sl_d_instance_check(reg,role$identity)
        sl_w1b_need(identical(role$role,"Estimate"),"RC1_ESTIMATE_ROLE","typed estimate required")
        available <- identical(row$status,"Available")
        reason <- if(available)NULL else if(row$status=="Diagnostic")row$result$outcome$code else
            row$result$outcome$reasons[[1L]]$code
        membership <- "unavailable"
        if(available){
            if(identical(role$carrier$kind,"array")){
                shape <- sl_c4_shape(role$carrier)
                x <- sl_m2_structured_bits_local(row$result,shape)
                membership <- if(target$carrier$domain=="PSD")sl_m2_psd2_local(x,shape)else "satisfied"
            }else{
                x <- sl_m1_numeric_bits_local(row$result,"RC1_ESTIMATE_SCALAR")
                value <- sl_a4_realize(target$carrier,list(x),"native","rc1-estimate-membership")
                membership <- if(identical(value$status,"Available"))"satisfied"else "violated"
            }
            if(membership!="satisfied")reason <- "RC1_TARGET_MEMBERSHIP"
        }
        list(role=role,port=row$port,unit=row$unit,
            status=if(available&&membership=="satisfied")"Admitted"else "Withheld",
            reason=reason,represented_status=row$status,output_sha256=receipt$sha256,
            membership=membership,axes=sl_rc1_target_axes_local(target,role$carrier),scope="typed_represented_estimate",
            ideal_law_exactness=FALSE,calibration="not_established")
    })
}

sl_rc1_shared_sources_local <- function(context,op) {
    # The verified plan selects exactly one source study. Match the operation
    # by its full key and compare span-free definitions before extracting text.
    h <- context$plan$identity
    ds <- Filter(function(d)identical(d$tag,"study_declaration")&&identical(
        sl_key("study",sl_i3_path(h$namespace,"module",d$name),h$revision),h$study),context$ast)
    selected <- Filter(function(d)identical(d$tag,"operation")&&identical(
        sl_key("operation",sl_i3_path(sl_i3_path(h$namespace,"study",ds[[1L]]$name),
            "operation",d$name),h$revision),op$owner),ds[[1L]]$body)
    sl_w1b_need(length(selected)==1L && identical(
        sl_i3_canonical(lapply(selected[[1L]]$body,sl_ast_payload)),
        sl_i3_canonical(unname(lapply(op$ports,function(p)p$syntax)))),
        "RC1_SHARED_SOURCE","exact source definition for shared operation required")
    setNames(lapply(selected[[1L]]$body,function(s)sl_5d_text(context$text,s$expression)),names(op$ports))
}

sl_rc1_shared_access_local <- function(context,key,kind,name) {
    sl_m1_access_local(context,key,kind,name)
    node <- sl_i3_path(sl_key_token(key),kind,name)
    entry <- context$verified$access[[node]]
    if(is.null(entry$access))
        list(status="authorized",oracle=FALSE,information=NULL)
    else entry$access
}

sl_rc1_shared_realize_local <- function(context,task,x,observation_sha256,observation=NULL) {
    s <- context$verified$scenarios[[task$unit$scenario]]
    h <- context$plan$identity
    design <- sl_reg_get(context$verified$ir$rho,context$verified$ir$B$D[[1L]],"design")$payload
    lapply(s$operations,function(op){
        sources <- sl_rc1_shared_sources_local(context,op)
        rows <- sl_c5_producer_records_local(task$unit,op$ports,sources,
            function(p)sl_rc1_shared_access_local(context,op$owner,"port",p$port$output),
            function(name,source){
                p <- op$ports[[name]]
                bindings <- lapply(p$inputs,function(a)sl_c_binding(a$type,authorized=TRUE))
                inputs <- lapply(p$inputs,function(a){
                    if(a$form=="context")return(sl_m1_exact_scalar_local(a$type,
                        design$assignments[[task$unit$scenario]][[a$name]],a$name))
                    if(!is.null(observation))return(sl_rc2_observed_operand_local(context,
                        observation,h$generator,a$name,a$type))
                    sl_w1b_need(identical(task$port$output,a$name)&&identical(task$port$producer,h$generator),
                        "RC1_SHARED_OBSERVATION","exact released observation required")
                    sl_a4_realize(a$type,as.list(x),"native",a$name,sl_c4_shape(a$type))
                })
                if(!is.null(observation)){
                    values <- Map(function(a,b)if(identical(a$form,"context"))sl_e4_input(b,a$type)else b,
                        p$inputs,inputs)
                    r <- sl_e4_core(source,context$profile,bindings,values,paste0("operation:",name),rc2=TRUE,dimensions=lapply(Filter(function(a)a$form=="context",p$inputs),
                          function(a)sl_b_dim_binding(a$type$domain,design$assignments[[task$unit$scenario]][[a$name]],TRUE)))
                }else{
                    base <- sl_e4_start(bindings,inputs,context$profile)
                    state <- sl_e4_replay(base,context$profile)
                    r <- sl_w1c4_core(base,state,source,context$profile,paste0("operation:",name))
                }
                if(identical(r$status,"Diagnostic"))r <- sl_e4_record(
                    sl_a4_unavailable(p$type,"RC1_SHARED_DIAGNOSTIC",
                        sl_a4_provenance(name,"shared_producer"),r$outcome$code))
                r
            })
        record <- list(unit=task$unit,operation=op$owner,ports=rows,
            plan_id=task$plan_id,observation_sha256=observation_sha256)
        list(record=record,sha256=sl_w1e4_hash(record))
    })
}

sl_rc1_shared_read_local <- function(context,task,key,name,binding,shared,observation_sha256) {
    actual <- binding$actual$source
    token <- sl_key_token(actual$owner)
    recorded <- shared[[token]]
    r <- recorded$record
    sl_w1b_need(!is.null(r) && identical(recorded$sha256,sl_w1e4_hash(r)) &&
        identical(r$unit,task$unit)&&identical(r$plan_id,task$plan_id)&&
        identical(r$observation_sha256,observation_sha256),
        "RC1_SHARED_CUSTODY","same-plan effective shared producer and observation required")
    op <- context$verified$scenarios[[task$unit$scenario]]$operations[[token]]
    port <- op$ports[[actual$name]]
    row <- sl_c5_producer_read_local(r,task$unit,op$owner,op$ports,
        sl_rc1_shared_sources_local(context,op),actual$name,port,
        sl_rc1_shared_access_local(context,key,"input",name))
    sl_w1b_need(identical(row$type,binding$expected),"RC1_SHARED_CARRIER","exact shared input type required")
    list(result=row$result,link=list(port=row$port,producer_sha256=recorded$sha256,
        result_sha256=row$result_sha256))
}

sl_rc1_session_local <- function(context,task,key,m,x,observation_sha256,shared) {
    bindings <- lapply(m$inputs,function(b)sl_c_binding(b$expected,authorized=TRUE))
    values <- list()
    computed <- list()
    for(n in names(m$inputs)){
        b <- m$inputs[[n]]
        a <- b$actual$source
        sl_m1_access_local(context,key,"input",n)
        if(a$form=="operation"){
            computed[[n]] <- sl_rc1_shared_read_local(context,task,key,n,b,shared,observation_sha256)
        }else if(a$form %in% c("context","literal")){
            values[[n]] <- sl_m1_exact_scalar_local(b$expected,b$actual$value,n)
        }else{
            sl_w1b_need(identical(a$form,"observed") && identical(a$owner,task$port$producer) &&
                identical(a$name,task$port$output),"RC1_OBSERVED_PORT","exact authenticated observation required")
            values[[n]] <- sl_a4_realize(b$expected,as.list(x),"native",paste0("observed-",n),
                sl_c4_shape(b$expected))
            sl_w1b_need(identical(values[[n]]$status,"Available"),"RC1_OBSERVED_VALUE","valid observation required")
        }
    }
    base <- sl_e4_start(bindings,values,context$profile)
    state <- sl_e4_replay(base,context$profile)
    # Retain the producer's actual represented outcome and its exactness.
    for(n in names(computed))state$store[[n]] <- computed[[n]]$result
    list(base=base,state=state,links=lapply(computed,function(a)a$link))
}

sl_rc1_lifecycle_local <- function(source,namespace,revision,study=NULL,store=NULL,snapshot_label=NULL) {
    ctx <- sl_m1_context_local(source,namespace,revision,study,rc1=TRUE)
    selected <- Filter(function(d)identical(d$tag,"study_declaration") && identical(
        sl_key("study",sl_i3_path(namespace,"module",d$name),revision),ctx$verified$ir$s),ctx$ast)[[1L]]
    request <- sl_m1_requests_local(ctx,selected$name)
    if(!is.null(store)||!is.null(snapshot_label)){
        sl_w1b_need(identical(store,request$store)&&identical(snapshot_label,request$snapshot),
            "RC1_REQUEST_CUSTODY","declared store label and snapshot must match exact source requests")
    }
    header <- sl_w1g3_header(ctx$plan)
    header$schema <- "SimLang-RC1-ledger-v1"
    header$retention <- "full_bounded_represented_evidence"
    header$request <- request
    list(context=ctx,header=header,validator=function(receipt,plan,slot){
        sl_w1b_need(identical(plan$plan_id,ctx$plan$plan_id),"RC1_LEDGER_PLAN","exact plan required")
        sl_m1_unit_check_local(ctx,slot,receipt)
    })
}

sl_rc1_shared_check_local <- function(context,task,shared,observation_sha256) {
    ops <- context$verified$scenarios[[task$unit$scenario]]$operations
    sl_w1b_need(identical(names(shared),names(ops)),"RC1_SHARED_CUSTODY",
        "exact declared operation inventory required")
    for(token in names(ops)){
        op <- ops[[token]]
        x <- shared[[token]]
        r <- x$record
        sl_w1b_need(identical(x$sha256,sl_w1e4_hash(r)) &&
            identical(r$plan_id,task$plan_id)&&identical(r$observation_sha256,observation_sha256),
            "RC1_SHARED_CUSTODY","exact effective shared record required")
        sources <- sl_rc1_shared_sources_local(context,op)
        for(n in names(op$ports))
            sl_c5_producer_read_local(r,task$unit,op$owner,op$ports,sources,n,op$ports[[n]],
                sl_rc1_shared_access_local(context,op$owner,"port",n))
    }
    invisible(TRUE)
}

sl_rc1_public_lifecycle_local <- function(source,execute_source,report_source,namespace,revision,
    store,snapshot_label,metadata,checkpoint_anchor,capability="common_scientific",resources=NULL,evaluation_profile=NULL) {
    sl_w1b_need(is.raw(source)&&is.null(attributes(source))&&
        is.null(execute_source)&&is.null(report_source)&&is.null(metadata)&&is.null(checkpoint_anchor),
        "RC1_PUBLIC_REQUEST","embedded raw source requests and source-derived metadata required")
    sl_i3_id(store)
    sl_i3_id(snapshot_label)
    sl_sr_profile_local(evaluation_profile,capability)
    if(!is.null(resources)||!is.null(evaluation_profile)){
        sl_rc2_resources_local(resources,capability)
        return(sl_rc2_lifecycle_local(source,namespace,revision,store=store,snapshot_label=snapshot_label,
            resources=resources,evaluation_profile=evaluation_profile))
    }
    lifecycle<-if(identical(capability,"common_probability"))sl_rc2_lifecycle_local else sl_rc1_lifecycle_local
    lifecycle(source,namespace,revision,store=store,snapshot_label=snapshot_label)
}
