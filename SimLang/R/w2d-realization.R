# W2D2: bounded source-reconstructed shared deterministic operation realization.
# Preserve computed records in ephemeral interpreter store; no exact rebinding.
sl_w2d2_plan <- function(source,profile,namespace,revision){
    p <- sl_w2d1_contracts(source,profile,namespace,revision);need <- sl_w1b_need
    ds <- sl_parse(source,profile,'module')$tree$declarations[[1L]]$body
    block <- function(t)Filter(function(x)x$tag==t,ds)[[1L]]
    g <- block('generate')$body[[1L]]; n <- g$count$name
    fs <- Filter(function(x)x$tag=='binding',block('design')$body)
    types <- setNames(lapply(fs,function(x)sl_b_type(x$type)),vapply(fs,function(x)x$name,character(1)))
    op <- block('operation');m <- block('inline_method')
    text <- rawToChar(source);Encoding(text)<-'UTF-8'
    expr <- function(x)sl_5d_text(text,x$expression)
    laws <- lapply(p$scenarios,function(s){
        env <- list();inputs <- list()
        for(k in names(types)){
            t <- types[[k]]
            o <- sl_a4_realize(t,list(s$design[[k]]$literal),'literal',paste0('factor:',k))
            need(o$status=='Available'&&identical(o$payload$items[[1L]]$relation,'exact'),'COMP_FACTOR_REALIZATION','exact represented factors required')
            env[[k]] <- sl_c_binding(t,authorized=TRUE);inputs[[k]] <- o
        }
        law <- sl_5c_plan(sl_e4_start(env,inputs,profile),sl_5d_text(text,g$law),profile)
        need(identical(law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&identical(law$steps_per_sample,2L)&&s$count<=50000L,'COMP_SAMPLER','fixed Normal sampling profile required')
        list(scenario=s$id,count=s$count,law=law)
    })
    ids <- vapply(p$scenarios,function(s)s$id,character(1),USE.NAMES=FALSE)
    B <- p$replication$replicates; total <- as.integer(length(ids)*B)
    ops <- setNames(lapply(op$body,expr),vapply(op$body,function(x)x$name,character(1)))
    aliases <- setNames(lapply(m$body[1:2],function(x)sl_b_ungroup(x$expression)$name),vapply(m$body[1:2],function(x)x$name,character(1)))
    h <- list(schema='SimLang-W2D2-plan-v0.1',study=p$study,source_sha256=p$source_sha256,
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        namespace=namespace,revision=revision,scenario_order=ids,replicates=B,declared_units=total,
        config=sl_5a_config(namespace,p$replication$seed,total),laws=laws,
        observed=g$name,public_count=n,operation_sources=ops,aliases=aliases,
        quantile_name=m$body[[3L]]$name,quantile_source=expr(m$body[[3L]]),
        interval_source=expr(m$body[[4L]]),output=m$body[[4L]]$name,
        allocation='scenario_then_replication_r1')
    list(identity=h,plan_id=sl_w1e4_hash(h),status='ProspectiveCompleteRoster',scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w2d2_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w2d2_plan(source,profile,namespace,revision)),'COMP_PLAN_REPLAY','source plan differs from replay')
    invisible(TRUE)
}
# Evaluate each declared operation port exactly once in the observed-only
# session. Alias the original typed result records, never native re-realize them.
sl_w2d2_operations_local <- function(p,s,h,unit,x,profile){
    need <- sl_w1b_need
    need(is.double(x)&&is.null(attributes(x))&&length(x)==s$count&&all(is.finite(x)),'COMP_SAMPLE','finite observed vector required')
    t <- sl_c_type('Real',list(sl_c_dim(s$count)))
    env <- setNames(list(sl_c_binding(t,authorized=TRUE)),h$observed)
    inputs <- setNames(list(sl_a4_realize(t,as.list(x),'native',h$observed,s$count)),h$observed)
    base <- sl_e4_start(env,inputs,profile);state <- sl_e4_replay(base,profile)
    rows <- list()
    for(k in names(h$operation_sources)){
        port <- p$ports[[k]]
        ac <- sl_e_check_access(p$analysis,p$policy,port$node)
        need(identical(ac$status,'authorized')&&!ac$oracle,'COMP_ACCESS','operation information not authorized')
        r <- sl_w1c4_core(base,state,h$operation_sources[[k]],profile,paste0('operation:',k))
        if(r$status=='Available')need(identical(r$outcome$type,port$type),'COMP_PORT_TYPE','realized port carrier mismatch')
        rows[[k]] <- list(unit=unit,port=port$port,type=port$type,source=h$operation_sources[[k]],
            information=ac$information,result=r,result_sha256=sl_w1e4_hash(r))
    }
    list(unit=unit,operation=p$operation,ports=rows,observation_sha256=sl_w1e4_hash(as.list(vapply(x,sl_a4_hex,character(1),USE.NAMES=FALSE))),
         scope='represented_observation_single_operation_realization',ideal_law_exactness=FALSE)
}
sl_w2d2_method_local <- function(p,s,h,unit,ops,profile){
    need <- sl_w1b_need
    need(identical(ops$unit,unit)&&identical(ops$operation,p$operation)&&identical(names(ops$ports),names(p$ports)),
        'COMP_OPERATION_CUSTODY','same unit and exact operation inventory required')
    n <- h$public_count;t <- sl_c_type('PositiveInteger')
    z <- sl_a4_realize(t,list(s$design[[n]]$literal),'literal',paste0('public:',n))
    need(z$status=='Available'&&identical(z$payload$items[[1L]]$relation,'exact'),'COMP_PUBLIC','exact public count required')
    base <- sl_e4_start(setNames(list(sl_c_binding(t,authorized=TRUE)),n),setNames(list(z),n),profile)
    state <- sl_e4_replay(base,profile)
    out <- list(unit=unit,role=s$role,operation_sha256=sl_w1e4_hash(ops),aliases=list(),quantile=NULL,interval=NULL,status='OperationUnavailable',scientific_admission=FALSE)
    for(k in names(h$aliases)){
        name <- h$aliases[[k]];a <- ops$ports[[name]];port <- p$ports[[name]]
        ac <- sl_e_check_access(p$analysis,p$policy,p$method_nodes[[k]]$node)
        need(identical(a$unit,unit)&&identical(a$port,port$port)&&identical(a$type,port$type)&&
             identical(a$result_sha256,sl_w1e4_hash(a$result))&&identical(ac$status,'authorized')&&!ac$oracle&&
             identical(a$information$sources,ac$information$sources)&&identical(a$port,s$local_ports[[k]]$port),
             'COMP_ALIAS_CUSTODY','aligned source operation record required')
        out$aliases[[k]] <- list(port=a$port,result_sha256=a$result_sha256,information=a$information)
        if(a$result$status!='Available')return(out)
        state <- sl_w1c4_add(state,k,a$result)
    }
    ac <- sl_e_check_access(p$analysis,p$policy,p$method_nodes[[h$quantile_name]]$node)
    need(identical(ac$status,'authorized')&&!ac$oracle,'COMP_ACCESS','quantile information not authorized')
    q <- sl_w1c4_core(base,state,h$quantile_source,profile,'student-quantile')
    out$quantile <- q
    if(q$status!='Available'){out$status <- 'QuantileUnavailable';return(out)}
    state <- sl_w1c4_add(state,h$quantile_name,q)
    ac <- sl_e_check_access(p$analysis,p$policy,p$method_nodes[[h$output]]$node)
    need(identical(ac$status,'authorized')&&!ac$oracle,'COMP_ACCESS','interval information not authorized')
    r <- sl_w1c4_core(base,state,h$interval_source,profile,'student-interval')
    out$interval <- r
    out$status <- if(r$status=='Available')'ComposedIntervalPreviewAvailable'else'IntervalUnavailable'
    out
}
sl_w2d2_unit_local <- function(plan,p,profile,slot){
    h <- plan$identity;need <- sl_w1b_need
    slot <- sl_5a_int(slot,0L,h$declared_units-1L)
    i <- slot%/%h$replicates+1L;j <- slot%%h$replicates+1L
    s <- p$scenarios[[i]];l <- h$laws[[i]]
    need(identical(l$scenario,s$id)&&identical(l$count,s$count),'COMP_PLAN_ALIGN','scenario alignment required')
    u <- list(study=p$study,scenario=s$id,replicate=j)
    a <- sl_5a_address(h$namespace,s$id,j,'data',sl_i3_path(sl_key_token(p$study),h$observed))
    rec <- sl_5a_record(sl_5a_request(a,l$law$contract,as.integer(2L*s$count)),slot)
    c <- sl_5b_at(h$config,rec,0L);b <- sl_5b_draw_local(c,rec$request$budget)
    need(identical(b$cursor$record,rec)&&identical(b$cursor$used,rec$request$budget)&&identical(b$primitive_steps,rec$request$budget),'COMP_STEPS','fixed primitive consumption required')
    sample <- sl_5c_sample_local(c,l$law,s$count,rec$request$budget,b)
    r <- list(unit=u,sample=sample,operation=NULL,method=NULL,status='GeneratorUnavailable',ideal_law_exactness=FALSE,scientific_admission=FALSE,aggregation_authorized=FALSE)
    if(sample$status=='Available'){
        need(identical(sample$payload$shape,list(s$count))&&length(sample$payload$items)==s$count,'COMP_SAMPLE','sample shape mismatch')
        x <- vapply(sample$payload$items,function(q){
            v <- sl_a4_unhex(q$bits)
            need(identical(q$kind,'binary64')&&is.finite(v)&&identical(sl_a4_hex(v),q$bits),'COMP_SAMPLE','canonical represented observation required');v
        },numeric(1),USE.NAMES=FALSE)
        r$operation <- sl_w2d2_operations_local(p,s,h,u,x,profile)
        r$method <- sl_w2d2_method_local(p,s,h,u,r$operation,profile)
        r$status <- r$method$status
    }
    list(schema='SimLang-W2D2-unit-preview-v0.1',plan_id=plan$plan_id,slot=slot,receipt=r,receipt_sha256=sl_w1e4_hash(r))
}
sl_w2d2_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),'COMP_BATCH','one to 24 distinct slots required')
    sl_w2d2_plan_check(plan,source,profile,namespace,revision)
    p <- sl_w2d1_contracts(source,profile,namespace,revision)
    lapply(slots,function(k)sl_w2d2_unit_local(plan,p,profile,k))
}
sl_w2d2_check <- function(receipts,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(receipts,sl_w2d2_execute(plan,source,profile,namespace,revision,slots)),'COMP_UNIT_REPLAY','composed receipts differ from replay')
    invisible(TRUE)
}
