# W2D3: bounded registered coverage of represented composed intervals.
# Internal admission accepts only source-reconstructed local receipts.
sl_w2d3_admit_local <- function(q,plan,p){
    need <- sl_w1b_need;h <- plan$identity
    k <- sl_5a_int(q$slot,0L,h$declared_units-1L)
    i <- k%/%h$replicates+1L;j <- k%%h$replicates+1L
    s <- p$scenarios[[i]];r <- q$receipt;u <- list(study=p$study,scenario=s$id,replicate=j)
    role <- s$role;reg <- p$registry
    sl_d_role_check(reg,role)
    tc <- sl_d_instance_check(reg,role$identity)
    factor <- names(tc$context_schema)
    need(length(factor)==1L&&identical(role$role,'ConfidenceSet')&&
         identical(role$identity$scope$scenario,s$id)&&
         identical(role$qualifiers$port,sl_i3_canonical(sl_d_port(reg,p$method,h$output)))&&
         identical(role$identity$context[[factor]],sl_i3_canonical(list(kind='decimal',exact=s$design[[factor]]$exact))),
         'COMPOSED_TARGET','aligned source target and confidence role required')
    truth <- sl_d_role(reg,'Truth',role$identity,tc$carrier)
    ref <- sl_d_reference(reg,role$identity,'Exact','source_factor','source_design')
    relation <- sl_d_relation(reg,'covers',role,truth,ref)
    o <- sl_a4_realize(tc$carrier,list(s$design[[factor]]$literal),'literal','source_factor')
    exact <- identical(o$status,'Available')&&length(o$payload$items)==1L&&identical(o$payload$items[[1L]]$relation,'exact')
    address <- sl_5a_address(h$namespace,s$id,j,'data',sl_i3_path(sl_key_token(p$study),h$observed))
    need(identical(q$schema,'SimLang-W2D2-unit-preview-v0.1')&&identical(q$plan_id,plan$plan_id)&&
         identical(q$receipt_sha256,sl_w1e4_hash(r))&&identical(r$unit,u)&&
         identical(r$sample$start$record$request$address,address)&&
         identical(r$sample$start$record$slot,k)&&identical(r$sample$count,s$count)&&
         identical(r$ideal_law_exactness,FALSE),'COMPOSED_CUSTODY','source unit and sampler custody required')
    out <- list(slot=k,unit=u,role=role,truth=truth,reference=ref,relation=relation,
        reference_outcome=o,receipt_sha256=q$receipt_sha256,status='Withheld',
        reason=r$status,membership=NULL,lower_bits=NULL,upper_bits=NULL,
        scope='locally_reconstructed_represented_interval',ideal_law_exactness=FALSE)
    need(r$status %in% c('GeneratorUnavailable','OperationUnavailable','QuantileUnavailable','IntervalUnavailable','ComposedIntervalPreviewAvailable'),'COMPOSED_STATUS','known disposition required')
    if(r$status!='ComposedIntervalPreviewAvailable'){
        need(!identical(r$method$interval$status,'Available'),'COMPOSED_FAILURE','failed receipt cannot carry available interval')
        return(out)
    }
    m <- r$method;ops <- r$operation
    need(identical(r$sample$status,'Available')&&identical(m$unit,u)&&identical(ops$unit,u)&&
         identical(m$role,role)&&identical(m$status,r$status)&&
         identical(ops$operation,p$operation)&&identical(names(ops$ports),names(p$ports))&&
         identical(m$operation_sha256,sl_w1e4_hash(ops))&&identical(names(m$aliases),names(h$aliases)),
         'COMPOSED_OPERATION_CUSTODY','aligned operation and method records required')
    obs <- as.list(vapply(r$sample$payload$items,function(a)a$bits,character(1),USE.NAMES=FALSE))
    need(length(obs)==s$count&&identical(ops$observation_sha256,sl_w1e4_hash(obs)),'COMPOSED_OBSERVATION','operation observation differs from retained sample')
    for(n in names(h$aliases)){
        a <- ops$ports[[h$aliases[[n]]]];b <- m$aliases[[n]]
        need(identical(a$unit,u)&&identical(a$result$status,'Available')&&
             identical(a$port,s$local_ports[[n]]$port)&&identical(a$type,s$local_ports[[n]]$type)&&
             identical(a$result_sha256,sl_w1e4_hash(a$result))&&
             identical(b$port,a$port)&&identical(b$result_sha256,a$result_sha256)&&
             identical(b$information,a$information),'COMPOSED_ALIAS','preserved shared record required')
    }
    z <- m$interval$outcome
    need(identical(m$interval$status,'Available')&&identical(m$quantile$status,'Available')&&
         identical(z$schema,'SimLang-W1C4-interval-preview-v0.1')&&
         identical(z$type,role$carrier)&&identical(z$payload$kind,'closed_interval')&&
         identical(role$qualifiers$representation,'closed_interval'),'COMPOSED_INTERVAL','aligned represented closed interval required')
    out$lower_bits <- z$payload$lower_bits;out$upper_bits <- z$payload$upper_bits
    if(!exact){out$reason <- 'ReferenceUnavailable';return(out)}
    out$membership <- sl_w1d3_membership(out$lower_bits,out$upper_bits,o$payload$items[[1L]]$bits)
    out$status <- 'RegisteredAdmitted';out$reason <- NULL
    out
}
sl_w2d3_reduce_local <- function(v,B,recorded){
    need <- sl_w1b_need
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
         is.integer(recorded)&&length(recorded)==1L&&!is.na(recorded)&&recorded>=0L&&recorded<=B&&
         is.integer(v)&&is.null(attributes(v))&&length(v)==B&&all(is.na(v)|v %in% 0:1)&&
         sum(!is.na(v))<=recorded,'COMPOSED_REDUCTION','aligned binary membership vector required')
    available <- as.integer(sum(!is.na(v)))
    out <- list(operation='coverage',declared=B,recorded=recorded,available=available,
        denominator=NULL,covered=NULL,value=NULL,status='Withheld',
        reason=if(recorded<B)'incomplete_declared_cohort'else'incomplete_admitted_operands',
        mcse=NULL,scope='represented_closed_interval_membership')
    if(available==B){
        out$denominator <- B;out$covered <- as.integer(sum(v));out$value <- out$covered/B
        out$status <- 'Available';out$reason <- NULL
    }
    out
}
sl_w2d3_run <- function(plan,source,profile,namespace,revision,slots){
    need <- sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&
         !anyNA(slots)&&!anyDuplicated(slots),'COMP_BATCH','one to 24 distinct slots required')
    sl_w2d2_plan_check(plan,source,profile,namespace,revision)
    p <- sl_w2d1_contracts(source,profile,namespace,revision);h <- plan$identity;B <- h$replicates
    need(all(slots>=0L&slots<h$declared_units),'COMP_SLOT','declared unit slots required')
    # Materialize the bounded, sorted integer roster before any receipt or
    # snapshot identity is constructed. R serialization v3 can distinguish
    # compact ALTREP sequences from ordinary vectors of identical values.
    ordered <- sort(slots)
    slots <- integer(length(ordered))
    for(j in seq_along(ordered)) slots[[j]] <- ordered[[j]]
    receipts <- lapply(slots,function(k)sl_w2d2_unit_local(plan,p,profile,k))
    admitted <- lapply(receipts,sl_w2d3_admit_local,plan=plan,p=p)
    rows <- list()
    for(i in seq_along(h$scenario_order)){
        sid <- h$scenario_order[[i]];s <- p$scenarios[[i]]
        v <- rep(NA_integer_,B);recorded <- 0L
        for(a in admitted)if(identical(a$unit$scenario,sid)){
            j <- a$slot-(i-1L)*B+1L;recorded <- recorded+1L
            need(j>=1L&&j<=B&&identical(j,a$unit$replicate)&&identical(a$role,s$role),'COMPOSED_REDUCTION_UNIT','exact declared unit and role required')
            if(a$status=='RegisteredAdmitted')v[[j]] <- a$membership
        }
        row <- sl_w2d3_reduce_local(v,B,recorded)
        row$scenario <- sid;row$evaluation <- p$evaluation;row$target <- p$target
        row$confidence_port <- s$role$qualifiers$port
        row$model_reference <- list(value=0.95,scope='ideal_iid_normal_Student_pivot_not_sampler_or_numerical_calibration')
        rows[[sid]] <- row
    }
    complete <- length(receipts)==h$declared_units&&all(vapply(rows,function(x)x$status=='Available',logical(1)))
    identity <- list(plan_id=plan$plan_id,slots=slots,receipt_hashes=lapply(receipts,function(q)q$receipt_sha256),
        admission_sha256=sl_w1e4_hash(admitted),rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W2D3-bounded-snapshot-v0.1',snapshot_id=sl_w1e4_hash(identity),identity=identity,
        status=if(complete)'PerformanceAvailable'else'PerformanceIncomplete',declared=h$declared_units,
        recorded=length(receipts),receipts=receipts,admitted=admitted,rows=rows,
        scope='bounded_in_call_registered_represented_composed_coverage',identity_encoding='local_R_serialization_v3_not_portable',
        ideal_law_exactness=FALSE,dispatch_authorized=FALSE)
}
sl_w2d3_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w2d3_run(plan,source,profile,namespace,revision,slots)),
        'COMPOSED_SNAPSHOT_REPLAY','snapshot differs from source and stream replay')
    invisible(TRUE)
}
