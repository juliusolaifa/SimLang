# W4D2: compact local scientific receipts, not external evidence admission.
# Native bootstrap arrays and Student intermediate interpreter traces are transient.
sl_w4d2_context_local <- function(plan,source,profile,namespace,revision){
    sl_w4d1_check(plan,source,profile,namespace,revision)
    switch(plan$identity$capability,nested_bootstrap=sl_w4b1_contracts(source,profile,namespace,revision),
        sequential_precision=sl_w4c1_contracts(source,profile,namespace,revision))
}
sl_w4d2_native_local <- function(plan,p,profile,slot){
    switch(plan$identity$capability,nested_bootstrap=sl_w4b3_unit_local(plan$native,p,slot),
        sequential_precision=sl_w4c4_unit_local(plan$native,p,profile,slot))
}
sl_w4d2_compact_local <- function(plan,p,task,q){
    need<-sl_w1b_need;h<-plan$identity;u<-task$identity;k<-u$slot;cap<-h$capability
    sc<-p$scenarios[[k%/%h$roster_per_scenario+1L]]
    unit<-list(study=h$study,scenario=u$selector$scenario,replicate=u$selector$replicate)
    need(identical(task,sl_w4d1_task_local(plan,k))&&identical(q$slot,k)&&identical(q$plan_id,h$native_plan_id)&&
        identical(unit$scenario,sc$id),'W4_COMPACT_CUSTODY','aligned local task required')
    nested<-cap=='nested_bootstrap'
    if(nested){
        g<-q$generation;r<-g$receipt;a<-q$contribution
        need(identical(q$schema,'SimLang-W4B3-unit-v0.1')&&identical(g$plan_id,h$native_plan_id)&&identical(g$slot,k)&&
            identical(g$receipt_sha256,sl_w1e4_hash(r))&&identical(q$contribution_sha256,sl_w1e4_hash(a))&&
            identical(a$generation_sha256,g$receipt_sha256)&&identical(r$unit,unit)&&identical(a$unit,unit)&&
            identical(a$role,sc$role)&&identical(a$target,u$target)&&identical(a$port,u$port)&&!a$scientific_admission&&!a$ideal_law_exactness,
            'W4_COMPACT_BOOT','aligned local bootstrap receipt required')
        state<-a$state;reason<-a$reason;ref<-a$reference;ci<-a$interval
        lower<-ci$lower_bits;upper<-ci$upper_bits;truth<-ref$bits;membership<-a$membership
        obs_hash<-r$observation_sha256;method_hash<-if(is.null(ci))NULL else sl_w1e4_hash(ci)
        z<-r$resampling;st<-u$streams[[2L]]
        if(is.null(z)){
            need(r$sample$status=='Unavailable'&&is.null(ci),'W4_COMPACT_INNER','no resampling after unavailable data')
            inner<-list(status='NotStarted',primitive_steps=0L,resampling_sha256=NULL,indices_sha256=NULL,
                means_sha256=NULL,completed_means=0L,failed_indices=NULL,rounded_means=NULL)
        }else{
            need(identical(z$start$record,st$record)&&identical(z$cursor$record,st$record)&&
                identical(z$start$used,0L)&&identical(z$cursor$used,st$record$request$budget)&&
                identical(z$primitive_steps,st$record$request$budget)&&identical(z$shape,st$shape)&&
                identical(z$procedure_sha256,sl_w1e4_hash(sc$procedure))&&
                z$status %in% c('Available','Unresolved'),'W4_COMPACT_INNER','exact reserved nested consumption required')
            sl_c5_reserved_ledger_check(z$chunks,sc$procedure$inner_replicates,sc$count,
                sc$procedure$randomization$attempts_per_index,st$record$request$budget,z$failed_count)
            need(if(z$status=='Available')identical(z$indices_sha256,sl_w1e4_hash(z$indices))&&length(z$indices)==999L*sc$count&&z$failed_count==0L
                else is.null(z$indices)&&is.null(ci)&&z$failed_count>0L,'W4_COMPACT_INDICES','complete or explicitly unresolved nested payload required')
            inner<-list(status=z$status,primitive_steps=z$primitive_steps,resampling_sha256=sl_w1e4_hash(z),
                indices_sha256=z$indices_sha256,means_sha256=if(is.null(ci$inner$means))NULL else sl_w1e4_hash(ci$inner$means),
                completed_means=if(is.null(ci))0L else ci$inner$completed,failed_indices=z$failed_count,rounded_means=ci$inner$rounded_count)
        }
        inner<-c(inner,list(declared_means=999L,ranks=sc$procedure$ranks,procedure_sha256=sl_w1e4_hash(sc$procedure)))
    }else{
        r<-q$receipt
        need(identical(q$receipt_sha256,sl_w1e4_hash(r))&&identical(r$unit,unit),'W4_COMPACT_STUDENT','aligned local Student receipt required')
        state<-sl_w4c4_disposition_local(plan$native,p,q,unit$scenario,unit$replicate)
        reason<-r$reason;ref<-r$reference;ci<-r$method$interval$outcome$payload
        lower<-ci$lower_bits;upper<-ci$upper_bits
        truth<-if(identical(ref$status,'ExactRepresentedReference'))ref$outcome$payload$items[[1L]]$bits else NULL
        membership<-r$membership$membership
        obs_hash<-if(r$sample$status=='Available')sl_w1e4_hash(r$sample$payload)else NULL
        method_hash<-if(is.null(r$method))NULL else sl_w1e4_hash(r$method)
        inner<-NULL
    }
    st<-u$streams[[1L]];sample<-r$sample
    stream<-c(sl_fixed_compact_stream_local(sample,st),list(shape=st$shape,algorithm=st$algorithm))
    need(identical(sample$algorithm,st$algorithm)&&
        if(sample$status=='Available')identical(sample$payload$shape,st$shape)else is.null(sample$payload),
        'W4_COMPACT_SAMPLE','aligned scalar sample required')
    streams<-list(stream)
    if(nested){
        st<-u$streams[[2L]]
        streams[[2L]]<-list(component=st$component,visibility=st$visibility,slot=st$record$slot,count=st$count,
            primitive_steps=inner$primitive_steps,status=inner$status,code=if(is.null(z))NULL else z$code,
            sample_sha256=inner$resampling_sha256,shape=st$shape,algorithm=st$algorithm)
    }
    e<-list(target_sha256=sl_w1e4_hash(sc$truth$identity),port=sc$role$qualifiers$port,role_sha256=sl_w1e4_hash(sc$role),
        evaluations=h$evaluations,state=state,reason=reason,lower_bits=lower,upper_bits=upper,truth_bits=truth,membership=membership,
        reference_status=if(is.null(ref))NULL else ref$status,reference_sha256=if(is.null(ref))NULL else sl_w1e4_hash(ref),
        observation_sha256=obs_hash,method_sha256=method_hash,inner=inner)
    out<-list(schema='SimLang-W4D2-compact-receipt-v0.1',plan_id=plan$plan_id,task_id=task$task_id,native_plan_id=h$native_plan_id,
        slot=k,unit=unit,capability=cap,streams=streams,evidence=e,native_receipt_sha256=sl_w1e4_hash(q),
        ideal_law_exactness=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
    result<-list(record=out,sha256=sl_w1e4_hash(out))
    sl_w4d2_validate_local(result,plan,k,p);result
}
# Structural validation for trusted local receipts. Replay is separate.
sl_w4d2_validate_local <- function(x,plan,slot,p){
    fields<-sl_5a_fields;dig<-sl_w1g3_digest_ok;bits<-sl_w2g2_bits_local
    ok<-function(v)sl_w1b_need(v,'W4_COMPACT_STRUCTURE','compact receipt identity or operand mismatch')
    optdig<-function(v)is.null(v)||dig(v)
    fields(x,c('record','sha256'));z<-x$record
    fields(z,c('schema','plan_id','task_id','native_plan_id','slot','unit','capability','streams','evidence','native_receipt_sha256','ideal_law_exactness','scientific_admission','dispatch_authorized'))
    h<-plan$identity;t<-sl_w4d1_task_local(plan,slot);u<-t$identity;sc<-p$scenarios[[slot%/%h$roster_per_scenario+1L]]
    nested<-h$capability=='nested_bootstrap'
    ok(identical(x$sha256,sl_w1e4_hash(z))&&identical(z$schema,'SimLang-W4D2-compact-receipt-v0.1')&&
        identical(z$plan_id,plan$plan_id)&&identical(z$task_id,t$task_id)&&identical(z$native_plan_id,h$native_plan_id)&&
        identical(z$slot,slot)&&identical(z$capability,h$capability)&&identical(z$unit,list(study=h$study,scenario=u$selector$scenario,replicate=u$selector$replicate))&&
        dig(z$native_receipt_sha256)&&identical(z$ideal_law_exactness,FALSE)&&identical(z$scientific_admission,FALSE)&&identical(z$dispatch_authorized,FALSE))
    sl_5a_seq(z$streams);ok(length(z$streams)==length(u$streams))
    for(j in seq_along(z$streams)){
        a<-z$streams[[j]];b<-u$streams[[j]]
        fields(a,c('component','visibility','slot','count','primitive_steps','status','code','sample_sha256','shape','algorithm'))
        ok(identical(a$component,b$component)&&identical(a$visibility,b$visibility)&&identical(a$slot,b$record$slot)&&
            identical(a$count,b$count)&&identical(a$shape,b$shape)&&identical(a$algorithm,b$algorithm))
        if(j==1L)ok(a$status %in% c('Available','Unavailable')&&dig(a$sample_sha256)&&identical(a$primitive_steps,b$record$request$budget))
        else if(a$status=='NotStarted')ok(z$streams[[1L]]$status=='Unavailable'&&identical(a$primitive_steps,0L)&&is.null(a$sample_sha256))
        else ok(a$status %in% c('Available','Unresolved')&&z$streams[[1L]]$status=='Available'&&dig(a$sample_sha256)&&identical(a$primitive_steps,b$record$request$budget))
    }
    e<-z$evidence
    fields(e,c('target_sha256','port','role_sha256','evaluations','state','reason','lower_bits','upper_bits','truth_bits','membership','reference_status','reference_sha256','observation_sha256','method_sha256','inner'))
    ok(identical(e$target_sha256,sl_w1e4_hash(sc$truth$identity))&&identical(e$port,sc$role$qualifiers$port)&&
        identical(e$role_sha256,sl_w1e4_hash(sc$role))&&identical(e$evaluations,h$evaluations)&&
        e$state %in% c('Covered','Uncovered','Unresolved','ValidReferenceUnavailable')&&
        optdig(e$reference_sha256)&&optdig(e$observation_sha256)&&optdig(e$method_sha256))
    generated<-z$streams[[1L]]$status=='Available'
    ok(identical(generated,!is.null(e$observation_sha256)))
    valid<-e$state %in% c('Covered','Uncovered','ValidReferenceUnavailable')
    if(valid){
        ok(generated&&dig(e$method_sha256)&&dig(e$reference_sha256)&&bits(e$lower_bits)<=bits(e$upper_bits))
        tc<-sl_d_instance_check(p$registry,sc$truth$identity)
        o<-sl_a4_realize(tc$carrier,list(sc$design[[sc$reference_factor]]$literal),'literal','source_factor')
        exact<-identical(o$status,'Available')&&length(o$payload$items)==1L&&identical(o$payload$items[[1L]]$relation,'exact')
        if(exact){
            ok(identical(e$reference_status,'ExactRepresentedReference')&&identical(e$truth_bits,o$payload$items[[1L]]$bits)&&
                identical(e$membership,sl_w1d3_membership(e$lower_bits,e$upper_bits,e$truth_bits))&&
                identical(e$state,if(e$membership==1L)'Covered'else'Uncovered')&&is.null(e$reason))
        }else ok(e$state=='ValidReferenceUnavailable'&&identical(e$reference_status,'ReferenceUnavailable')&&is.null(e$truth_bits)&&is.null(e$membership))
    }else ok(is.null(e$lower_bits)&&is.null(e$upper_bits)&&is.null(e$membership)&&is.null(e$truth_bits))
    if(nested){
        a<-e$inner;b<-z$streams[[2L]]
        fields(a,c('status','primitive_steps','resampling_sha256','indices_sha256','means_sha256','completed_means','failed_indices','rounded_means','declared_means','ranks','procedure_sha256'))
        ok(identical(a$status,b$status)&&identical(a$primitive_steps,b$primitive_steps)&&identical(a$resampling_sha256,b$sample_sha256)&&
            identical(a$declared_means,999L)&&identical(a$ranks,sc$procedure$ranks)&&identical(a$procedure_sha256,sl_w1e4_hash(sc$procedure)))
        sl_5a_int(a$completed_means,0L,999L)
        if(a$status=='Available'){
            ok(dig(a$indices_sha256)&&identical(a$failed_indices,0L))
            sl_5a_int(a$rounded_means,0L,a$completed_means)
            ok(if(a$completed_means==999L)valid&&dig(a$means_sha256)else !valid&&is.null(a$means_sha256))
        }else{
            ok(!valid&&a$completed_means==0L&&is.null(a$indices_sha256)&&is.null(a$means_sha256)&&is.null(a$rounded_means))
            if(a$status=='NotStarted')ok(is.null(a$failed_indices))else sl_5a_int(a$failed_indices,1L,999L*sc$count)
        }
    }else ok(is.null(e$inner))
    invisible(TRUE)
}
sl_w4d2_core_local <- function(plan,p,profile,slot){
    t<-sl_w4d1_task_local(plan,slot);q<-sl_w4d2_native_local(plan,p,profile,slot)
    sl_w4d2_compact_local(plan,p,t,q)
}
# Qualification/audit projection only. Does not authorize arbitrary adaptive execution.
sl_w4d2_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'W4_EXEC_BATCH','one to 24 distinct integer slots required')
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision)
    sl_w1b_need(all(slots>=0L&slots<plan$identity$declared_units),'W4_EXEC_SLOT','registered prospective slots required')
    lapply(slots,function(k)sl_w4d2_core_local(plan,p,profile,k))
}
sl_w4d2_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w4d2_execute(plan,source,profile,namespace,revision,slots)),
        'W4_EXEC_REPLAY','compact evidence differs from source and stream replay')
    invisible(TRUE)
}
