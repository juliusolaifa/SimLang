# W3E2: compact scientific evidence for locally reconstructed native tasks.
# Full native arrays and receipts are transient. A hash is a replay identity,
# not authentication or a guarantee of external scientific admission.
sl_w3e2_context_local <- function(plan,source,profile,namespace,revision){
    sl_w3e1_check(plan,source,profile,namespace,revision)
    switch(plan$identity$capability,
        quadratic=sl_w3b1_contracts(source,profile,namespace,revision),
        support_recovery=sl_w3c1_contracts(source,profile,namespace,revision),
        regression_comparison=sl_w3d1_contracts(source,profile,namespace,revision))
}
sl_w3e2_native_local <- function(plan,p,profile,slot){
    switch(plan$identity$capability,
        quadratic=sl_w3b3_unit_local(plan$native,p,profile,slot),
        support_recovery=sl_w3c4_unit_local(plan$native,p,profile,slot),
        regression_comparison=sl_w3d5_unit_local(plan$native,p,profile,slot))
}
sl_w3e2_compact_local <- function(plan,p,task,q){
    need<-sl_w1b_need;h<-plan$identity;u<-task$identity;k<-u$slot;cap<-h$capability;r<-q$receipt
    need(identical(task,sl_w3e1_task_local(plan,k))&&identical(q$slot,k)&&
        identical(q$plan_id,plan$native$plan_id)&&identical(q$receipt_sha256,sl_w1e4_hash(r))&&
        identical(r$ideal_law_exactness,FALSE)&&!r$dispatch_authorized,
        'W3_COMPACT_CUSTODY','exact local task and native receipt required')
    i<-k%/%h$replication$replicates+1L;s<-p$scenarios[[i]]
    unit<-list(study=h$study,scenario=u$selector$scenario,replicate=u$selector$replicate)
    need(identical(r$unit,unit)&&identical(s$id,unit$scenario),'W3_COMPACT_UNIT','aligned scientific unit required')
    samples<-if(cap=='quadratic')list(r$sample)else list(r$generation$receipt$design,r$generation$receipt$error)
    need(length(samples)==length(u$streams),'W3_COMPACT_STREAMS','exact stream inventory required')
    streams<-lapply(seq_along(samples),function(j){
        a<-samples[[j]];st<-u$streams[[j]]
        z<-sl_fixed_compact_stream_local(a,st)
        need(identical(a$algorithm,st$algorithm)&&
            if(a$status=='Available')identical(a$payload$shape,st$shape)&&identical(a$payload$order,'row-major')else is.null(a$payload),
            'W3_COMPACT_SHAPE','aligned realized transform and shape required')
        c(z,list(shape=st$shape,algorithm=st$algorithm))
    })
    evidence<-switch(cap,
        quadratic={
            a<-sl_w3b3_operand_local(q,plan$native,p)
            z<-r$estimate$result$record;proof<-z$minimizer
            list(kind='quadratic_squared_error',target_sha256=sl_w1e4_hash(a$identity),
                port=s$role$qualifiers$port,role_sha256=sl_w1e4_hash(s$role),evaluation=p$evaluation,
                status=a$status,reason=a$reason,estimate_bits=r$estimate_bits,truth_bits=r$truth_bits,
                error_bits=a$error_bits,squared_error_bits=a$squared_error_bits,reference_sha256=sl_w1e4_hash(r$reference),
                minimizer=if(is.null(proof))NULL else list(theorem=proof$theorem,exact_element=proof$exact_element,
                    projected_bits=proof$projected_bits,projection_relation=proof$projection_relation,cardinality=proof$cardinality,
                    proof_sha256=z$minimizer_sha256,observation_sha256=proof$observation_sha256))
        },
        support_recovery={
            a<-sl_w3c4_operand_local(q,plan$native,p)
            z<-r$screening$record;ev<-z$evaluation;sel<-z$method$selection
            list(kind='support_loss',target_sha256=sl_w1e4_hash(a$target),port=a$estimate_port,
                role_sha256=sl_w1e4_hash(s$role),evaluation=p$evaluation,status=a$status,reason=a$reason,
                truth_indices=s$reference_indices,estimate_indices=sel$indices,loss=a$loss,
                selection=sel,score_sha256=z$method$score_sha256,reference_sha256=sl_w1e4_hash(s$reference),
                observation_sha256=r$custody$observations_sha256)
        },
        regression_comparison={
            a<-sl_w3d5_operand_local(q,plan$native,p);c0<-r$contribution
            z<-r$method$record
            rows<-lapply(1:2,function(j){
                v<-c0$contributions[[j]];f<-z$methods[[j]]$fit;role<-s$roles[[j]]
                list(port=role$qualifiers$port,role_sha256=sl_w1e4_hash(role),
                    method_status=if(is.null(v))'Unresolved'else v$method_status,
                    status=if(is.null(v))'Withheld'else v$status,reason=if(is.null(v))r$status else v$reason,
                    estimate_bits=v$estimate_bits,error_bits=v$error_bits,squared_error_bits=v$squared_error_bits,
                    fit_sha256=v$fit_sha256,diagnostics=f$diagnostics)
            })
            list(kind='paired_regression_loss',target_sha256=sl_w1e4_hash(a$target),
                reference_sha256=sl_w1e4_hash(s$reference),reference_status=c0$reference$status,truth_bits=c0$reference$bits,
                observation_sha256=r$custody$observation_sha256,registry_id=h$adapter_registry_id,
                evaluations=h$evaluations,status=a$status,failure_state=a$failure_state,
                left_bits=a$left_bits,right_bits=a$right_bits,methods=rows)
        })
    out<-list(schema='SimLang-W3E2-compact-receipt-v0.1',plan_id=plan$plan_id,task_id=task$task_id,
        native_plan_id=plan$native$plan_id,slot=k,unit=unit,capability=cap,status=r$status,
        streams=streams,evidence=evidence,native_receipt_sha256=q$receipt_sha256,
        ideal_law_exactness=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
    list(record=out,sha256=sl_w1e4_hash(out))
}
sl_w3e2_core_local <- function(plan,p,source,profile,slot){
    t<-sl_w3e1_task_local(plan,slot);q<-sl_w3e2_native_local(plan,p,profile,slot)
    sl_w3e2_compact_local(plan,p,t,q)
}
sl_w3e2_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'W3_EXEC_BATCH','one to 24 distinct integer slots required')
    p<-sl_w3e2_context_local(plan,source,profile,namespace,revision)
    sl_w1g1_locations(plan,slots)
    lapply(slots,function(k)sl_w3e2_core_local(plan,p,source,profile,k))
}
sl_w3e2_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w3e2_execute(plan,source,profile,namespace,revision,slots)),
        'W3_EXEC_REPLAY','compact evidence differs from source, stream and adapter replay')
    invisible(TRUE)
}
