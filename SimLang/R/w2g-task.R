# W2G2: one bounded task interface over already qualified scientific cores.
# Compact records are local evidence, not externally admissible submissions.
# Full native receipts are transient; preserve their hashes, stream custody,
# role/target identities and represented physical operands for reduction.
sl_w2g2_context_local <- function(plan,source,profile,namespace,revision,metadata=NULL){
    sl_w2g1_check(plan,source,profile,namespace,revision,metadata)
    switch(plan$identity$capability,
        hypothesis=sl_w2b1_contracts(source,profile,namespace,revision,metadata),
        prediction=sl_w2c1_contracts(source,profile,namespace,revision),
        composition=sl_w2d1_contracts(source,profile,namespace,revision),
        custom_metric=sl_w2e1_contracts(source,profile,namespace,revision),
        terminal_refusal=sl_w2f1_contracts(source,profile,namespace,revision))
}
sl_w2g2_native_local <- function(plan,p,source,profile,slot){
    switch(plan$identity$capability,
        hypothesis=sl_w1g2_core_local(plan$native,p,source,profile,slot),
        prediction=sl_w2c2_unit_local(plan$native,p,profile,slot),
        composition=sl_w2d2_unit_local(plan$native,p,profile,slot),
        custom_metric=sl_w2e2_unit_local(plan$native,p,profile,slot),
        terminal_refusal=sl_w2f2_unit_local(plan$native,p,profile,slot))
}
sl_w2g2_bits_local <- function(x){
    sl_w1b_need(is.character(x)&&length(x)==1L&&!is.na(x),'W2_COMPACT_BITS','scalar represented bits required')
    v<-sl_a4_unhex(x)
    sl_w1b_need(is.finite(v)&&identical(sl_a4_hex(v),x),'W2_COMPACT_BITS','canonical finite binary64 required')
    v
}
sl_w2g2_interval_local <- function(x){
    if(!identical(x$status,'Available'))return(NULL)
    z<-x$outcome$payload
    sl_w1b_need(identical(z$kind,'closed_interval'),'W2_COMPACT_INTERVAL','closed interval required')
    b<-c(z$lower_bits,z$upper_bits)
    sl_w1b_need(length(b)==2L&&sl_w2g2_bits_local(b[[1L]])<=sl_w2g2_bits_local(b[[2L]]),'W2_COMPACT_INTERVAL','ordered finite endpoints required')
    b
}
sl_w2g2_truth_local <- function(ref){
    if(!identical(ref$status,'ExactRepresentedReference'))return(NULL)
    b<-ref$outcome$payload$items[[1L]]$bits;sl_w2g2_bits_local(b);b
}
sl_w2g2_compact_local <- function(plan,p,task,q){
    need<-sl_w1b_need;h<-plan$identity;u<-task$identity;k<-u$slot;cap<-h$capability;r<-q$receipt
    need(identical(task,sl_w2g1_task_local(plan,k))&&identical(q$slot,k)&&
        identical(q$plan_id,plan$native$plan_id)&&identical(q$receipt_sha256,sl_w1e4_hash(r))&&
        identical(r$ideal_law_exactness,FALSE),'W2_COMPACT_CUSTODY','exact local task and native receipt required')
    i<-k%/%h$replication$replicates+1L;j<-u$selector$replicate
    samples<-if(cap=='prediction')list(r$observed,r$future)else list(r$sample)
    need(length(samples)==length(u$streams),'W2_COMPACT_STREAMS','exact component inventory required')
    streams<-lapply(seq_along(samples),function(i){
        sl_fixed_compact_stream_local(samples[[i]],u$streams[[i]])
    })
    unit<-list(study=h$study,scenario=u$selector$scenario,replicate=j)
    if(cap!='prediction')need(identical(r$unit,unit),'W2_COMPACT_UNIT','aligned scientific unit required')
    evidence<-switch(cap,
        hypothesis={
            sc<-p$scenarios[[u$selector$scenario]]
            need(identical(q$selector,u$selector)&&identical(r$hypothesis_truth,sc$hypothesis_truth$value),'W2_COMPACT_TEST','source hypothesis truth required')
            rows<-list()
            for(m in names(sc$roles))for(n in names(sc$roles[[m]])){
                role<-sc$roles[[m]][[n]];a<-r$rows[[m]][[n]]
                if(!is.null(a)){
                    need(identical(a$unit,unit)&&identical(a$role,role)&&identical(a$port,role$qualifiers$port),'W2_COMPACT_TEST','aligned decision role required')
                    if(a$status=='RegisteredAdmitted'){
                        v<-sl_w2b2_compare_bits(a$statistic_bits,a$critical_bits)
                        need(identical(v$decision,a$decision),'W2_COMPACT_TEST','decision differs from operands')
                    }else need(is.null(a$decision)&&is.null(a$statistic_bits)&&is.null(a$critical_bits),'W2_COMPACT_TEST','withheld decision has no operands')
                }else need(r$status=='GeneratorUnavailable','W2_COMPACT_TEST','missing required decision record')
                rows[[length(rows)+1L]]<-list(port=role$qualifiers$port,role_sha256=sl_w1e4_hash(role),
                    status=if(is.null(a))'GeneratorUnavailable'else a$status,decision=a$decision,statistic_bits=a$statistic_bits,critical_bits=a$critical_bits)
            }
            list(kind='test_decisions',target_sha256=sl_w1e4_hash(sc$target),hypothesis_truth=r$hypothesis_truth,decisions=rows)
        },
        prediction={
            a<-sl_w2c3_admit_local(q,plan$native,p)
            list(kind='prediction_loss',target_sha256=sl_w1e4_hash(a$identity),port=a$port,role_sha256=sl_w1e4_hash(a$prediction_role),
                status=a$status,reason=a$reason,prediction_bits=r$prediction_bits,future_bits=r$reference_bits,
                error_bits=r$error_bits,squared_error_bits=a$squared_error_bits)
        },
        composition={
            a<-sl_w2d3_admit_local(q,plan$native,p)
            ref<-a$reference_outcome
            truth<-if(identical(ref$status,'Available')&&identical(ref$payload$items[[1L]]$relation,'exact'))ref$payload$items[[1L]]$bits else NULL
            if(!is.null(truth))sl_w2g2_bits_local(truth)
            list(kind='composed_coverage',target_sha256=sl_w1e4_hash(a$role$identity),port=a$role$qualifiers$port,
                role_sha256=sl_w1e4_hash(a$role),status=a$status,reason=a$reason,truth_bits=truth,
                interval_bits=if(is.null(a$lower_bits))NULL else c(a$lower_bits,a$upper_bits),membership=a$membership,
                operation_sha256=if(is.null(r$operation))NULL else sl_w1e4_hash(r$operation))
        },
        custom_metric={
            a<-sl_w2e3_operand_local(q,plan$native,p);s<-p$scenarios[[i]]
            list(kind='metric_squared_error',target_sha256=sl_w1e4_hash(a$identity),port=s$role$qualifiers$port,role_sha256=sl_w1e4_hash(s$role),
                template=a$template,evaluation=a$evaluation,status=a$status,reason=a$reason,
                estimate_bits=r$estimate_bits,truth_bits=r$truth_bits,error_bits=a$error_bits,squared_error_bits=a$squared_error_bits)
        },
        terminal_refusal={
            a<-sl_w2f3_operand_local(q,plan$native,p);s<-p$scenarios[[i]]
            one<-function(w){
                m<-r[[w]];role<-s[[w]]
                list(port=role$qualifiers$port,role_sha256=sl_w1e4_hash(role),status=a[[paste0(w,'_status')]],
                    reason=if(is.null(m))'generator_unavailable'else m$reason,
                    interval_bits=sl_w2g2_interval_local(m$interval),membership=a[[paste0(w,'_membership')]],
                    guard=if(w=='restricted'&&!is.null(m$guard))list(status=m$guard$status,spread_bits=m$guard$spread_bits,
                        minimum_bits=m$guard$minimum_bits,candidate_interval_bits=sl_w2g2_interval_local(m$candidate_interval))else NULL)
            }
            list(kind='failure_memberships',target_sha256=sl_w1e4_hash(a$target),truth_bits=sl_w2g2_truth_local(r$reference),
                state=a$state,regular=one('regular'),restricted=one('restricted'))
        })
    out<-list(schema='SimLang-W2G2-compact-receipt-v0.1',plan_id=plan$plan_id,task_id=task$task_id,
        native_plan_id=plan$native$plan_id,slot=k,unit=unit,capability=cap,status=r$status,
        streams=streams,evidence=evidence,native_receipt_sha256=q$receipt_sha256,
        ideal_law_exactness=FALSE,dispatch_authorized=FALSE)
    # Digest is over the compact record, not a cryptographic authenticity claim.
    list(record=out,sha256=sl_w1e4_hash(out))
}
sl_w2g2_core_local <- function(plan,p,source,profile,slot){
    t<-sl_w2g1_task_local(plan,slot)
    q<-sl_w2g2_native_local(plan,p,source,profile,slot)
    sl_w2g2_compact_local(plan,p,t,q)
}
sl_w2g2_execute <- function(plan,source,profile,namespace,revision,slots,metadata=NULL){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'W2_EXEC_BATCH','one to 24 distinct integer slots required')
    p<-sl_w2g2_context_local(plan,source,profile,namespace,revision,metadata)
    sl_w1g1_locations(plan,slots)
    lapply(slots,function(k)sl_w2g2_core_local(plan,p,source,profile,k))
}
sl_w2g2_check <- function(candidate,plan,source,profile,namespace,revision,slots,metadata=NULL){
    sl_w1b_need(identical(candidate,sl_w2g2_execute(plan,source,profile,namespace,revision,slots,metadata)),
        'W2_EXEC_REPLAY','compact evidence differs from independent source and stream replay')
    invisible(TRUE)
}

# Shared actual-consumption receipt projection, no RNG state retained.
sl_fixed_compact_stream_local <- function(a,s){
    need<-sl_w1b_need;b<-s$record$request$budget
        need(identical(a$start$record,s$record)&&identical(a$cursor$record,s$record)&&
             identical(a$start$used,0L)&&identical(a$cursor$used,b)&&identical(a$primitive_steps,b)&&
             identical(a$count,s$count)&&identical(a$contract,s$record$request$contract)&&
             a$status %in% c('Available','Unavailable'),'W2_COMPACT_STREAM','actual consumption must match prospective component')
        list(component=s$component,visibility=s$visibility,slot=s$record$slot,count=s$count,
             primitive_steps=b,status=a$status,code=a$code,sample_sha256=sl_w1e4_hash(a))
}
