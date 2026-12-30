# W2E3: bounded population functional on registered represented contributions.
# Local receipts only; external snapshots are checked by complete reconstruction.
sl_w2e3_operand_local <- function(q,plan,p){
    need<-sl_w1b_need;h<-plan$identity;k<-sl_5a_int(q$slot,0L,h$declared_units-1L)
    i<-k%/%h$replicates+1L;j<-k%%h$replicates+1L;s<-p$scenarios[[i]];r<-q$receipt
    u<-list(study=p$study,scenario=s$id,replicate=j)
    a<-sl_5a_address(h$namespace,s$id,j,'data',sl_i3_path(sl_key_token(p$study),p$observed))
    need(identical(q$schema,'SimLang-W2E2-unit-contribution-v0.1')&&identical(q$plan_id,plan$plan_id)&&
         identical(q$receipt_sha256,sl_w1e4_hash(r))&&identical(r$unit,u)&&
         identical(r$sample$start$record$request$address,a)&&identical(r$sample$start$record$slot,k)&&identical(r$sample$count,s$count)&&
         identical(r$role,s$role)&&identical(r$relation,s$relation)&&identical(r$template,p$metric)&&identical(r$evaluation,p$evaluation)&&
         identical(r$reference,sl_w2e2_reference_local(p,s,h))&&identical(r$ideal_law_exactness,FALSE),
         'METRIC_OPERAND_CUSTODY','aligned source unit, reference and metric required')
    out<-list(slot=k,unit=u,identity=s$role$identity,template=p$metric,evaluation=p$evaluation,
        receipt_sha256=q$receipt_sha256,status='Withheld',reason=r$status,error_bits=NULL,squared_error_bits=NULL)
    need(r$status %in% c('GeneratorUnavailable','EstimateUnavailable','ReferenceUnavailable','ContributionUnavailable','RegisteredAdmitted'),'METRIC_OPERAND_STATUS','known disposition required')
    if(r$status!='RegisteredAdmitted'){
        need(is.null(r$squared_error_bits),'METRIC_OPERAND_FAILURE','unavailable contribution cannot carry a square')
        return(out)
    }
    e<-r$estimate
    need(identical(r$sample$status,'Available')&&identical(e$unit,u)&&identical(e$role,s$role)&&
         identical(e$result$status,'Available')&&identical(e$result_sha256,sl_w1e4_hash(e$result))&&
         identical(r$reference$status,'ExactRepresentedReference')&&
         identical(r$estimate_bits,e$result$outcome$payload$items[[1L]]$bits)&&
         identical(r$truth_bits,r$reference$outcome$payload$items[[1L]]$bits)&&
         identical(e$observation_sha256,sl_w1e4_hash(as.list(vapply(r$sample$payload$items,function(x)x$bits,character(1),USE.NAMES=FALSE)))),
         'METRIC_OPERAND_ALIGNMENT','available retained estimate and truth required')
    ac<-sl_d_access(h$policy,p$method,sl_d_information(h$policy,h$observed_token))
    ev<-sl_d_access(h$policy,p$evaluation,sl_d_derive(h$policy,list(ac$information,r$reference$access$information)))
    need(identical(e$access,ac)&&identical(r$evaluation_access,ev)&&identical(ev$status,'authorized')&&!ev$oracle,'METRIC_OPERAND_ACCESS','aligned evaluation access required')
    z<-sl_w2e2_square_local(r$estimate_bits,r$truth_bits)
    need(identical(z$status,'RegisteredAdmitted')&&identical(z$error_bits,r$error_bits)&&identical(z$squared_error_bits,r$squared_error_bits),'METRIC_OPERAND_SQUARE','square must match retained operands')
    out$status<-'Available';out$reason<-NULL;out$error_bits<-z$error_bits;out$squared_error_bits<-z$squared_error_bits
    out
}
# Population transform of the actually admitted binary64 squares, not an
# available-case mean or a replacement by analytic ideal-law RMSE.
sl_w2e3_reduce_local <- function(v,B,recorded){
    need<-sl_w1b_need
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
         is.integer(recorded)&&length(recorded)==1L&&!is.na(recorded)&&recorded>=0L&&recorded<=B&&
         is.double(v)&&is.null(attributes(v))&&length(v)==B&&!any(is.nan(v))&&
         all(is.na(v)|is.finite(v)&v>=0)&&sum(!is.na(v))<=recorded,
         'METRIC_REDUCTION','aligned finite nonnegative squares required')
    available<-as.integer(sum(!is.na(v)))
    out<-list(operation='sqrt_expectation',contribution='squared_error',declared=B,recorded=recorded,available=available,
        denominator=NULL,mean_squared_error=NULL,value=NULL,status='Withheld',
        reason=if(recorded<B)'incomplete_declared_cohort'else'incomplete_admitted_operands',
        representation='binary64_plugin_not_certified_exact',mcse=NULL)
    if(available!=B)return(out)
    # Avoid an overflowing raw sum; reject a nonzero risk that rounds to zero.
    a<-max(v)
    m<-if(a==0)0.0 else a*mean(v/a)
    if(!is.finite(m)||(m==0&&a>0)){
        out$status<-'NumericalUnavailable';out$reason<-'unavailable_represented_mean_squared_error';return(out)
    }
    val<-sqrt(m)
    if(!is.finite(val)||(val==0&&m>0)){
        out$status<-'NumericalUnavailable';out$reason<-'unavailable_represented_root';return(out)
    }
    out$denominator<-B;out$mean_squared_error<-m;out$value<-val;out$status<-'Available';out$reason<-NULL
    out
}
sl_w2e3_run <- function(plan,source,profile,namespace,revision,slots){
    need<-sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),'METRIC_BATCH','one to 24 distinct slots required')
    sl_w2e2_plan_check(plan,source,profile,namespace,revision)
    p<-sl_w2e1_contracts(source,profile,namespace,revision);h<-plan$identity;B<-h$replicates
    need(all(slots>=0L&slots<h$declared_units),'METRIC_SLOT','declared unit slots required')
    # W2D3-qualified materialization: avoid ALTREP-dependent snapshot IDs.
    ordered<-sort(slots);slots<-integer(length(ordered))
    for(j in seq_along(ordered))slots[[j]]<-ordered[[j]]
    receipts<-lapply(slots,function(k)sl_w2e2_unit_local(plan,p,profile,k))
    operands<-lapply(receipts,sl_w2e3_operand_local,plan=plan,p=p)
    rows<-list()
    for(i in seq_along(h$scenario_order)){
        sid<-h$scenario_order[[i]];s<-p$scenarios[[i]]
        v<-rep(NA_real_,B);recorded<-0L
        for(a in operands)if(identical(a$unit$scenario,sid)){
            j<-a$slot-(i-1L)*B+1L;recorded<-recorded+1L
            need(j>=1L&&j<=B&&identical(j,a$unit$replicate)&&identical(a$identity,s$role$identity),'METRIC_COHORT_UNIT','aligned declared unit required')
            if(a$status=='Available')v[[j]]<-sl_a4_unhex(a$squared_error_bits)
        }
        row<-sl_w2e3_reduce_local(v,B,recorded)
        row$scenario<-sid;row$evaluation<-p$evaluation;row$template<-p$metric;row$target<-s$role$identity
        row$estimate_port<-s$role$qualifiers$port
        law<-h$laws[[i]]$law$law$outcome$payload
        variance<-sl_c4_items(law$parameters$variance)[[1L]]
        row$model_reference<-list(formula='sqrt(variance/n)',variance=variance,n=s$count,value=sqrt(variance/s$count),scope='ideal_iid_normal_mean_not_sampler_accuracy_claim')
        row$uncertainty<-list(key=p$uncertainty,operand=p$evaluation,status='UncertaintyPending',value=NULL)
        rows[[sid]]<-row
    }
    complete<-length(receipts)==h$declared_units&&all(vapply(rows,function(a)a$status=='Available',logical(1)))
    identity<-list(plan_id=plan$plan_id,slots=slots,receipt_hashes=lapply(receipts,function(q)q$receipt_sha256),
        operand_sha256=sl_w1e4_hash(operands),rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W2E3-bounded-snapshot-v0.1',snapshot_id=sl_w1e4_hash(identity),identity=identity,
        status=if(complete)'PerformanceAvailable'else'PerformanceIncomplete',declared=h$declared_units,recorded=length(receipts),
        receipts=receipts,operands=operands,rows=rows,scope='bounded_in_call_registered_custom_metric_root_expectation',
        identity_encoding='local_R_serialization_v3_not_portable',ideal_law_exactness=FALSE,uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w2e3_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w2e3_run(plan,source,profile,namespace,revision,slots)),'METRIC_SNAPSHOT_REPLAY','snapshot differs from source and stream replay')
    invisible(TRUE)
}
