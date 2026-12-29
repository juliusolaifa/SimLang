# W3B3: registered selected scalar Normal tasks, scoped quadratic evidence,
# and fixed eligible RMSE. Reuse W2E scalar plan, sampler, exact reference,
# square and reduction kernels. No external receipt admission or durable ledger.
sl_w3b3_plan <- function(source,profile,namespace,revision){
    p<-sl_w3b1_contracts(source,profile,namespace,revision)
    sl_fixed_normal_scalar_plan_local(p,source,profile,namespace,revision,'SimLang-W3B3-plan-v0.1',FALSE)
}
sl_w3b3_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w3b3_plan(source,profile,namespace,revision)),'QUAD_PLAN_REPLAY','quadratic plan differs from source replay')
    invisible(TRUE)
}
sl_w3b3_unit_local <- function(plan,p,profile,slot){
    need<-sl_w1b_need;h<-plan$identity
    z<-sl_fixed_normal_sample_local(plan,p,slot)
    s<-z$scenario;u<-z$unit;b<-z$sample
    ref<-sl_w2e2_reference_local(p,s,h)
    out<-list(unit=u,sample=b,role=s$role,reference=ref,relation=s$relation,evaluation=p$evaluation,
        estimate=NULL,estimate_bits=NULL,truth_bits=NULL,error_bits=NULL,squared_error_bits=NULL,
        status='GeneratorUnavailable',ideal_law_exactness=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
    if(b$status=='Available'){
        need(identical(b$payload$shape,list(s$count))&&length(b$payload$items)==s$count,'QUAD_SAMPLE','registered observed vector required')
        x<-vapply(b$payload$items,function(a){
            v<-sl_a4_unhex(a$bits);need(identical(a$kind,'binary64')&&is.finite(v)&&identical(sl_a4_hex(v),a$bits),'QUAD_SAMPLE','canonical finite observations required');v
        },numeric(1),USE.NAMES=FALSE)
        a<-sl_w3b2_realize_local(p,s$id,u$replicate,x);r<-a$record
        ac<-sl_d_access(h$policy,p$method,sl_d_information(h$policy,h$observed_token))
        deny<-sl_d_access(h$policy,p$method,sl_d_information(h$policy,h$truth_token))
        need(identical(ac$status,'authorized')&&!ac$oracle&&identical(deny$status,'denied')&&identical(r$unit,u)&&
            identical(r$role,s$role)&&identical(r$observation$bits,as.list(vapply(b$payload$items,function(q)q$bits,character(1),USE.NAMES=FALSE)))&&
            identical(a$sha256,sl_w1e4_hash(r)),'QUAD_CUSTODY','registered sample and observed-only method required')
        out$estimate<-list(unit=u,role=s$role,access=ac,result=a,observation_sha256=sl_w1e4_hash(r$observation),
            custody='registered_sample_bound_to_supplied_operand_realization')
        out$status<-'EstimateUnavailable'
        if(r$status=='Available'){
            out$estimate_bits<-r$selection$bits;out$status<-'ReferenceUnavailable'
            if(ref$status=='ExactRepresentedReference'){
                out$truth_bits<-ref$outcome$payload$items[[1L]]$bits
                ev<-sl_d_access(h$policy,p$evaluation,sl_d_derive(h$policy,list(ac$information,ref$access$information)))
                need(identical(ev$status,'authorized')&&!ev$oracle,'QUAD_EVAL_ACCESS','aligned evaluation information required')
                sq<-sl_w2e2_square_local(out$estimate_bits,out$truth_bits)
                out$evaluation_access<-ev;out$error_bits<-sq$error_bits;out$squared_error_bits<-sq$squared_error_bits;out$status<-sq$status
            }
        }
    }
    list(schema='SimLang-W3B3-unit-v0.1',plan_id=plan$plan_id,slot=z$slot,receipt=out,receipt_sha256=sl_w1e4_hash(out))
}
# Only local generated receipts enter the reducer. Strict replay is the external
# comparison path, not a way to admit supplied or merely rehashed evidence.
sl_w3b3_operand_local <- function(q,plan,p){
    need<-sl_w1b_need;h<-plan$identity;k<-sl_5a_int(q$slot,0L,h$declared_units-1L)
    i<-k%/%h$replicates+1L;j<-k%%h$replicates+1L;s<-p$scenarios[[i]];l<-h$laws[[i]]
    u<-list(study=p$study,scenario=s$id,replicate=j);r<-q$receipt
    a<-sl_5a_address(h$namespace,s$id,j,'data',sl_i3_path(sl_key_token(p$study),p$observed))
    rec<-sl_5a_record(sl_5a_request(a,l$law$contract,as.integer(2L*s$count)),k)
    need(identical(q$schema,'SimLang-W3B3-unit-v0.1')&&identical(q$plan_id,plan$plan_id)&&identical(q$receipt_sha256,sl_w1e4_hash(r))&&
        identical(r$unit,u)&&identical(r$sample$start$record,rec)&&identical(r$sample$cursor$record,rec)&&
        identical(r$sample$start$used,0L)&&identical(r$sample$cursor$used,rec$request$budget)&&identical(r$sample$primitive_steps,rec$request$budget)&&
        identical(r$sample$count,s$count)&&identical(r$role,s$role)&&identical(r$relation,s$relation)&&identical(r$evaluation,p$evaluation)&&
        identical(r$reference,sl_w2e2_reference_local(p,s,h))&&!r$ideal_law_exactness&&!r$dispatch_authorized,
        'QUAD_OPERAND_CUSTODY','registered unit, stream and reference required')
    out<-list(slot=k,unit=u,identity=s$role$identity,evaluation=p$evaluation,receipt_sha256=q$receipt_sha256,
        status='Withheld',reason=r$status,error_bits=NULL,squared_error_bits=NULL)
    need(r$status %in% c('GeneratorUnavailable','EstimateUnavailable','ReferenceUnavailable','ContributionUnavailable','RegisteredAdmitted'),'QUAD_OPERAND_STATUS','known disposition required')
    if(r$status=='GeneratorUnavailable'){
        need(r$sample$status!='Available'&&is.null(r$estimate)&&is.null(r$estimate_bits)&&is.null(r$truth_bits)&&is.null(r$error_bits)&&is.null(r$squared_error_bits),'QUAD_GENERATOR_FAILURE','no result from unavailable generator')
        return(out)
    }
    e<-r$estimate;z<-e$result$record;proof<-z$minimizer
    ac<-sl_d_access(h$policy,p$method,sl_d_information(h$policy,h$observed_token))
    need(r$sample$status=='Available'&&identical(e$unit,u)&&identical(e$role,s$role)&&identical(e$access,ac)&&
        identical(e$result$sha256,sl_w1e4_hash(z))&&identical(z$unit,u)&&identical(z$role,s$role)&&
        identical(z$source_sha256,p$source_sha256)&&identical(z$observation$bits,as.list(vapply(r$sample$payload$items,function(a)a$bits,character(1),USE.NAMES=FALSE)))&&
        identical(e$observation_sha256,sl_w1e4_hash(z$observation))&&identical(proof$observation_sha256,e$observation_sha256)&&
        identical(proof$objective_sha256,sl_w1e4_hash(p$objective))&&identical(proof$cardinality,1L)&&
        identical(z$minimizer_sha256,sl_w1e4_hash(proof))&&identical(z$selection$minimizer_sha256,z$minimizer_sha256),
        'QUAD_OPERAND_MINIMIZER','aligned singleton evidence required')
    if(r$status=='EstimateUnavailable'){
        need(z$status!='Available'&&is.null(r$estimate_bits)&&is.null(r$truth_bits)&&is.null(r$error_bits)&&is.null(r$squared_error_bits),'QUAD_ESTIMATE_FAILURE','unavailable estimate has no contribution')
        return(out)
    }
    need(z$status=='Available'&&z$selection$status=='Available'&&identical(r$estimate_bits,z$selection$bits)&&identical(r$estimate_bits,proof$projected_bits),'QUAD_OPERAND_ESTIMATE','selected represented minimizer required')
    if(r$status=='ReferenceUnavailable'){
        need(r$reference$status!='ExactRepresentedReference'&&is.null(r$truth_bits)&&is.null(r$error_bits)&&is.null(r$squared_error_bits),'QUAD_REFERENCE_FAILURE','missing reference has no contribution')
        return(out)
    }
    ev<-sl_d_access(h$policy,p$evaluation,sl_d_derive(h$policy,list(ac$information,r$reference$access$information)))
    need(r$reference$status=='ExactRepresentedReference'&&identical(r$truth_bits,r$reference$outcome$payload$items[[1L]]$bits)&&identical(r$evaluation_access,ev)&&ev$status=='authorized'&&!ev$oracle,'QUAD_OPERAND_REFERENCE','evaluation-only reference required')
    sq<-sl_w2e2_square_local(r$estimate_bits,r$truth_bits)
    need(identical(sq$status,r$status)&&identical(sq$error_bits,r$error_bits)&&identical(sq$squared_error_bits,r$squared_error_bits),'QUAD_OPERAND_SQUARE','represented contribution must agree')
    if(sq$status=='RegisteredAdmitted'){
        out$status<-'Available';out$reason<-NULL;out$error_bits<-sq$error_bits;out$squared_error_bits<-sq$squared_error_bits
    }
    out
}
sl_w3b3_run <- function(plan,source,profile,namespace,revision,slots){
    need<-sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),'QUAD_BATCH','one to 24 distinct integer slots required')
    sl_w3b3_plan_check(plan,source,profile,namespace,revision)
    p<-sl_w3b1_contracts(source,profile,namespace,revision);h<-plan$identity;B<-h$replicates
    need(all(slots>=0L&slots<h$declared_units),'QUAD_SLOT','declared unit slots required')
    ordered<-sort(slots);slots<-integer(length(ordered));for(j in seq_along(ordered))slots[[j]]<-ordered[[j]]
    receipts<-lapply(slots,function(k)sl_w3b3_unit_local(plan,p,profile,k))
    operands<-lapply(receipts,sl_w3b3_operand_local,plan=plan,p=p)
    rows<-list()
    for(i in seq_along(h$scenario_order)){
        sid<-h$scenario_order[[i]];s<-p$scenarios[[i]];v<-rep(NA_real_,B);recorded<-0L
        for(a in operands)if(identical(a$unit$scenario,sid)){
            j<-a$slot-(i-1L)*B+1L;recorded<-recorded+1L
            need(j>=1L&&j<=B&&identical(j,a$unit$replicate)&&identical(a$identity,s$role$identity),'QUAD_COHORT','aligned eligible unit required')
            if(a$status=='Available')v[[j]]<-sl_a4_unhex(a$squared_error_bits)
        }
        row<-sl_w2e3_reduce_local(v,B,recorded)
        row$scenario<-sid;row$evaluation<-p$evaluation;row$target<-s$role$identity;row$estimate_port<-s$role$qualifiers$port
        variance<-sl_c4_items(h$laws[[i]]$law$law$outcome$payload$parameters$variance)[[1L]]
        row$model_reference<-list(formula='sqrt(variance/n)',variance=variance,n=s$count,value=sqrt(variance/s$count),scope='ideal_iid_normal_mean_not_sampler_accuracy_claim')
        rows[[sid]]<-row
    }
    complete<-length(receipts)==h$declared_units&&all(vapply(rows,function(a)a$status=='Available',logical(1)))
    identity<-list(plan_id=plan$plan_id,slots=slots,receipt_hashes=lapply(receipts,function(q)q$receipt_sha256),
        operand_sha256=sl_w1e4_hash(operands),rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W3B3-snapshot-v0.1',snapshot_id=sl_w1e4_hash(identity),identity=identity,
        status=if(complete)'PerformanceAvailable'else'PerformanceIncomplete',declared=h$declared_units,recorded=length(receipts),
        receipts=receipts,operands=operands,rows=rows,scope='bounded_in_call_registered_quadratic_rmse',
        identity_encoding='local_R_serialization_v3_not_portable',ideal_law_exactness=FALSE,uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w3b3_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w3b3_run(plan,source,profile,namespace,revision,slots)),'QUAD_SNAPSHOT_REPLAY','snapshot differs from source and stream replay')
    invisible(TRUE)
}
