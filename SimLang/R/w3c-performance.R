# W3C4: source-bound registered generation, observed-only screening,
# exact finite-set contribution and complete-cohort mean. Reuse C2 plan and
# C3 realization without new sampling or screening engines. Local custody
# validation is not external receipt admission; strict replay is separate.
sl_w3c4_generation_local <- function(q,plan,p){
    need<-sl_w1b_need;h<-plan$identity;k<-sl_5a_int(q$slot,0L,h$declared_units-1L)
    t<-sl_w3c2_task_local(plan,k);s<-p$scenarios[[k%/%h$replicates+1L]];r<-q$receipt
    need(identical(q$schema,'SimLang-W3C2-unit-v0.1')&&identical(q$plan_id,plan$plan_id)&&
        identical(q$receipt_sha256,sl_w1e4_hash(r))&&identical(r$task_id,t$task_id)&&identical(r$unit,t$identity$unit)&&
        identical(r$unit$scenario,s$id)&&!r$ideal_law_exactness&&!r$scientific_admission&&!r$dispatch_authorized,
        'SUPPORT_GENERATION_CUSTODY','registered generation receipt required')
    for(j in 1:2){
        a<-if(j==1L)r$design else r$error;b<-t$identity$streams[[j]];l<-b$law
        need(identical(a$schema,'SimLang-W3C2-normal-sample-v0.1')&&identical(a$start$record,b$record)&&
            identical(a$cursor$record,b$record)&&identical(a$start$used,0L)&&identical(a$cursor$used,l$budget)&&
            identical(a$primitive_steps,l$budget)&&length(a$numerators)==l$budget&&identical(a$contract,l$contract)&&
            identical(a$algorithm,l$algorithm)&&identical(a$count,l$count)&&
            identical(a$type,sl_c_type('Real',lapply(l$shape,sl_c_dim)))&&!a$ideal_law_exactness&&a$status %in% c('Available','Unavailable'),
            'SUPPORT_STREAM_CUSTODY','aligned registered component and budget required')
        if(a$status=='Unavailable')need(is.null(a$payload),'SUPPORT_GENERATOR_FAILURE','unavailable stream cannot expose payload')
    }
    if(r$design$status!='Available'||r$error$status!='Available'){
        need(r$status=='GeneratorUnavailable'&&is.null(r$response)&&is.null(r$observed),'SUPPORT_GENERATOR_FAILURE','no observations from unavailable stream')
        return(list(status=r$status,scenario=s,unit=r$unit,x=NULL,y=NULL))
    }
    x<-sl_w3c2_decode(r$design,list(s$n,s$p));e<-sl_w3c2_decode(r$error,list(s$n))
    z<-sl_w3c2_response_local(x,e,s$n,s$p,unlist(h$coefficient_indices,use.names=FALSE),vapply(h$coefficient_bits,sl_a4_unhex,numeric(1),USE.NAMES=FALSE))
    need(identical(z,r$response),'SUPPORT_RESPONSE_CUSTODY','response must agree with registered operands')
    if(z$status!='Available'){
        need(r$status=='ResponseUnavailable'&&is.null(r$observed),'SUPPORT_RESPONSE_FAILURE','no observations from unavailable response')
        return(list(status=r$status,scenario=s,unit=r$unit,x=NULL,y=NULL))
    }
    observed<-setNames(list(list(type=s$design_type,payload=r$design$payload),list(type=s$response_type,payload=z$payload)),unlist(p$observed,use.names=FALSE))
    need(r$status=='ObservedDataAvailable'&&identical(r$observed,observed),'SUPPORT_OBSERVATION_CUSTODY','only registered X and response are observed')
    list(status=r$status,scenario=s,unit=r$unit,x=x,y=sl_w3c2_decode(z,list(s$n)))
}
sl_w3c4_unit_local <- function(plan,p,profile,slot){
    q<-sl_w3c2_unit_local(plan,p,slot);z<-sl_w3c4_generation_local(q,plan,p)
    r<-list(unit=z$unit,generation=q,screening=NULL,screening_sha256=NULL,custody=NULL,loss=NULL,status=z$status,
        ideal_law_exactness=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
    if(z$status=='ObservedDataAvailable'){
        a<-sl_w3c3_realize_local(p,z$scenario$id,z$unit$replicate,z$x,z$y,profile)
        r$screening<-a;r$screening_sha256<-a$sha256
        r$custody<-list(generation_sha256=q$receipt_sha256,observations_sha256=sl_w1e4_hash(a$record$observation),
            linkage='registered_observed_bits_bound_to_screening_r1')
        r$status<-if(a$record$status=='Available')'Available'else'ScreeningUnavailable'
        if(r$status=='Available')r$loss<-a$record$evaluation$contribution$loss
    }
    list(schema='SimLang-W3C4-unit-v0.1',plan_id=plan$plan_id,slot=slot,receipt=r,receipt_sha256=sl_w1e4_hash(r))
}
sl_w3c4_operand_local <- function(q,plan,p){
    need<-sl_w1b_need;r<-q$receipt;z<-sl_w3c4_generation_local(r$generation,plan,p);s<-z$scenario
    need(identical(q$schema,'SimLang-W3C4-unit-v0.1')&&identical(q$plan_id,plan$plan_id)&&
        identical(q$slot,r$generation$slot)&&identical(q$receipt_sha256,sl_w1e4_hash(r))&&
        identical(r$unit,z$unit)&&!r$ideal_law_exactness&&!r$scientific_admission&&!r$dispatch_authorized,
        'SUPPORT_UNIT_CUSTODY','exact local unit and generation identity required')
    out<-list(slot=q$slot,unit=r$unit,target=s$truth$identity,evaluation=p$evaluation,estimate_port=s$role$qualifiers$port,
        receipt_sha256=q$receipt_sha256,status='Withheld',reason=r$status,loss=NULL)
    if(z$status!='ObservedDataAvailable'){
        need(identical(r$status,z$status)&&is.null(r$screening)&&is.null(r$screening_sha256)&&is.null(r$custody)&&is.null(r$loss),
            'SUPPORT_FAILURE','unavailable generator cannot supply contribution')
        return(out)
    }
    a<-r$screening;b<-a$record
    obs<-list(components=p$observed,shape=list(s$n,s$p),order='row-major',
        x_bits=as.list(vapply(z$x,sl_a4_hex,character(1),USE.NAMES=FALSE)),y_bits=as.list(vapply(z$y,sl_a4_hex,character(1),USE.NAMES=FALSE)),
        custody='caller_supplied_not_generator_verified')
    need(identical(b$schema,'SimLang-W3C3-screening-v0.1')&&identical(b$source_sha256,p$source_sha256)&&
        identical(b$unit,z$unit)&&identical(b$observation,obs)&&identical(a$sha256,sl_w1e4_hash(b))&&identical(r$screening_sha256,a$sha256)&&
        identical(b$method_sha256,sl_w1e4_hash(b$method))&&identical(b$evaluation_sha256,sl_w1e4_hash(b$evaluation))&&
        identical(r$custody,list(generation_sha256=r$generation$receipt_sha256,observations_sha256=sl_w1e4_hash(obs),linkage='registered_observed_bits_bound_to_screening_r1'))&&
        !b$scientific_admission&&!b$aggregation_authorized&&!b$dispatch_authorized,
        'SUPPORT_SCREEN_CUSTODY','screening must bind exact registered observed bits')
    ev<-sl_w3c3_evaluation_local(p,s,z$unit,b$method,obs)
    need(identical(ev,b$evaluation)&&identical(b$status,ev$status),'SUPPORT_EVALUATION_CUSTODY','exact aligned evaluation required')
    if(ev$status!='Available'){
        need(r$status=='ScreeningUnavailable'&&is.null(r$loss),'SUPPORT_SCREEN_FAILURE','unavailable screening cannot supply loss')
        return(out)
    }
    need(r$status=='Available'&&identical(r$loss,ev$contribution$loss)&&is.integer(r$loss)&&length(r$loss)==1L&&
        r$loss>=0L&&r$loss<=s$p,'SUPPORT_LOSS_CUSTODY','exact valid set loss required')
    out$status<-'Available';out$reason<-NULL;out$loss<-r$loss;out
}
sl_w3c4_reduce_local <- function(losses,B,recorded,p){
    p<-sl_5a_int(p,1L,50000L)
    sl_w1b_need(is.double(losses)&&all(is.na(losses)|is.finite(losses)&losses>=0&losses<=p&losses==floor(losses)),
        'SUPPORT_REDUCTION','bounded integer-valued loss or explicit absence required')
    sl_fixed_nonnegative_mean_local(losses,B,recorded,'support_loss','SUPPORT_REDUCTION')
}
sl_w3c4_run <- function(plan,source,profile,namespace,revision,slots){
    need<-sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'SUPPORT_BATCH','one to 24 distinct integer slots required')
    sl_w3c2_plan_check(plan,source,profile,namespace,revision)
    p<-sl_w3c1_contracts(source,profile,namespace,revision);h<-plan$identity;B<-h$replicates
    need(all(slots>=0L&slots<h$declared_units),'SUPPORT_SLOT','declared scientific units required')
    ordered<-sort(slots);slots<-integer(length(ordered));for(j in seq_along(ordered))slots[[j]]<-ordered[[j]]
    receipts<-lapply(slots,function(k)sl_w3c4_unit_local(plan,p,profile,k))
    operands<-lapply(receipts,sl_w3c4_operand_local,plan=plan,p=p)
    rows<-list()
    for(i in seq_along(h$scenario_order)){
        sid<-h$scenario_order[[i]];s<-p$scenarios[[i]];v<-rep(NA_real_,B);recorded<-0L
        for(a in operands)if(identical(a$unit$scenario,sid)){
            j<-a$slot-(i-1L)*B+1L;recorded<-recorded+1L
            need(j>=1L&&j<=B&&identical(j,a$unit$replicate)&&identical(a$target,s$truth$identity),'SUPPORT_COHORT','aligned eligible scientific unit required')
            if(a$status=='Available')v[[j]]<-as.double(a$loss)
        }
        row<-sl_w3c4_reduce_local(v,B,recorded,s$p)
        row$scenario<-sid;row$target<-s$truth$identity;row$evaluation<-p$evaluation;row$estimate_port<-s$role$qualifiers$port
        row$uncertainty<-list(status='UncertaintyPending',mcse=NULL)
        rows[[sid]]<-row
    }
    complete<-length(receipts)==h$declared_units&&all(vapply(rows,function(a)a$status=='Available',logical(1)))
    identity<-list(plan_id=plan$plan_id,slots=slots,receipt_hashes=lapply(receipts,function(q)q$receipt_sha256),
        operand_sha256=sl_w1e4_hash(operands),rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W3C4-snapshot-v0.1',snapshot_id=sl_w1e4_hash(identity),identity=identity,
        status=if(complete)'PerformanceAvailable'else'PerformanceIncomplete',declared=h$declared_units,recorded=length(receipts),
        receipts=receipts,operands=operands,rows=rows,scope='bounded_in_call_registered_support_loss',identity_encoding='local_R_serialization_v3_not_portable',
        ideal_law_exactness=FALSE,uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w3c4_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w3c4_run(plan,source,profile,namespace,revision,slots)),
        'SUPPORT_SNAPSHOT_REPLAY','snapshot differs from source and stream replay')
    invisible(TRUE)
}
