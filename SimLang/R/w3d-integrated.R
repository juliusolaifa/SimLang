# W3D5: bounded registered regression execution, reusing D2, D3 and D4.
# Retained local receipts are not an external admission interface.
sl_w3d5_plan <- function(source,profile,namespace,revision,registry=sl_w3d3_registry()){
    sl_w1b_need(identical(registry,sl_w3d3_registry()),'REGISTRY_REPLAY','exact local runtime registry required')
    g<-sl_w3d2_plan(source,profile,namespace,revision)
    h<-list(schema='SimLang-W3D5-plan-v0.1',generation_plan_id=g$plan_id,
        adapter_registry_id=registry$registry_id,source_sha256=g$identity$source_sha256,
        declared_units=g$identity$declared_units,declared_streams=g$identity$declared_streams,
        scenario_order=g$identity$scenario_order,replicates=g$identity$replicates,
        scope='bounded_registered_regression',scientific_mcse_authorized=FALSE)
    list(identity=h,plan_id=sl_w1e4_hash(h),generation=g,registry=registry,dispatch_authorized=FALSE)
}
sl_w3d5_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w3d5_plan(source,profile,namespace,revision)),'REG_PLAN_REPLAY','integrated plan differs from source and runtime reconstruction')
    invisible(TRUE)
}
sl_w3d5_generation_local <- function(q,plan,p){
    need<-sl_w1b_need;g<-plan$generation;h<-g$identity;k<-sl_5a_int(q$slot,0L,h$declared_units-1L)
    i<-k%/%h$replicates+1L;s<-p$scenarios[[i]];t<-sl_fixed_two_component_task_local(g,k);r<-q$receipt
    need(identical(q$schema,'SimLang-W3D2-unit-v0.1')&&identical(q$plan_id,g$plan_id)&&
        identical(q$receipt_sha256,sl_w1e4_hash(r))&&identical(r$task_id,t$task_id)&&identical(r$unit,t$identity$unit)&&
        identical(r$unit$scenario,s$id)&&!r$ideal_law_exactness&&!r$scientific_admission&&!r$dispatch_authorized,
        'REG_GENERATION_CUSTODY','registered generation receipt required')
    for(j in 1:2){
        a<-if(j==1L)r$design else r$error;b<-t$identity$streams[[j]];l<-b$law
        schema<-if(l$law=='Normal')'SimLang-W3C2-normal-sample-v0.1'else'SimLang-W3D2-t3-sample-v0.1'
        need(identical(a$schema,schema)&&identical(a$start$record,b$record)&&identical(a$cursor$record,b$record)&&
            identical(a$start$used,0L)&&identical(a$cursor$used,l$budget)&&identical(a$primitive_steps,l$budget)&&
            length(a$numerators)==l$budget&&identical(a$contract,l$contract)&&identical(a$algorithm,l$algorithm)&&
            identical(a$count,l$count)&&identical(a$type,s$observed_type)&&!a$ideal_law_exactness&&
            a$status %in% c('Available','Unavailable'),'REG_STREAM_CUSTODY','aligned component stream and budget required')
        if(a$status=='Unavailable')need(is.null(a$payload),'REG_STREAM_FAILURE','unavailable stream cannot expose payload')
    }
    z<-list(status=r$status,scenario=s,unit=r$unit,observation=NULL,x=NULL,y=NULL)
    if(r$design$status!='Available'||r$error$status!='Available'){
        need(r$status=='GeneratorUnavailable'&&is.null(r$response)&&is.null(r$observed)&&is.null(r$observation_sha256),
            'REG_GENERATOR_FAILURE','unavailable generator cannot expose observations')
        return(z)
    }
    x<-sl_w3c2_decode(r$design,list(s$count));e<-sl_w3c2_decode(r$error,list(s$count))
    response<-sl_w3d2_response_local(x,e,sl_a4_unhex(h$blocks[[i]]$slope_bits),s$count)
    need(identical(response,r$response),'REG_RESPONSE_CUSTODY','response must agree with retained operands')
    if(response$status!='Available'){
        need(r$status=='ResponseUnavailable'&&is.null(r$observed)&&is.null(r$observation_sha256),'REG_RESPONSE_FAILURE','unavailable response cannot expose observations')
        return(z)
    }
    observed<-setNames(list(list(type=s$observed_type,payload=r$design$payload),list(type=s$observed_type,payload=response$payload)),unlist(p$observed,use.names=FALSE))
    need(r$status=='ObservedDataAvailable'&&identical(r$observed,observed)&&identical(r$observation_sha256,sl_w1e4_hash(observed)),
        'REG_OBSERVATION_CUSTODY','exact registered observed data required')
    y<-sl_w3c2_decode(response,list(s$count))
    z$x<-x;z$y<-y
    z$observation<-list(components=p$observed,shape=list(s$count),
        x_bits=as.list(vapply(x,sl_a4_hex,character(1),USE.NAMES=FALSE)),
        y_bits=as.list(vapply(y,sl_a4_hex,character(1),USE.NAMES=FALSE)),custody='caller_supplied_not_generator_verified')
    z
}
sl_w3d5_unit_local <- function(plan,p,profile,slot){
    q<-sl_w3d2_unit_local(plan$generation,p,slot);z<-sl_w3d5_generation_local(q,plan,p)
    r<-list(unit=z$unit,generation=q,method=NULL,contribution=NULL,contribution_sha256=NULL,custody=NULL,
        status=z$status,scientific_admission=FALSE,ideal_law_exactness=FALSE,dispatch_authorized=FALSE)
    if(z$status=='ObservedDataAvailable'){
        m<-sl_w3d3_realize_local(p,plan$registry,z$scenario$id,z$unit$replicate,z$x,z$y)
        need<-sl_w1b_need
        need(identical(m$record$observation,z$observation),'REG_METHOD_CUSTODY','fit observations must agree with generated bits')
        c0<-sl_w3d4_contribution_local(p,z$scenario,z$unit,m$record,plan$registry)
        r$method<-m;r$contribution<-c0;r$contribution_sha256<-sl_w1e4_hash(c0)
        r$custody<-list(generation_sha256=q$receipt_sha256,observation_sha256=m$record$observation_sha256,
            method_sha256=m$sha256,registry_id=plan$registry$registry_id,linkage='registered_observed_bits_bound_to_both_adapters_r1')
        r$status<-'RecordedMethodOutcomes'
    }
    list(schema='SimLang-W3D5-unit-v0.1',plan_id=plan$plan_id,slot=slot,receipt=r,receipt_sha256=sl_w1e4_hash(r))
}
sl_w3d5_operand_local <- function(q,plan,p){
    need<-sl_w1b_need;r<-q$receipt;z<-sl_w3d5_generation_local(r$generation,plan,p);s<-z$scenario
    need(identical(q$schema,'SimLang-W3D5-unit-v0.1')&&identical(q$plan_id,plan$plan_id)&&
        identical(q$slot,r$generation$slot)&&identical(q$receipt_sha256,sl_w1e4_hash(r))&&identical(r$unit,z$unit)&&
        !r$scientific_admission&&!r$ideal_law_exactness&&!r$dispatch_authorized,'REG_UNIT_CUSTODY','aligned registered unit required')
    out<-list(slot=q$slot,unit=z$unit,target=s$truth$identity,ports=lapply(s$roles,function(a)a$qualifiers$port),
        receipt_sha256=q$receipt_sha256,failure_state='Unresolved',left_bits=NULL,right_bits=NULL,status='Withheld')
    if(z$status!='ObservedDataAvailable'){
        need(identical(r$status,z$status)&&is.null(r$method)&&is.null(r$contribution)&&is.null(r$contribution_sha256)&&is.null(r$custody),
            'REG_GENERATOR_FAILURE','unavailable generation cannot supply method evidence')
        return(out)
    }
    m<-r$method;b<-m$record
    need(r$status=='RecordedMethodOutcomes'&&identical(m$sha256,sl_w1e4_hash(b))&&identical(b$observation,z$observation)&&
        identical(b$observation_sha256,sl_w1e4_hash(z$observation))&&identical(b$unit,z$unit)&&!b$aggregation_authorized&&
        identical(r$custody,list(generation_sha256=r$generation$receipt_sha256,observation_sha256=b$observation_sha256,
            method_sha256=m$sha256,registry_id=plan$registry$registry_id,linkage='registered_observed_bits_bound_to_both_adapters_r1')),
        'REG_METHOD_CUSTODY','both adapters must bind identical registered observations')
    c0<-sl_w3d4_contribution_local(p,s,z$unit,b,plan$registry)
    need(identical(c0,r$contribution)&&identical(r$contribution_sha256,sl_w1e4_hash(c0)),
        'REG_CONTRIBUTION_CUSTODY','contributions must agree with retained estimates and reference')
    out$failure_state<-c0$failure_state
    if(c0$contributions[[1L]]$status=='Available')out$left_bits<-c0$contributions[[1L]]$squared_error_bits
    if(c0$contributions[[2L]]$status=='Available')out$right_bits<-c0$contributions[[2L]]$squared_error_bits
    out$status<-if(c0$paired)'PairedAvailable'else'PairIncomplete';out
}
sl_w3d5_run <- function(plan,source,profile,namespace,revision,slots){
    need<-sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'REG_BATCH','one to 24 distinct integer slots required')
    sl_w3d5_plan_check(plan,source,profile,namespace,revision)
    h<-plan$identity;B<-h$replicates;p<-sl_w3d1_contracts(source,profile,namespace,revision)
    need(all(slots>=0L&slots<h$declared_units),'REG_SLOT','declared unit slots required')
    ord<-sort(slots);slots<-integer(length(ord));for(j in seq_along(ord))slots[[j]]<-ord[[j]]
    receipts<-lapply(slots,function(k)sl_w3d5_unit_local(plan,p,profile,k))
    operands<-lapply(receipts,sl_w3d5_operand_local,plan=plan,p=p)
    rows<-list()
    for(i in seq_along(h$scenario_order)){
        sid<-h$scenario_order[[i]];s<-p$scenarios[[i]];left<-right<-rep(NA_real_,B);states<-rep('Pending',B)
        for(a in operands)if(identical(a$unit$scenario,sid)){
            j<-a$slot-(i-1L)*B+1L
            need(j>=1L&&j<=B&&identical(j,a$unit$replicate)&&identical(a$target,s$truth$identity)&&
                identical(a$ports,lapply(s$roles,function(b)b$qualifiers$port))&&states[[j]]=='Pending',
                'REG_COHORT','unique aligned eligible unit required')
            states[[j]]<-a$failure_state
            if(!is.null(a$left_bits))left[[j]]<-sl_a4_unhex(a$left_bits)
            if(!is.null(a$right_bits))right[[j]]<-sl_a4_unhex(a$right_bits)
        }
        row<-sl_w3d4_reduce_local(left,right,states,B,s$error_law$kind)
        names(row$results)<-names(p$evaluations)
        row$contracts<-s$evaluations;row$scenario<-sid;row$target<-s$truth$identity
        rows[[sid]]<-row
    }
    identity<-list(plan_id=plan$plan_id,slots=slots,receipt_hashes=lapply(receipts,function(a)a$receipt_sha256),
        operand_sha256=sl_w1e4_hash(operands),rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W3D5-snapshot-v0.1',identity=identity,snapshot_id=sl_w1e4_hash(identity),
        status=if(length(slots)==h$declared_units)'RosterRecorded'else'RosterIncomplete',
        declared=h$declared_units,recorded=length(slots),receipts=receipts,operands=operands,rows=rows,
        scope='bounded_in_call_registered_regression',identity_encoding='local_R_serialization_v3_not_portable',
        scientific_mcse_authorized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w3d5_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w3d5_run(plan,source,profile,namespace,revision,slots)),
        'REG_SNAPSHOT_REPLAY','snapshot differs from source, stream and adapter replay')
    invisible(TRUE)
}
