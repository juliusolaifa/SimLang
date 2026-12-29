# W3C2: fixed independent standard Normal vector components for the
# identity-covariance MVNormal descriptor. Not arbitrary covariance sampling.
# Separate component streams; source-derived shape and budget. Reuse the
# qualified scalar transform, allocation and cursor primitives unchanged.
sl_w3c2_normal_contract <- function(n,p,law){
    need<-sl_w1b_need
    n<-sl_5a_int(n,1L,50000L);p<-sl_5a_int(p,1L,50000L)
    need(law %in% c('Normal','MVNormal')&&length(law)==1L&&as.double(n)*p<=50000&&(law!='Normal'||p==1L),'SUPPORT_NORMAL_SHAPE','bounded standard Normal shape required')
    shape<-if(law=='Normal')list(n)else list(n,p)
    a<-if(law=='Normal')'standard-normal-scalar-r1'else'identity-mvnormal-independent-components-row-major-r1'
    list(law=law,algorithm=a,component_algorithm=unname(sl_5c_algorithms[['Normal']]),shape=shape,count=n,dimension=p,
        contract=sl_i3_path('SimLang-W3C2-normal-contract-v0.1',sl_5b_backend,sl_5c_backend,a,as.character(p)),
        budget=as.integer(2*as.double(n)*p),ideal_law_exactness=FALSE)
}
sl_w3c2_plan <- function(source,profile,namespace,revision){
    p<-sl_w3c1_contracts(source,profile,namespace,revision);need<-sl_w1b_need
    # C1 verifies the original law syntax and exact sparse support. Numerical
    # coefficients must be exactly represented for this restricted generator.
    coefficients<-lapply(p$spec$sparse$values,function(v){
        o<-sl_a4_realize(sl_c_type('Real'),list(v$literal),'literal','sparse-coefficient')
        need(o$status=='Available'&&identical(o$payload$items[[1L]]$relation,'exact'),'SUPPORT_COEFFICIENT','exact finite represented coefficient required')
        o$payload$items[[1L]]$bits
    })
    B<-p$replication$replicates;total<-as.integer(length(p$scenarios)*B)
    ids<-vapply(p$scenarios,function(s)s$id,character(1),USE.NAMES=FALSE)
    blocks<-lapply(seq_along(ids),function(i){
        s<-p$scenarios[[i]]
        a<-sl_w3c2_normal_contract(s$n,s$p,'MVNormal')
        b<-sl_w3c2_normal_contract(s$n,1L,'Normal')
        stream<-function(name,visibility,law){
            ad<-sl_5a_address(namespace,s$id,1L,'data',sl_i3_path(sl_key_token(p$study),name))
            list(component=name,visibility=visibility,law=law,request_template=sl_5a_request(ad,law$contract,law$budget))
        }
        list(scenario=s$id,first_slot=as.integer((i-1L)*B),last_slot=as.integer(i*B-1L),n=s$n,p=s$p,
            streams=list(stream(p$observed[[1L]],'observed',a),stream(p$private[[2L]],'generator_private',b)))
    })
    h<-list(schema='SimLang-W3C2-plan-v0.1',study=p$study,source_sha256=p$source_sha256,
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        namespace=namespace,revision=revision,scenario_order=ids,replicates=B,declared_units=total,declared_streams=as.integer(2L*total),
        config=sl_5a_config(namespace,p$replication$seed,as.integer(2L*total)),blocks=blocks,
        coefficient_indices=p$spec$sparse$indices,coefficient_bits=coefficients,
        allocation='scenario_then_replication_then_matrix_error_r1',response= p$spec$response)
    list(identity=h,plan_id=sl_w1e4_hash(h),status='ProspectiveCompleteRoster',registered_state_realized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w3c2_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w3c2_plan(source,profile,namespace,revision)),'SUPPORT_PLAN_REPLAY','plan differs from source replay')
    invisible(TRUE)
}
sl_w3c2_task_local <- function(plan,slot)sl_fixed_two_component_task_local(plan,slot)
# Shared two-component allocation; no law- or study-name dispatch.
sl_fixed_two_component_task_local <- function(plan,slot){
    h<-plan$identity;slot<-sl_5a_int(slot,0L,h$declared_units-1L)
    i<-slot%/%h$replicates+1L;j<-slot%%h$replicates+1L;b<-h$blocks[[i]]
    records<-lapply(seq_along(b$streams),function(k){
        s<-b$streams[[k]];a<-s$request_template$address;a$replicate<-j
        r<-sl_5a_record(sl_5a_request(a,s$law$contract,s$law$budget),as.integer(2L*slot+k-1L))
        list(component=s$component,visibility=s$visibility,law=s$law,record=r)
    })
    u<-list(study=h$study,scenario=b$scenario,replicate=j)
    z<-list(plan_id=plan$plan_id,slot=slot,unit=u,streams=records)
    list(identity=z,task_id=sl_w1e4_hash(z),state_realized=FALSE,dispatch_authorized=FALSE)
}
# Internal adapter for locally reconstructed task. Full primitive consumption
# precedes the transform; an unavailable component has no partial payload.
sl_w3c2_sample_local <- function(config,s){
    need<-sl_w1b_need;l<-s$law;r<-s$record
    need(identical(l,sl_w3c2_normal_contract(l$count,l$dimension,l$law))&&identical(r$request$contract,l$contract)&&identical(r$request$budget,l$budget),'SUPPORT_STREAM','aligned standard Normal contract required')
    sl_fixed_transform_batch_local(config,s,as.integer(l$count*l$dimension),2L,
        function(u)sl_5c_normal(0.0,1.0,u[[1L]],u[[2L]]),'SimLang-W3C2-normal-sample-v0.1')
}
# Shared fixed-consumption transform engine. Only source-validated adapters
# provide the transform and contract; no caller-defined public sampler.
sl_fixed_transform_batch_local <- function(config,s,m,steps,transform,schema){
    need<-sl_w1b_need;l<-s$law;r<-s$record
    need(identical(r$request$contract,l$contract)&&identical(r$request$budget,l$budget)&&
        identical(as.integer(m*steps),l$budget),'FIXED_TRANSFORM_BUDGET','aligned fixed transform budget required')
    c<-sl_5b_at(config,r,0L);b<-sl_5b_draw_local(c,l$budget)
    need(identical(b$cursor$record,r)&&identical(b$cursor$used,l$budget)&&identical(b$primitive_steps,l$budget),'SUPPORT_STEPS','exact fixed primitive consumption required')
    items<-vector('list',m);code<-NULL;failed<-NULL
    for(i in seq_len(m)){
        z<-transform(b$uniforms[(i-1L)*steps+seq_len(steps)])
        if(!is.null(z$code)){code<-z$code;failed<-i;break}
        items[[i]]<-list(kind='binary64',bits=sl_a4_hex(z$value))
    }
    list(schema=schema,status=if(is.null(code))'Available'else'Unavailable',code=code,failed_index=failed,
        backend=sl_5c_backend,algorithm=l$algorithm,component_algorithm=l$component_algorithm,contract=l$contract,
        count=l$count,type=sl_c_type('Real',lapply(l$shape,sl_c_dim)),primitive_steps=l$budget,
        payload=if(is.null(code))sl_i3_canonical(list(kind='sample_batch',shape=l$shape,order='row-major',items=items))else NULL,
        start=c,cursor=b$cursor,numerators=b$numerators,evidence='binary64_transform_unbounded',ideal_law_exactness=FALSE)
}
sl_w3c2_decode <- function(a,shape){
    need<-sl_w1b_need
    need(identical(a$status,'Available')&&identical(a$payload$shape,shape)&&identical(a$payload$order,'row-major')&&length(a$payload$items)==prod(unlist(shape)),'SUPPORT_SHAPE','aligned row-major payload required')
    vapply(a$payload$items,function(q){
        x<-sl_a4_unhex(q$bits);need(identical(q$kind,'binary64')&&is.finite(x)&&identical(q$bits,sl_a4_hex(x)),'SUPPORT_BITS','finite canonical binary64 item required');x
    },numeric(1),USE.NAMES=FALSE)
}
# Evaluate the already validated sparse linear response using represented
# arithmetic. Reject overflow and nonzero-product underflow, retain atomic
# failure. Do not claim exact arithmetic or general matrix realization.
sl_w3c2_response_local <- function(x,e,n,p,indices,beta){
    need<-sl_w1b_need
    need(is.double(x)&&is.null(attributes(x))&&length(x)==as.double(n)*p&&all(is.finite(x))&&
        is.double(e)&&is.null(attributes(e))&&length(e)==n&&all(is.finite(e))&&
        is.integer(indices)&&length(indices)==length(beta)&&length(indices)>0L&&!anyNA(indices)&&!anyDuplicated(indices)&&all(indices>=1L&indices<=p)&&
        is.double(beta)&&all(is.finite(beta)&beta!=0),'SUPPORT_RESPONSE','aligned finite matrix, sparse coefficients and noise required')
    y<-numeric(n)
    for(i in seq_len(n)){
        z<-0.0
        for(j in seq_along(indices)){
            a<-x[(i-1L)*p+indices[[j]]];v<-a*beta[[j]]
            if(!is.finite(v)||(v==0&&a!=0))return(list(status='Unavailable',reason='NONFINITE_OR_COLLAPSED_PRODUCT',payload=NULL))
            z<-z+v
            if(!is.finite(z))return(list(status='Unavailable',reason='NONFINITE_SUM',payload=NULL))
        }
        z<-z+e[[i]]
        if(!is.finite(z))return(list(status='Unavailable',reason='NONFINITE_RESPONSE',payload=NULL))
        y[[i]]<-if(z==0)0.0 else z
    }
    list(status='Available',reason=NULL,payload=sl_i3_canonical(list(kind='sample_batch',shape=list(n),order='row-major',
        items=lapply(y,function(v)list(kind='binary64',bits=sl_a4_hex(v))))))
}
sl_w3c2_unit_local <- function(plan,p,slot){
    h<-plan$identity;t<-sl_w3c2_task_local(plan,slot);u<-t$identity$unit
    i<-slot%/%h$replicates+1L;s<-p$scenarios[[i]]
    a<-sl_w3c2_sample_local(h$config,t$identity$streams[[1L]])
    b<-sl_w3c2_sample_local(h$config,t$identity$streams[[2L]])
    out<-list(unit=u,task_id=t$task_id,design=a,error=b,response=NULL,observed=NULL,
        status='GeneratorUnavailable',ideal_law_exactness=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
    if(a$status=='Available'&&b$status=='Available'){
        x<-sl_w3c2_decode(a,list(s$n,s$p));e<-sl_w3c2_decode(b,list(s$n))
        z<-sl_w3c2_response_local(x,e,s$n,s$p,unlist(h$coefficient_indices,use.names=FALSE),
            vapply(h$coefficient_bits,sl_a4_unhex,numeric(1),USE.NAMES=FALSE))
        out$response<-z
        if(z$status=='Available'){
            out$observed<-setNames(list(list(type=s$design_type,payload=a$payload),list(type=s$response_type,payload=z$payload)),unlist(p$observed,use.names=FALSE))
            out$status<-'ObservedDataAvailable'
        }else out$status<-'ResponseUnavailable'
    }
    list(schema='SimLang-W3C2-unit-v0.1',plan_id=plan$plan_id,slot=slot,receipt=out,receipt_sha256=sl_w1e4_hash(out))
}
sl_w3c2_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),'SUPPORT_BATCH','one to 24 distinct integer slots required')
    sl_w3c2_plan_check(plan,source,profile,namespace,revision)
    sl_w1b_need(all(slots>=0L&slots<plan$identity$declared_units),'SUPPORT_SLOT','declared unit slots required')
    p<-sl_w3c1_contracts(source,profile,namespace,revision)
    lapply(slots,function(k)sl_w3c2_unit_local(plan,p,k))
}
sl_w3c2_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w3c2_execute(plan,source,profile,namespace,revision,slots)),'SUPPORT_UNIT_REPLAY','unit differs from source and stream replay')
    invisible(TRUE)
}
