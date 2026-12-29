# W3D2: registered mixed scalar laws, same observed data for both methods.
# StudentT(3) = independent standard Normal / sqrt(independent chi-square3/3).
# Fixed eight open uniforms per variate, no ambient RNG, cache or rejection.
sl_w3d2_student3_transform <- function(u){
    need<-sl_w1b_need
    need(length(u)==8L&&all(is.finite(unlist(u,use.names=FALSE)))&&all(unlist(u,use.names=FALSE)>0&unlist(u,use.names=FALSE)<1),
        'REG_T3_UNIFORMS','eight finite open uniforms required')
    z<-numeric(4L)
    for(j in seq_len(4L)){
        a<-sl_5c_normal(0.0,1.0,u[[2L*j-1L]],u[[2L*j]])
        if(!is.null(a$code))return(a)
        z[[j]]<-a$value
    }
    # Fixed CMRG grid gives bounded normal components; use a scaled norm
    # nevertheless to avoid gratuitous overflow or underflow in the norm.
    scale<-max(abs(z[2:4]))
    if(scale==0)return(list(code='ZERO_CHISQUARE_REPRESENTATION'))
    den<-scale*sqrt(sum((z[2:4]/scale)^2)/3)
    if(!is.finite(den)||den<=0)return(list(code='UNAVAILABLE_CHISQUARE_REPRESENTATION'))
    x<-z[[1L]]/den
    if(!is.finite(x))return(list(code='NONFINITE_REPRESENTATION'))
    if(x==0&&z[[1L]]!=0)return(list(code='NONZERO_UNDERFLOW'))
    list(value=if(x==0)0.0 else x)
}
sl_w3d2_t3_contract <- function(n){
    n<-sl_5a_int(n,1L,50000L);a<-'student-t3-four-independent-normal-ratio-r1'
    list(law='StudentT3',algorithm=a,component_algorithm=unname(sl_5c_algorithms[['Normal']]),shape=list(n),count=n,dimension=1L,
        contract=sl_i3_path('SimLang-W3D2-student-contract-v0.1',sl_5b_backend,sl_5c_backend,a,'3'),
        budget=as.integer(8L*n),ideal_law_exactness=FALSE)
}
sl_w3d2_sample_local <- function(config,s){
    l<-s$law
    if(identical(l$law,'Normal'))return(sl_w3c2_sample_local(config,s))
    sl_w1b_need(identical(l,sl_w3d2_t3_contract(l$count)),'REG_T3_CONTRACT','exact scoped StudentT(3) contract required')
    sl_fixed_transform_batch_local(config,s,l$count,8L,sl_w3d2_student3_transform,'SimLang-W3D2-t3-sample-v0.1')
}
sl_w3d2_plan <- function(source,profile,namespace,revision){
    p<-sl_w3d1_contracts(source,profile,namespace,revision);need<-sl_w1b_need
    B<-p$replication$replicates;total<-as.integer(length(p$scenarios)*B)
    ids<-vapply(p$scenarios,function(s)s$id,character(1),USE.NAMES=FALSE)
    blocks<-lapply(seq_along(ids),function(i){
        s<-p$scenarios[[i]];v<-s$design[[p$slope_factor]]
        o<-sl_a4_realize(sl_c_type('Real'),list(v$literal),'literal','regression-slope')
        need(o$status=='Available'&&identical(o$payload$items[[1L]]$relation,'exact'),'REG_SLOPE','exact finite represented slope required')
        a<-sl_w3c2_normal_contract(s$count,1L,'Normal')
        b<-switch(s$error_law$kind,Normal=a,StudentT3=sl_w3d2_t3_contract(s$count))
        need(!is.null(b),'REG_LAW','registered scoped error law required')
        stream<-function(name,visibility,law){
            ad<-sl_5a_address(namespace,s$id,1L,'data',sl_i3_path(sl_key_token(p$study),name))
            list(component=name,visibility=visibility,law=law,request_template=sl_5a_request(ad,law$contract,law$budget))
        }
        list(scenario=s$id,first_slot=as.integer((i-1L)*B),last_slot=as.integer(i*B-1L),n=s$count,
            slope_bits=o$payload$items[[1L]]$bits,error_law=s$error_law$kind,
            streams=list(stream(p$observed[[1L]],'observed',a),stream(p$error_draw,'generator_private',b)))
    })
    h<-list(schema='SimLang-W3D2-plan-v0.1',study=p$study,source_sha256=p$source_sha256,
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        namespace=namespace,revision=revision,scenario_order=ids,replicates=B,declared_units=total,declared_streams=as.integer(2L*total),
        config=sl_5a_config(namespace,p$replication$seed,as.integer(2L*total)),blocks=blocks,
        allocation='scenario_then_replication_then_design_error_r1',shared_observations=TRUE)
    list(identity=h,plan_id=sl_w1e4_hash(h),status='ProspectiveCompleteRoster',registered_state_realized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w3d2_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w3d2_plan(source,profile,namespace,revision)),'REG_PLAN_REPLAY','regression plan differs from source replay')
    invisible(TRUE)
}
sl_w3d2_response_local <- function(x,e,beta,n){
    n<-sl_5a_int(n,1L,50000L)
    sl_w1b_need(is.double(x)&&is.null(attributes(x))&&length(x)==n&&all(is.finite(x))&&
        is.double(e)&&is.null(attributes(e))&&length(e)==n&&all(is.finite(e))&&
        is.double(beta)&&length(beta)==1L&&is.null(attributes(beta))&&is.finite(beta),
        'REG_RESPONSE','aligned finite design, slope and error required')
    v<-x*beta
    if(any(!is.finite(v))||any(v==0&x!=0&beta!=0))return(list(status='Unavailable',reason='NONFINITE_OR_COLLAPSED_PRODUCT',payload=NULL))
    y<-v+e
    if(any(!is.finite(y)))return(list(status='Unavailable',reason='NONFINITE_RESPONSE',payload=NULL))
    y[y==0]<-0.0
    list(status='Available',reason=NULL,payload=sl_i3_canonical(list(kind='sample_batch',shape=list(n),order='row-major',
        items=lapply(y,function(v)list(kind='binary64',bits=sl_a4_hex(v))))))
}
sl_w3d2_unit_local <- function(plan,p,slot){
    h<-plan$identity;t<-sl_fixed_two_component_task_local(plan,slot);u<-t$identity$unit
    i<-slot%/%h$replicates+1L;s<-p$scenarios[[i]];block<-h$blocks[[i]]
    a<-sl_w3d2_sample_local(h$config,t$identity$streams[[1L]])
    b<-sl_w3d2_sample_local(h$config,t$identity$streams[[2L]])
    out<-list(unit=u,task_id=t$task_id,design=a,error=b,response=NULL,observed=NULL,observation_sha256=NULL,
        status='GeneratorUnavailable',ideal_law_exactness=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
    if(a$status=='Available'&&b$status=='Available'){
        x<-sl_w3c2_decode(a,list(s$count));e<-sl_w3c2_decode(b,list(s$count))
        z<-sl_w3d2_response_local(x,e,sl_a4_unhex(block$slope_bits),s$count)
        out$response<-z
        if(z$status=='Available'){
            out$observed<-setNames(list(list(type=s$observed_type,payload=a$payload),list(type=s$observed_type,payload=z$payload)),unlist(p$observed,use.names=FALSE))
            out$observation_sha256<-sl_w1e4_hash(out$observed);out$status<-'ObservedDataAvailable'
        }else out$status<-'ResponseUnavailable'
    }
    list(schema='SimLang-W3D2-unit-v0.1',plan_id=plan$plan_id,slot=slot,receipt=out,receipt_sha256=sl_w1e4_hash(out))
}
sl_w3d2_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'REG_BATCH','one to 24 distinct integer slots required')
    sl_w3d2_plan_check(plan,source,profile,namespace,revision)
    sl_w1b_need(all(slots>=0L&slots<plan$identity$declared_units),'REG_SLOT','declared unit slots required')
    p<-sl_w3d1_contracts(source,profile,namespace,revision)
    lapply(slots,function(k)sl_w3d2_unit_local(plan,p,k))
}
sl_w3d2_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w3d2_execute(plan,source,profile,namespace,revision,slots)),
        'REG_UNIT_REPLAY','regression unit differs from source and stream replay')
    invisible(TRUE)
}
