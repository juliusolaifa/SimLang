# W2E2: bounded, registered represented contributions. No cohort reduction.
sl_w2e2_plan <- function(source,profile,namespace,revision){
    p<-sl_w2e1_contracts(source,profile,namespace,revision)
    sl_fixed_normal_scalar_plan_local(p,source,profile,namespace,revision,'SimLang-W2E2-plan-v0.1',TRUE)
}
# Shared fixed scalar Normal plan; only validated source-specific contracts enter.
sl_fixed_normal_scalar_plan_local <- function(p,source,profile,namespace,revision,schema,mean_expression=FALSE){
    need<-sl_w1b_need
    ds<-Filter(function(a)a$tag=='study_declaration',sl_parse(source,profile,'module')$tree$declarations)[[1L]]$body
    block<-function(t)Filter(function(a)a$tag==t,ds)[[1L]]$body
    g<-block('generate')[[1L]];m<-block('inline_method')[[1L]]
    fs<-Filter(function(a)a$tag=='binding',block('design'))
    types<-setNames(lapply(fs,function(a)sl_b_type(a$type)),vapply(fs,function(a)a$name,character(1)))
    text<-rawToChar(source);Encoding(text)<-'UTF-8'
    # Reference access belongs only to evaluation. The estimate receives observations only.
    sources<-unname(p$policy$sources)
    policy<-sl_d_policy(p$registry,p$study,sources,list(sl_d_consumer(p$registry,p$study,p$method,'method'),sl_d_consumer(p$registry,p$study,p$evaluation,'evaluation')))
    obs<-sl_d_source_token(Filter(function(a)identical(a$id,p$observed),sources)[[1L]])
    truth<-sl_d_source_token(Filter(function(a)isTRUE(a$truth_bearing),sources)[[1L]])
    policy<-sl_d_grant(policy,obs,p$method,'observed','source_observe_directive')
    policy<-sl_d_grant(policy,obs,p$evaluation,'observed','declared_estimate_operand')
    policy<-sl_d_grant(policy,truth,p$evaluation,'reference','explicit_source_reference_request')
    laws<-lapply(p$scenarios,function(s){
        env<-list();inputs<-list();conversions<-list()
        for(k in names(types)){
            t<-types[[k]];o<-sl_a4_realize(t,list(s$design[[k]]$literal),'literal',paste0('factor:',k))
            need(o$status=='Available','METRIC_FACTOR_REALIZATION','available represented factor required')
            if(!identical(o$payload$items[[1L]]$relation,'exact')){
                need(identical(k,s$reference_factor)&&identical(o$payload$items[[1L]]$relation,'rounded_unbounded'),'METRIC_FACTOR_REALIZATION','only private source mean may use represented sampling bridge')
                v<-sl_a4_unhex(o$payload$items[[1L]]$bits)
                need(is.finite(v)&&!(v==0&&s$design[[k]]$exact$sign!=0L),'METRIC_FACTOR_REALIZATION','finite noncollapsed mean required')
                conversions[[k]]<-list(exact_decimal=s$design[[k]]$exact,literal_outcome=o,represented_bits=sl_a4_hex(v),source_exactness=FALSE)
                o<-sl_a4_realize(t,list(v),'native',paste0('represented-factor:',k))
                need(o$status=='Available','METRIC_FACTOR_REALIZATION','represented bridge unavailable')
            }
            env[[k]]<-sl_c_binding(t,authorized=TRUE);inputs[[k]]<-o
        }
        law<-sl_5c_plan(sl_e4_start(env,inputs,profile),sl_5d_text(text,g$law),profile)
        need(identical(law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&identical(law$steps_per_sample,2L)&&s$count<=50000L,'METRIC_SAMPLER','fixed Normal sampling profile required')
        list(scenario=s$id,count=s$count,law=law,source_mean_conversions=conversions)
    })
    ids<-vapply(p$scenarios,function(s)s$id,character(1),USE.NAMES=FALSE)
    B<-p$replication$replicates;total<-as.integer(length(ids)*B)
    h<-list(schema=schema,study=p$study,source_sha256=p$source_sha256,
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        namespace=namespace,revision=revision,scenario_order=ids,replicates=B,declared_units=total,
        config=sl_5a_config(namespace,p$replication$seed,total),laws=laws,estimate_source=if(mean_expression)sl_5d_text(text,m$expression)else NULL,
        policy=policy,observed_token=obs,truth_token=truth,allocation='scenario_then_replication_r1')
    list(identity=h,plan_id=sl_w1e4_hash(h),status='ProspectiveCompleteRoster',aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w2e2_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w2e2_plan(source,profile,namespace,revision)),'METRIC_PLAN_REPLAY','source plan differs from replay')
    invisible(TRUE)
}
sl_w2e2_reference_local <- function(p,s,h){
    need<-sl_w1b_need;reg<-p$registry
    sl_d_role_check(reg,s$role);sl_d_role_check(reg,s$truth)
    tc<-sl_d_instance_check(reg,s$role$identity);k<-s$reference_factor
    need(identical(s$role$role,'Estimate')&&identical(s$truth$role,'Truth')&&
         identical(s$role$identity,s$truth$identity)&&identical(s$role$identity,s$reference$identity)&&
         identical(s$role$identity$scope$scenario,s$id)&&identical(names(tc$context_schema),k)&&
         identical(s$role$identity$context[[k]],sl_i3_canonical(list(kind='decimal',exact=s$design[[k]]$exact)))&&
         identical(s$reference,sl_d_reference(reg,s$role$identity,'Exact','source_factor','source_design'))&&
         identical(s$relation,sl_d_relation(reg,'error',s$role,s$truth,s$reference)),
         'METRIC_REFERENCE_ALIGNMENT','exact aligned source reference required')
    ac<-sl_d_access(h$policy,p$evaluation,sl_d_information(h$policy,h$truth_token))
    need(identical(ac$status,'authorized')&&!ac$oracle,'METRIC_REFERENCE_ACCESS','evaluation-only reference access required')
    o<-sl_a4_realize(tc$carrier,list(s$design[[k]]$literal),'literal','source_factor')
    exact<-identical(o$status,'Available')&&length(o$payload$items)==1L&&identical(o$payload$items[[1L]]$relation,'exact')
    list(role=s$truth,descriptor=s$reference,source_factor=k,exact_decimal=s$design[[k]]$exact,outcome=o,access=ac,
         status=if(exact)'ExactRepresentedReference'else'ReferenceUnavailable')
}
# Bounded represented squared error: no silent overflow or nonzero underflow.
sl_w2e2_square_local <- function(estimate_bits,truth_bits){
    need<-sl_w1b_need
    decode<-function(bits){
        v<-sl_a4_unhex(bits);need(is.finite(v)&&identical(sl_a4_hex(v),bits),'METRIC_BITS','canonical finite represented operand required');v
    }
    e<-decode(estimate_bits)-decode(truth_bits);z<-e*e
    if(!is.finite(e)||!is.finite(z)||(z==0&&e!=0))return(list(status='ContributionUnavailable',error_bits=NULL,squared_error_bits=NULL))
    list(status='RegisteredAdmitted',error_bits=sl_a4_hex(if(e==0)0.0 else e),squared_error_bits=sl_a4_hex(if(z==0)0.0 else z))
}
# Internal only, sample and unit reconstructed from validated plan.
sl_w2e2_finish_local <- function(p,s,h,u,sample,profile){
    need<-sl_w1b_need
    need(identical(u$study,p$study)&&identical(u$scenario,s$id)&&
         identical(sample$start$record$request$address,sl_5a_address(h$namespace,s$id,u$replicate,'data',sl_i3_path(sl_key_token(p$study),p$observed)))&&
         identical(sample$count,s$count)&&identical(sample$start$record$slot,as.integer((match(s$id,h$scenario_order)-1L)*h$replicates+u$replicate-1L)),
         'METRIC_CUSTODY','sample identity and full roster slot required')
    ref<-sl_w2e2_reference_local(p,s,h)
    out<-list(unit=u,sample=sample,role=s$role,reference=ref,relation=s$relation,template=p$metric,evaluation=p$evaluation,
         estimate=NULL,estimate_bits=NULL,truth_bits=NULL,error_bits=NULL,squared_error_bits=NULL,
         status='GeneratorUnavailable',ideal_law_exactness=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
    if(sample$status!='Available')return(out)
    need(identical(sample$payload$shape,list(s$count))&&length(sample$payload$items)==s$count,'METRIC_SAMPLE','sample shape mismatch')
    x<-vapply(sample$payload$items,function(a){
        v<-sl_a4_unhex(a$bits);need(identical(a$kind,'binary64')&&is.finite(v)&&identical(sl_a4_hex(v),a$bits),'METRIC_SAMPLE','canonical finite observations required');v
    },numeric(1),USE.NAMES=FALSE)
    ac<-sl_d_access(h$policy,p$method,sl_d_information(h$policy,h$observed_token))
    deny<-sl_d_access(h$policy,p$method,sl_d_information(h$policy,h$truth_token))
    need(identical(ac$status,'authorized')&&!ac$oracle&&identical(deny$status,'denied'),'METRIC_ESTIMATE_ACCESS','observed-only method required')
    t<-sl_c_type('Real',list(sl_c_dim(s$count)))
    env<-setNames(list(sl_c_binding(t,authorized=TRUE)),p$observed)
    inputs<-setNames(list(sl_a4_realize(t,as.list(x),'native',p$observed,s$count)),p$observed)
    est<-sl_e4_evaluate(sl_e4_start(env,inputs,profile),h$estimate_source,profile,id='estimate')
    out$estimate<-list(unit=u,role=s$role,access=ac,result=est,result_sha256=sl_w1e4_hash(est),
         observation_sha256=sl_w1e4_hash(as.list(vapply(x,sl_a4_hex,character(1),USE.NAMES=FALSE))))
    if(est$status!='Available'){out$status<-'EstimateUnavailable';return(out)}
    need(identical(sl_i3_canonical(est$outcome$type),s$role$carrier)&&length(est$outcome$payload$items)==1L&&
         identical(est$outcome$payload$items[[1L]]$kind,'binary64')&&
         identical(s$role$qualifiers$port,sl_i3_canonical(sl_d_port(p$registry,p$method,p$output))),
         'METRIC_ESTIMATE_CARRIER','aligned scalar estimate required')
    out$estimate_bits<-est$outcome$payload$items[[1L]]$bits
    if(ref$status!='ExactRepresentedReference'){out$status<-'ReferenceUnavailable';return(out)}
    out$truth_bits<-ref$outcome$payload$items[[1L]]$bits
    info<-sl_d_derive(h$policy,list(ac$information,ref$access$information))
    access<-sl_d_access(h$policy,p$evaluation,info)
    need(identical(access$status,'authorized')&&!access$oracle,'METRIC_EVALUATION_ACCESS','aligned evaluation information required')
    z<-sl_w2e2_square_local(out$estimate_bits,out$truth_bits)
    out$evaluation_access<-access;out$error_bits<-z$error_bits;out$squared_error_bits<-z$squared_error_bits;out$status<-z$status
    out
}
sl_fixed_normal_sample_local <- function(plan,p,slot,stream_slot=slot){
    h<-plan$identity;need<-sl_w1b_need;slot<-sl_5a_int(slot,0L,h$declared_units-1L)
    i<-slot%/%h$replicates+1L;j<-slot%%h$replicates+1L;s<-p$scenarios[[i]];l<-h$laws[[i]]
    need(identical(l$scenario,s$id)&&identical(l$count,s$count),'METRIC_PLAN_ALIGN','scenario mismatch')
    u<-list(study=p$study,scenario=s$id,replicate=j)
    a<-sl_5a_address(h$namespace,s$id,j,'data',sl_i3_path(sl_key_token(p$study),p$observed))
    stream_slot<-sl_5a_int(stream_slot,0L,h$config$capacity-1L)
    rec<-sl_5a_record(sl_5a_request(a,l$law$contract,as.integer(2L*s$count)),stream_slot)
    c<-sl_5b_at(h$config,rec,0L);b<-sl_5b_draw_local(c,rec$request$budget)
    need(identical(b$cursor$record,rec)&&identical(b$cursor$used,rec$request$budget)&&identical(b$primitive_steps,rec$request$budget),'METRIC_STEPS','fixed primitive consumption required')
    sample<-sl_5c_sample_local(c,l$law,s$count,rec$request$budget,b)
    list(slot=slot,scenario=s,unit=u,sample=sample)
}
sl_w2e2_unit_local <- function(plan,p,profile,slot){
    z<-sl_fixed_normal_sample_local(plan,p,slot)
    r<-sl_w2e2_finish_local(p,z$scenario,plan$identity,z$unit,z$sample,profile)
    list(schema='SimLang-W2E2-unit-contribution-v0.1',plan_id=plan$plan_id,slot=z$slot,receipt=r,receipt_sha256=sl_w1e4_hash(r))
}
sl_w2e2_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),'METRIC_BATCH','one to 24 distinct slots required')
    sl_w2e2_plan_check(plan,source,profile,namespace,revision)
    p<-sl_w2e1_contracts(source,profile,namespace,revision)
    lapply(slots,function(k)sl_w2e2_unit_local(plan,p,profile,k))
}
sl_w2e2_check <- function(receipts,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(receipts,sl_w2e2_execute(plan,source,profile,namespace,revision,slots)),'METRIC_UNIT_REPLAY','contributions differ from source and stream replay')
    invisible(TRUE)
}
