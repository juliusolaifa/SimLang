# W2F2: source-reconstructed shared observations and explicit terminal refusal.
# No aggregation, durable admission store or external receipt trust.
sl_w2f2_plan <- function(source,profile,namespace,revision){
    p<-sl_w2f1_contracts(source,profile,namespace,revision);need<-sl_w1b_need
    bs<-sl_parse(source,profile,'module')$tree$declarations[[1L]]$body
    block<-function(t)Filter(function(a)a$tag==t,bs)[[1L]]$body
    g<-block('generate')[[1L]];fs<-Filter(function(a)a$tag=='binding',block('design'))
    types<-setNames(lapply(fs,function(a)sl_b_type(a$type)),vapply(fs,function(a)a$name,character(1)))
    text<-rawToChar(source);Encoding(text)<-'UTF-8'
    expr<-function(a)sl_5d_text(text,a$expression)
    methods<-Filter(function(a)a$tag=='inline_method',bs)
    procedure<-function(spec){
        st<-Filter(function(a)identical(a$name,spec$name),methods)[[1L]]$body
        ci<-st[[length(st)]]$expression
        if(!is.null(spec$guard))ci<-sl_b_ungroup(ci)$arguments[[1L]]$expression
        list(name=spec$name,locals=setNames(lapply(st[1:3],expr),vapply(st[1:3],function(a)a$name,character(1))),
            interval=sl_5d_text(text,ci),estimate=if(is.null(spec$estimate))NULL else expr(st[[4L]]),spread=spec$spread,guard=spec$guard)
    }
    laws<-lapply(p$scenarios,function(s){
        env<-list();inputs<-list();conversions<-list()
        for(k in names(types)){
            t<-types[[k]];o<-sl_a4_realize(t,list(s$design[[k]]$literal),'literal',paste0('factor:',k))
            need(o$status=='Available','FAIL_FACTOR_REALIZATION','available represented factor required')
            if(!identical(o$payload$items[[1L]]$relation,'exact')){
                need(identical(k,s$reference_factor)&&identical(o$payload$items[[1L]]$relation,'rounded_unbounded'),'FAIL_FACTOR_REALIZATION','only private mean may use represented sampling bridge')
                v<-sl_a4_unhex(o$payload$items[[1L]]$bits)
                need(is.finite(v)&&!(v==0&&s$design[[k]]$exact$sign!=0L),'FAIL_FACTOR_REALIZATION','finite noncollapsed mean required')
                conversions[[k]]<-list(exact_decimal=s$design[[k]]$exact,literal_outcome=o,represented_bits=sl_a4_hex(v),source_exactness=FALSE)
                o<-sl_a4_realize(t,list(v),'native',paste0('represented-factor:',k))
                need(o$status=='Available','FAIL_FACTOR_REALIZATION','represented bridge unavailable')
            }
            env[[k]]<-sl_c_binding(t,authorized=TRUE);inputs[[k]]<-o
        }
        law<-sl_5c_plan(sl_e4_start(env,inputs,profile),sl_5d_text(text,g$law),profile)
        need(identical(law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&identical(law$steps_per_sample,2L)&&s$count<=50000L,'FAIL_SAMPLER','fixed Normal sampling profile required')
        list(scenario=s$id,count=s$count,law=law,source_mean_conversions=conversions)
    })
    ids<-vapply(p$scenarios,function(s)s$id,character(1),USE.NAMES=FALSE);B<-p$replication$replicates;total<-as.integer(length(ids)*B)
    sources<-unname(p$policy$sources)
    token<-function(name)sl_d_source_token(Filter(function(a)identical(a$id,name),sources)[[1L]])
    obs<-token(p$observed);pub<-token(p$public_count);truth<-token(p$scenarios[[1L]]$reference_factor)
    # Evaluation consumes method provenance, including the public sample size.
    policy<-p$policy
    for(k in unname(p$evaluations))policy<-sl_d_grant(policy,pub,k,'public','required_port_public_provenance')
    h<-list(schema='SimLang-W2F2-plan-v0.1',study=p$study,source_sha256=p$source_sha256,
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        namespace=namespace,revision=revision,scenario_order=ids,replicates=B,declared_units=total,
        config=sl_5a_config(namespace,p$replication$seed,total),laws=laws,regular=procedure(p$regular_spec),restricted=procedure(p$restricted_spec),
        policy=policy,observed_token=obs,public_token=pub,truth_token=truth,allocation='scenario_then_replication_r1')
    list(identity=h,plan_id=sl_w1e4_hash(h),status='ProspectiveCompleteRoster',aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w2f2_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w2f2_plan(source,profile,namespace,revision)),'FAIL_PLAN_REPLAY','source plan differs from replay')
    invisible(TRUE)
}
# Pure scoped adapter: a valid supplied interval is a precondition.
# Never manufacture coverage membership or infer failure from missing inputs.
sl_w2f2_guard_local <- function(interval,spread,guard){
    need<-sl_w1b_need
    need(identical(guard$operation,'require_spread')&&identical(guard$minimum,sl_b_scalar('2')$exact)&&identical(guard$boundary,'success_on_equality'),'FAIL_GUARD_CONTRACT','registered spread contract required')
    out<-list(status='Unresolved',reason='required_operand_unavailable',interval=NULL,spread_bits=NULL,minimum_bits=sl_a4_hex(2.0))
    if(!identical(interval$status,'Available')||!identical(spread$status,'Available'))return(out)
    z<-interval$outcome
    need(identical(z$schema,'SimLang-W1C4-interval-preview-v0.1')&&identical(z$payload$kind,'closed_interval')&&
         identical(spread$outcome$type,sl_c_type('NonnegativeReal'))&&length(spread$outcome$payload$items)==1L,'FAIL_GUARD_OPERAND','valid typed interval and SD required')
    bits<-spread$outcome$payload$items[[1L]]$bits;v<-sl_a4_unhex(bits)
    lo<-sl_a4_unhex(z$payload$lower_bits);hi<-sl_a4_unhex(z$payload$upper_bits)
    need(all(is.finite(c(v,lo,hi)))&&v>=0&&lo<=hi&&identical(sl_a4_hex(v),bits)&&identical(sl_a4_hex(lo),z$payload$lower_bits)&&identical(sl_a4_hex(hi),z$payload$upper_bits),'FAIL_GUARD_OPERAND','canonical finite ordered operands required')
    out$spread_bits<-bits
    if(v<2){out$status<-'TerminalScientificFailure';out$reason<-'sample_spread_below_minimum';return(out)}
    out$status<-'Valid';out$reason<-NULL;out$interval<-interval
    out
}
sl_w2f2_method_local <- function(p,s,h,u,x,which,profile){
    need<-sl_w1b_need;need(which %in% c('regular','restricted'),'FAIL_METHOD','registered procedure required')
    spec<-h[[which]];role<-s[[which]];key<-p[[which]]
    need(is.double(x)&&is.null(attributes(x))&&length(x)==s$count&&all(is.finite(x)),'FAIL_OBSERVATION','finite represented observation required')
    info<-sl_d_derive(h$policy,list(sl_d_information(h$policy,h$observed_token),sl_d_information(h$policy,h$public_token)))
    ac<-sl_d_access(h$policy,key,info)
    deny<-sl_d_access(h$policy,key,sl_d_information(h$policy,h$truth_token))
    need(identical(ac$status,'authorized')&&!ac$oracle&&identical(deny$status,'denied'),'FAIL_METHOD_ACCESS','observed and public information only')
    t<-sl_c_type('Real',list(sl_c_dim(s$count)));n<-p$public_count;nt<-sl_c_type('PositiveInteger')
    env<-setNames(list(sl_c_binding(t,authorized=TRUE),sl_c_binding(nt,authorized=TRUE)),c(p$observed,n))
    inputs<-setNames(list(sl_a4_realize(t,as.list(x),'native',p$observed,s$count),
        sl_a4_realize(nt,list(s$design[[n]]$literal),'literal',paste0('public:',n))),c(p$observed,n))
    base<-sl_e4_start(env,inputs,profile);state<-sl_e4_replay(base,profile)
    out<-list(unit=u,role=role,access=ac,observation_sha256=sl_w1e4_hash(as.list(vapply(x,sl_a4_hex,character(1),USE.NAMES=FALSE))),
        locals=list(),estimate=NULL,candidate_interval=NULL,guard=NULL,interval=NULL,status='Unresolved',reason='local_unavailable')
    for(k in names(spec$locals)){
        a<-sl_w1c4_core(base,state,spec$locals[[k]],profile,paste0(which,':',k))
        out$locals[[k]]<-a
        if(a$status!='Available')return(out)
        need(identical(a$outcome$type,s$typed[[spec$name]]$locals[[k]]$type),'FAIL_LOCAL_CARRIER','realized local type mismatch')
        state<-sl_w1c4_add(state,k,a)
    }
    if(!is.null(spec$estimate)){
        out$estimate<-sl_w1c4_core(base,state,spec$estimate,profile,paste0(which,':estimate'))
        if(out$estimate$status=='Available')need(identical(sl_i3_canonical(out$estimate$outcome$type),s$estimate$carrier),'FAIL_ESTIMATE_CARRIER','aligned estimate required')
    }
    ci<-sl_w1c4_core(base,state,spec$interval,profile,paste0(which,':interval'))
    out$candidate_interval<-ci;out$reason<-'interval_unavailable'
    if(ci$status!='Available')return(out)
    need(identical(ci$outcome$type,role$carrier)&&identical(ci$outcome$payload$kind,'closed_interval'),'FAIL_INTERVAL_CARRIER','aligned represented confidence interval required')
    if(is.null(spec$guard)){
        out$interval<-ci;out$status<-'Valid';out$reason<-NULL
    }else{
        a<-sl_w2f2_guard_local(ci,out$locals[[spec$spread]],spec$guard)
        out$guard<-a;out$interval<-a$interval;out$status<-a$status;out$reason<-a$reason
    }
    out
}
sl_w2f2_reference_local <- function(p,s,h){
    need<-sl_w1b_need;reg<-p$registry
    for(role in list(s$regular,s$restricted,s$truth))sl_d_role_check(reg,role)
    id<-s$truth$identity;tc<-sl_d_instance_check(reg,id);k<-s$reference_factor
    need(identical(id,s$regular$identity)&&identical(id,s$restricted$identity)&&identical(id$scope$scenario,s$id)&&
         identical(id$context[[k]],sl_i3_canonical(list(kind='decimal',exact=s$design[[k]]$exact)))&&
         identical(s$reference,sl_d_reference(reg,id,'Exact','source_factor','source_design'))&&
         identical(s$regular_relation,sl_d_relation(reg,'covers',s$regular,s$truth,s$reference))&&
         identical(s$restricted_relation,sl_d_relation(reg,'covers',s$restricted,s$truth,s$reference)),
         'FAIL_REFERENCE_ALIGNMENT','aligned exact source reference required')
    ac<-sl_d_access(h$policy,p$evaluations[[1L]],sl_d_information(h$policy,h$truth_token))
    need(identical(ac$status,'authorized')&&!ac$oracle,'FAIL_REFERENCE_ACCESS','evaluation-only truth required')
    o<-sl_a4_realize(tc$carrier,list(s$design[[k]]$literal),'literal','source_factor')
    exact<-identical(o$status,'Available')&&length(o$payload$items)==1L&&identical(o$payload$items[[1L]]$relation,'exact')
    list(role=s$truth,descriptor=s$reference,source_factor=k,outcome=o,access=ac,status=if(exact)'ExactRepresentedReference'else'ReferenceUnavailable')
}
# Membership is separate from terminal procedure status. No membership on refusal.
sl_w2f2_membership_local <- function(method,role,ref){
    need<-sl_w1b_need
    need(identical(method$role,role)&&identical(role$identity,ref$role$identity)&&method$status %in% c('Valid','TerminalScientificFailure','Unresolved'),'FAIL_MEMBERSHIP_ROLE','aligned method and truth required')
    out<-list(port=role$qualifiers$port,method_status=method$status,status='Withheld',reason=method$reason,membership=NULL)
    if(method$status!='Valid'){
        need(is.null(method$interval),'FAIL_MEMBERSHIP_REFUSAL','nonvalid port cannot carry an interval')
        return(out)
    }
    need(identical(method$interval$status,'Available'),'FAIL_MEMBERSHIP_INTERVAL','valid interval required')
    if(ref$status!='ExactRepresentedReference'){out$reason<-'ReferenceUnavailable';return(out)}
    z<-method$interval$outcome$payload
    out$membership<-sl_w1d3_membership(z$lower_bits,z$upper_bits,ref$outcome$payload$items[[1L]]$bits)
    out$status<-'Available';out$reason<-NULL;out
}
sl_w2f2_finish_local <- function(p,s,h,u,sample,profile){
    need<-sl_w1b_need
    need(identical(u$study,p$study)&&identical(u$scenario,s$id)&&identical(sample$count,s$count)&&
         identical(sample$start$record$request$address,sl_5a_address(h$namespace,s$id,u$replicate,'data',sl_i3_path(sl_key_token(p$study),p$observed)))&&
         identical(sample$start$record$slot,as.integer((match(s$id,h$scenario_order)-1L)*h$replicates+u$replicate-1L)),'FAIL_CUSTODY','aligned source unit and sample required')
    out<-list(unit=u,sample=sample,regular=NULL,restricted=NULL,reference=NULL,memberships=NULL,status='GeneratorUnavailable',
        ideal_law_exactness=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
    if(sample$status!='Available')return(out)
    need(identical(sample$payload$shape,list(s$count))&&length(sample$payload$items)==s$count,'FAIL_SAMPLE','sample shape mismatch')
    x<-vapply(sample$payload$items,function(a){
        v<-sl_a4_unhex(a$bits);need(identical(a$kind,'binary64')&&is.finite(v)&&identical(sl_a4_hex(v),a$bits),'FAIL_SAMPLE','canonical observations required');v
    },numeric(1),USE.NAMES=FALSE)
    out$regular<-sl_w2f2_method_local(p,s,h,u,x,'regular',profile)
    out$restricted<-sl_w2f2_method_local(p,s,h,u,x,'restricted',profile)
    out$reference<-sl_w2f2_reference_local(p,s,h)
    out$memberships<-list(regular=sl_w2f2_membership_local(out$regular,s$regular,out$reference),restricted=sl_w2f2_membership_local(out$restricted,s$restricted,out$reference))
    out$status<-'RecordedMethodOutcomes';out
}
sl_w2f2_unit_local <- function(plan,p,profile,slot){
    h<-plan$identity;need<-sl_w1b_need;slot<-sl_5a_int(slot,0L,h$declared_units-1L)
    i<-slot%/%h$replicates+1L;j<-slot%%h$replicates+1L;s<-p$scenarios[[i]];l<-h$laws[[i]]
    need(identical(l$scenario,s$id)&&identical(l$count,s$count),'FAIL_PLAN_ALIGN','scenario mismatch')
    u<-list(study=p$study,scenario=s$id,replicate=j)
    a<-sl_5a_address(h$namespace,s$id,j,'data',sl_i3_path(sl_key_token(p$study),p$observed))
    rec<-sl_5a_record(sl_5a_request(a,l$law$contract,as.integer(2L*s$count)),slot)
    c<-sl_5b_at(h$config,rec,0L);b<-sl_5b_draw_local(c,rec$request$budget)
    need(identical(b$cursor$record,rec)&&identical(b$cursor$used,rec$request$budget)&&identical(b$primitive_steps,rec$request$budget),'FAIL_STEPS','fixed primitive consumption required')
    sample<-sl_5c_sample_local(c,l$law,s$count,rec$request$budget,b)
    r<-sl_w2f2_finish_local(p,s,h,u,sample,profile)
    list(schema='SimLang-W2F2-unit-outcomes-v0.1',plan_id=plan$plan_id,slot=slot,receipt=r,receipt_sha256=sl_w1e4_hash(r))
}
sl_w2f2_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),'FAIL_BATCH','one to 24 distinct slots required')
    sl_w2f2_plan_check(plan,source,profile,namespace,revision)
    p<-sl_w2f1_contracts(source,profile,namespace,revision)
    lapply(slots,function(k)sl_w2f2_unit_local(plan,p,profile,k))
}
sl_w2f2_check <- function(receipts,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(receipts,sl_w2f2_execute(plan,source,profile,namespace,revision,slots)),'FAIL_UNIT_REPLAY','outcomes differ from source and stream replay')
    invisible(TRUE)
}
