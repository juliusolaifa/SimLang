# W4C4: original maximum roster, locally generated Student contributions,
# bounded prefix integration with the qualified conditional controller.
# No external receipt admission or production-sized adaptive campaign.
sl_w4c4_plan <- function(source,profile,namespace,revision){
    p<-sl_w4c1_contracts(source,profile,namespace,revision)
    cs<-sl_w4c2_contract(source,profile,namespace,revision)
    q<-p;q$replication$replicates<-p$replication$maximum;q$evaluation<-p$evaluations[[1L]]
    g<-sl_fixed_normal_scalar_plan_local(q,source,profile,namespace,revision,'SimLang-W4C4-generation-plan-v0.1',FALSE)
    ds<-sl_parse(source,profile,'module')$tree$declarations[[1L]]$body
    st<-Filter(function(a)a$tag=='inline_method',ds)[[1L]]$body
    txt<-rawToChar(source);Encoding(txt)<-'UTF-8'
    expr<-function(a)sl_5d_text(txt,a$expression)
    spec<-list(name=p$method_spec$name,locals=setNames(lapply(st[1:3],expr),vapply(st[1:3],function(a)a$name,character(1))),
        interval=expr(st[[5L]]),estimate=expr(st[[4L]]),spread=p$method_spec$spread,guard=NULL)
    h<-g$identity
    id<-list(schema='SimLang-W4C4-plan-v0.1',source_sha256=p$source_sha256,study=p$study,namespace=namespace,revision=revision,
        software_manifest_sha256=h$software_manifest_sha256,scenario_order=h$scenario_order,
        minimum=p$replication$minimum,maximum=p$replication$maximum,monitor_every=p$replication$monitor_every,
        declared_minimum=p$replication$declared_minimum,declared_maximum=h$declared_units,declared_streams=h$declared_units,
        generation_plan_id=g$plan_id,sequence_contract_id=cs$contract_id,procedure=spec,
        allocation='scenario_then_original_maximum_roster_replication_r1',
        execution_scope='bounded_actual_prefix_not_reduced_monitoring_schedule')
    list(identity=id,plan_id=sl_w1e4_hash(id),generation=g,sequence=cs,
        scientific_admission=FALSE,stopping_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w4c4_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w4c4_plan(source,profile,namespace,revision)),
        'PREC_INTEGRATED_PLAN','source-bound original maximum roster required')
    invisible(TRUE)
}
sl_w4c4_unit_local <- function(plan,p,profile,slot){
    need<-sl_w1b_need;h<-plan$identity
    z<-sl_fixed_normal_sample_local(plan$generation,p,slot)
    sc<-z$scenario;u<-z$unit;sample<-z$sample
    need(identical(sample$start$record$slot,slot)&&identical(sample$cursor$record,sample$start$record)&&
        identical(sample$cursor$used,sample$start$record$request$budget)&&identical(sample$count,sc$count),
        'PREC_SAMPLE_CUSTODY','aligned registered sample required')
    r<-list(unit=u,target=sc$truth$identity,port=sc$role$qualifiers$port,evaluation=p$evaluations[[1L]],
        sample=sample,method=NULL,reference=NULL,membership=NULL,state='Unresolved',reason='GeneratorUnavailable',
        ideal_law_exactness=FALSE,scientific_admission=FALSE)
    if(sample$status=='Available'){
        need(identical(sample$payload$shape,list(sc$count))&&length(sample$payload$items)==sc$count,
            'PREC_OBSERVATION','exact observed extent required')
        x<-vapply(sample$payload$items,function(a){
            need(identical(a$kind,'binary64'),'PREC_OBSERVATION','binary64 observation required')
            v<-sl_a4_unhex(a$bits);need(is.finite(v)&&identical(sl_a4_hex(v),a$bits),'PREC_OBSERVATION','canonical finite observation required');v
        },numeric(1),USE.NAMES=FALSE)
        # Adapt the already-qualified W2F ordinary Student method without
        # creating another numerical implementation or a second method.
        pp<-p;pp$regular<-p$method
        ss<-sc;ss$regular<-sc$role
        ss$typed<-setNames(list(list(locals=sc$typed)),h$procedure$name)
        hh<-list(regular=h$procedure,policy=p$policy,observed_token=p$observed_token,public_token=p$public_token,truth_token=p$truth_token)
        r$method<-sl_w2f2_method_local(pp,ss,hh,u,x,'regular',profile)
        r$reason<-r$method$reason
        if(r$method$status=='Valid'){
            reg<-p$registry;id<-sc$truth$identity;tc<-sl_d_instance_check(reg,id);f<-sc$reference_factor
            sl_d_role_check(reg,sc$role);sl_d_role_check(reg,sc$truth)
            need(identical(id,sc$role$identity)&&identical(id$scope$scenario,sc$id)&&
                identical(id$context[[f]],sl_i3_canonical(list(kind='decimal',exact=sc$design[[f]]$exact)))&&
                identical(sc$reference,sl_d_reference(reg,id,'Exact','source_factor','source_design'))&&
                identical(sc$relation,sl_d_relation(reg,'covers',sc$role,sc$truth,sc$reference)),
                'PREC_REFERENCE','aligned exact source reference required')
            ac<-sl_d_access(p$policy,p$evaluations[[1L]],sl_d_derive(p$policy,list(
                sl_d_information(p$policy,p$observed_token),sl_d_information(p$policy,p$public_token),sl_d_information(p$policy,p$truth_token))))
            need(ac$status=='authorized'&&!ac$oracle,'PREC_REFERENCE_ACCESS','evaluation provenance required')
            o<-sl_a4_realize(tc$carrier,list(sc$design[[f]]$literal),'literal','source_factor')
            exact<-identical(o$status,'Available')&&length(o$payload$items)==1L&&identical(o$payload$items[[1L]]$relation,'exact')
            r$reference<-list(role=sc$truth,descriptor=sc$reference,source_factor=f,outcome=o,access=ac,
                status=if(exact)'ExactRepresentedReference'else'ReferenceUnavailable')
            r$membership<-sl_w2f2_membership_local(r$method,sc$role,r$reference)
            r$state<-if(!exact)'ValidReferenceUnavailable'else if(r$membership$membership==1L)'Covered'else'Uncovered'
            r$reason<-r$membership$reason
        }
    }
    list(schema='SimLang-W4C4-unit-v0.1',plan_id=plan$plan_id,slot=slot,receipt=r,receipt_sha256=sl_w1e4_hash(r))
}
# Local bridge only. Actual receipts are constructed in the same call.
# Structural verification is not an authentication or external admission API.
sl_w4c4_disposition_local <- function(plan,p,q,scenario,replicate){
    need<-sl_w1b_need;h<-plan$identity;i<-match(scenario,h$scenario_order)
    need(!is.na(i),'PREC_SCENARIO','registered scenario required')
    slot<-as.integer((i-1L)*h$maximum+replicate-1L);r<-q$receipt;sc<-p$scenarios[[i]]
    need(identical(q$schema,'SimLang-W4C4-unit-v0.1')&&identical(q$plan_id,plan$plan_id)&&identical(q$slot,slot)&&
        identical(q$receipt_sha256,sl_w1e4_hash(r))&&identical(r$unit,list(study=p$study,scenario=scenario,replicate=replicate))&&
        identical(r$target,sc$truth$identity)&&identical(r$port,sc$role$qualifiers$port)&&identical(r$evaluation,p$evaluations[[1L]])&&
        identical(r$sample$start$record$slot,slot)&&identical(r$sample$start$record$request$address,sl_5a_address(h$namespace,scenario,replicate,'data',sl_i3_path(sl_key_token(p$study),p$observed)))&&
        !r$scientific_admission&&!r$ideal_law_exactness,'PREC_CONTRIBUTION','aligned local unit required')
    need(r$state %in% c('Covered','Uncovered','Unresolved','ValidReferenceUnavailable'),'PREC_CONTRIBUTION_STATE','registered disposition required')
    if(r$state %in% c('Covered','Uncovered','ValidReferenceUnavailable')){
        need(identical(r$method$role,sc$role)&&identical(r$reference$role,sc$truth)&&identical(r$reference$descriptor,sc$reference)&&
            identical(r$membership,sl_w2f2_membership_local(r$method,sc$role,r$reference)),'PREC_CONTRIBUTION_MEMBERSHIP','aligned membership required')
        expected<-if(r$membership$status!='Available')'ValidReferenceUnavailable'else if(r$membership$membership==1L)'Covered'else'Uncovered'
        need(identical(r$state,expected),'PREC_CONTRIBUTION_STATE','membership disposition mismatch')
    }else need(is.null(r$membership),'PREC_CONTRIBUTION_STATE','unresolved membership absent')
    r$state
}
sl_w4c4_run <- function(plan,source,profile,namespace,revision,scenario,limit){
    need<-sl_w1b_need;limit<-sl_5a_int(limit,1L,24L)
    sl_w4c4_plan_check(plan,source,profile,namespace,revision)
    p<-sl_w4c1_contracts(source,profile,namespace,revision);h<-plan$identity
    i<-match(scenario,h$scenario_order);need(!is.na(i),'PREC_SCENARIO','registered scenario required')
    state<-sl_w4c3_open(plan$sequence,source,profile,namespace,revision,scenario)
    units<-list();states<-character()
    for(j in seq_len(limit)){
        slot<-as.integer((i-1L)*h$maximum+j-1L)
        q<-sl_w4c4_unit_local(plan,p,profile,slot)
        v<-sl_w4c4_disposition_local(plan,p,q,scenario,j)
        units[[j]]<-q;states[[j]]<-v
        if(!v %in% c('Covered','Uncovered'))break
    }
    state<-sl_w4c3_append_local(state,plan$sequence,scenario,1L,states)
    id<-list(schema='SimLang-W4C4-prefix-v0.1',plan_id=plan$plan_id,scenario=scenario,
        requested=limit,recorded=as.integer(length(units)),unit_hashes=lapply(units,function(q)q$receipt_sha256),
        controller_state_id=state$state_id)
    list(identity=id,prefix_id=sl_w1e4_hash(id),units=units,controller=state,
        evidence='locally_reconstructed_actual_Student_prefix_not_admitted',scientific_admission=FALSE,
        stopping_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w4c4_check <- function(candidate,plan,source,profile,namespace,revision,scenario,limit){
    sl_w1b_need(identical(candidate,sl_w4c4_run(plan,source,profile,namespace,revision,scenario,limit)),
        'PREC_PREFIX_REPLAY','actual bounded prefix differs from source and stream reconstruction')
    invisible(TRUE)
}
