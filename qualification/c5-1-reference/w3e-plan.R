# W3E1: prospective planning over the three qualified Wave 3 profiles.
# Structural capability selection, not program names or fallback dispatch.
sl_w3e1_capability <- function(source,profile){
    need<-sl_w1b_need
    need(is.raw(source),'W3_PLAN_SOURCE','raw source required')
    ds<-sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'W3_PLAN_MODULE','one study required')
    d<-ds[[1L]];bs<-d$body;bt<-vapply(bs,function(a)a$tag,character(1))
    block<-function(t){need(sum(bt==t)==1L,'W3_PLAN_COMPONENT','singleton component required');bs[[which(bt==t)]]$body}
    draws<-Filter(function(a)a$tag=='draw',block('generate'));ev<-block('evaluate')
    methods<-bs[bt=='inline_method']
    outputs<-unlist(lapply(methods,function(m)Filter(function(a)a$tag=='output',m$body)),recursive=FALSE,use.names=FALSE)
    call_name<-function(a){a<-sl_b_ungroup(a);if(identical(a$tag,'call')&&identical(a$callee$tag,'name'))a$callee$name else ''}
    ops<-vapply(outputs,function(a)call_name(a$expression),character(1))
    es<-vapply(ev,function(a)call_name(a$expression),character(1))
    flags<-c(quadratic=any(ops=='select_unique'),support_recovery=any(ops=='top_indices'),
        regression_comparison=any(es=='paired_difference')&&any(es=='failure_rate')&&length(methods)==2L)
    need(sum(flags)==1L,'W3_PLAN_CAPABILITY','exactly one scoped capability required; no fallback')
    list(capability=names(flags)[which(flags)],study=d$name,methods=vapply(methods,function(a)a$name,character(1),USE.NAMES=FALSE),
        evaluations=vapply(ev,function(a)a$name,character(1),USE.NAMES=FALSE),draws=vapply(draws,function(a)a$name,character(1),USE.NAMES=FALSE))
}
sl_w3e1_compile <- function(source,profile,namespace,revision){
    need<-sl_w1b_need;c0<-sl_w3e1_capability(source,profile);cap<-c0$capability
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    native<-switch(cap,quadratic=sl_w3b3_plan(source,profile,namespace,revision),
        support_recovery=sl_w3c2_plan(source,profile,namespace,revision),
        regression_comparison=sl_w3d5_plan(source,profile,namespace,revision))
    g<-if(cap=='regression_comparison')native$generation else native
    h<-g$identity;B<-h$replicates;ids<-h$scenario_order;total<-h$declared_units
    mult<-if(cap=='quadratic')1L else 2L
    need(identical(native$plan_id,sl_w1e4_hash(native$identity))&&identical(g$plan_id,sl_w1e4_hash(h))&&
        identical(h$namespace,namespace)&&identical(h$revision,revision)&&
        identical(h$source_sha256,digest::digest(source,algo='sha256',serialize=FALSE))&&
        is.integer(B)&&length(B)==1L&&B>=1L&&length(ids)>=1L&&length(ids)<=24L&&!anyDuplicated(ids)&&
        identical(total,as.integer(length(ids)*B))&&total<=24000L&&
        identical(h$config$capacity,as.integer(total*mult))&&!h$config$state_realized&&!h$config$dispatch_authorized,
        'W3_PLAN_ALIGNMENT','exact native prospective roster required')
    sl_5a_config_check(h$config)
    key<-function(k,n)sl_key(k,sl_i3_path(namespace,c0$study,n),revision)
    need(identical(h$study,key('study','study')),'W3_PLAN_STUDY','aligned source study required')
    methods<-lapply(c0$methods,function(n)key('method',n));evaluations<-lapply(c0$evaluations,function(n)key('evaluation',n))
    registry_id<-NULL
    if(cap=='regression_comparison'){
        registry_id<-native$registry$registry_id
        need(identical(registry_id,native$identity$adapter_registry_id)&&identical(g$plan_id,native$identity$generation_plan_id)&&
            identical(native$identity$scenario_order,ids)&&identical(native$identity$declared_units,total)&&
            identical(native$identity$declared_streams,h$config$capacity)&&!native$identity$scientific_mcse_authorized,
            'W3_PLAN_REGISTRY','runtime-bound integrated plan required')
        p<-sl_w3d1_contracts(source,profile,namespace,revision)
        methods<-p$methods;evaluations<-unname(p$evaluations)
    }
    blocks<-lapply(seq_along(ids),function(i){
        sid<-ids[[i]];first<-as.integer((i-1L)*B);last<-as.integer(i*B-1L)
        if(cap=='quadratic'){
            l<-h$laws[[i]]
            need(identical(l$scenario,sid)&&identical(l$law$steps_per_sample,2L)&&
                identical(l$law$algorithm,'normal-box-muller-cos-two-uniform-r1'),'W3_PLAN_LAW','qualified scalar Normal required')
            a<-sl_5a_address(namespace,sid,1L,'data',sl_i3_path(sl_key_token(h$study),c0$draws[[1L]]))
            streams<-list(list(component=c0$draws[[1L]],visibility='observed',count=l$count,shape=list(l$count),
                algorithm=l$law$algorithm,request_template=sl_5a_request(a,l$law$contract,as.integer(2L*l$count))))
        }else{
            b<-h$blocks[[i]]
            need(identical(b$scenario,sid)&&identical(b$first_slot,first)&&identical(b$last_slot,last),'W3_PLAN_BLOCK','aligned native block required')
            streams<-lapply(b$streams,function(s){
                l<-s$law
                need(identical(l,if(l$law=='StudentT3')sl_w3d2_t3_contract(l$count)else sl_w3c2_normal_contract(l$count,l$dimension,l$law))&&
                    identical(s$request_template$contract,l$contract)&&identical(s$request_template$budget,l$budget),
                    'W3_PLAN_LAW','exact native fixed transform required')
                list(component=s$component,visibility=s$visibility,count=l$count,shape=l$shape,algorithm=l$algorithm,request_template=s$request_template)
            })
        }
        need(length(streams)==mult&&!anyDuplicated(vapply(streams,function(s)sl_5a_token(s$request_template$address),character(1))),
            'W3_PLAN_STREAMS','distinct native requests required')
        for(s in streams){
            r<-s$request_template
            need(identical(r,sl_5a_request_check(r))&&identical(r$address,sl_5a_address(namespace,sid,1L,'data',sl_i3_path(sl_key_token(h$study),s$component)))&&
                identical(s$count,s$shape[[1L]]),'W3_PLAN_STREAM','source-bound stream template required')
        }
        list(scenario=sid,first_slot=first,last_slot=last,replications=B,streams=streams)
    })
    names(blocks)<-ids
    identity<-list(schema='SimLang-W3E1-common-plan-v0.1',capability=cap,study=h$study,source_sha256=h$source_sha256,
        software_manifest_sha256=h$software_manifest_sha256,namespace=namespace,revision=revision,
        native_plan_id=native$plan_id,generation_plan_id=g$plan_id,adapter_registry_id=registry_id,
        replication=list(seed=h$config$seed,replicates=B,scope='per_scenario',policy='fixed'),
        scenario_order=ids,declared_units=total,declared_streams=as.integer(total*mult),streams_per_unit=mult,
        config=h$config,blocks=blocks,methods=methods,evaluations=evaluations,
        allocation='preserve_qualified_native_stream_slots_r1',slot_scope='immutable_complete_plan_not_subset_or_attempt_order')
    list(schema=identity$schema,plan_id=sl_w1e4_hash(identity),identity=identity,native=native,
        identity_encoding='local_R_serialization_v3_not_portable',status='ProspectiveCompleteRoster',
        registered_state_realized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w3e1_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w3e1_compile(source,profile,namespace,revision)),
        'W3_PLAN_REPLAY','common plan differs from source and dependency reconstruction')
    invisible(TRUE)
}
sl_w3e1_task_local <- function(plan,slot){
    t<-sl_fixed_common_task_local(plan,slot,'SimLang-W3E1-common-task-v0.1')
    h<-plan$identity;l<-sl_w1g1_locations(plan,slot);b<-h$blocks[[l$scenario_index]]
    for(i in seq_along(b$streams)){
        t$identity$streams[[i]]$shape<-b$streams[[i]]$shape
        t$identity$streams[[i]]$algorithm<-b$streams[[i]]$algorithm
    }
    native_task_id<-NULL
    if(h$capability!='quadratic'){
        g<-if(h$capability=='regression_comparison')plan$native$generation else plan$native
        u<-sl_fixed_two_component_task_local(g,slot)
        sl_w1b_need(identical(lapply(t$identity$streams,function(s)s$record),lapply(u$identity$streams,function(s)s$record)),
            'W3_TASK_NATIVE','common streams must agree with native task')
        native_task_id<-u$task_id
    }
    t$identity<-c(t$identity,list(native_generation_task_id=native_task_id,adapter_registry_id=h$adapter_registry_id))
    t$task_id<-sl_w1e4_hash(t$identity);t
}
sl_w3e1_select <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'W3_TASK_BATCH','one to 24 distinct integer slots required')
    sl_w3e1_check(plan,source,profile,namespace,revision)
    sl_w1g1_locations(plan,slots)
    lapply(slots,function(k)sl_w3e1_task_local(plan,k))
}
sl_w3e1_task_check <- function(tasks,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(tasks,sl_w3e1_select(plan,source,profile,namespace,revision,slots)),
        'W3_TASK_REPLAY','tasks differ from source and slot projection')
    invisible(TRUE)
}
