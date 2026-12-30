# W4D1: common prospective task envelope, not common scientific semantics.
sl_w4d1_capability <- function(source,profile){
    need<-sl_w1b_need;need(is.raw(source),'W4_PLAN_SOURCE','raw source required')
    ds<-sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'W4_PLAN_MODULE','one study required')
    d<-ds[[1L]];bs<-d$body;tags<-vapply(bs,function(a)a$tag,character(1))
    block<-function(t){need(sum(tags==t)==1L,'W4_PLAN_COMPONENT','singleton component required');bs[[which(tags==t)]]$body}
    rp<-block('replication')
    outputs<-unlist(lapply(bs[tags=='inline_method'],function(m)Filter(function(a)a$tag=='output',m$body)),recursive=FALSE,use.names=FALSE)
    call_name<-function(a){a<-sl_b_ungroup(a);if(identical(a$tag,'call')&&identical(a$callee$tag,'name'))a$callee$name else ''}
    flags<-c(nested_bootstrap=any(vapply(outputs,function(a)call_name(a$expression)=='bootstrap_interval',logical(1))),
        sequential_precision=any(vapply(rp,function(a)a$tag=='until',logical(1))))
    need(sum(flags)==1L,'W4_PLAN_CAPABILITY','exactly one scoped capability required; no fallback')
    list(capability=names(flags)[which(flags)],study=d$name)
}
sl_w4d1_compile <- function(source,profile,namespace,revision){
    need<-sl_w1b_need;c0<-sl_w4d1_capability(source,profile);cap<-c0$capability
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    nested<-identical(cap,'nested_bootstrap')
    if(nested){
        native<-sl_w4b2_plan(source,profile,namespace,revision);p<-sl_w4b1_contracts(source,profile,namespace,revision)
        g<-native$outer;mult<-2L
        replication<-list(policy='fixed_outer_nested_inner',scope='per_scenario',seed=p$replication$seed,
            replicates=p$replication$replicates,inner_replicates=999L)
        minimum<-p$replication$declared_outer;inner<-p$replication$declared_inner;sequence_id<-NULL
    }else{
        native<-sl_w4c4_plan(source,profile,namespace,revision);p<-sl_w4c1_contracts(source,profile,namespace,revision)
        g<-native$generation;mult<-1L
        replication<-list(policy='sequential_precision',scope='per_scenario',seed=p$replication$seed,
            minimum=p$replication$minimum,maximum=p$replication$maximum,monitor_every=p$replication$monitor_every,
            looks=p$replication$looks,width_goal_ticks=100L,grid_denominator=10000L)
        minimum<-p$replication$declared_minimum;inner<-NULL;sequence_id<-native$sequence$contract_id
    }
    h<-g$identity;B<-h$replicates;ids<-h$scenario_order;total<-h$declared_units
    need(identical(g$plan_id,sl_w1e4_hash(h))&&identical(native$plan_id,sl_w1e4_hash(native$identity))&&
        identical(h$study,p$study)&&identical(h$namespace,namespace)&&identical(h$revision,revision)&&
        identical(h$source_sha256,p$source_sha256)&&identical(total,as.integer(length(ids)*B))&&
        identical(h$config$capacity,as.integer(total*mult))&&total<=1000000L&&!anyDuplicated(ids),
        'W4_PLAN_ALIGNMENT','source-bound native roster required')
    sl_5a_config_check(h$config)
    if(nested){
        need(B==replication$replicates&&minimum==total&&inner==total*999L&&
            identical(native$identity$outer_plan_id,g$plan_id),'W4_FIXED_ROSTER','fixed outer and inner counts required')
    }else{
        need(B==replication$maximum&&minimum==length(ids)*replication$minimum&&
            identical(native$identity$generation_plan_id,g$plan_id)&&identical(native$identity$sequence_contract_id,sequence_id)&&
            identical(replication$looks,sl_w4c2_procedure()$looks),'W4_ADAPTIVE_ROSTER','original maximum capacity and exact looks required')
    }
    blocks<-lapply(seq_along(ids),function(i){
        sc<-p$scenarios[[i]];l<-h$laws[[i]];sid<-ids[[i]]
        need(identical(sc$id,sid)&&identical(l$scenario,sid)&&identical(l$count,sc$count)&&
            identical(l$law$algorithm,'normal-box-muller-cos-two-uniform-r1'),'W4_PLAN_LAW','qualified scalar Normal required')
        a<-sl_5a_address(namespace,sid,1L,'data',sl_i3_path(sl_key_token(h$study),p$observed))
        r<-sl_5a_request(a,l$law$contract,as.integer(2L*sc$count))
        streams<-list(list(component=p$observed,visibility='observed',count=sc$count,shape=list(sc$count),
            algorithm=l$law$algorithm,request_template=r))
        procedure<-NULL;monitor<-NULL
        if(nested){
            b<-native$identity$blocks[[i]]
            need(identical(b$data_request,r)&&identical(b$scenario,sid)&&identical(b$procedure,sc$procedure)&&
                identical(b$inner_request$budget,sc$procedure$randomization$budget),'W4_PLAN_INNER','aligned native nested request required')
            procedure<-b$procedure
            streams[[2L]]<-list(component='empirical_indices',visibility='method_private',count=999L,
                shape=list(999L,sc$count),algorithm='bounded_four_position_rejection_r1',request_template=b$inner_request)
        }else{
            monitor<-native$sequence$identity$rows[[i]]
            need(identical(monitor$scenario,sid)&&identical(monitor$target,sc$truth$identity)&&
                identical(monitor$port,sc$role$qualifiers$port),'W4_PLAN_MONITOR','aligned scenario monitor required')
        }
        for(z in streams)need(identical(z$request_template,sl_5a_request_check(z$request_template))&&
            identical(z$request_template$address$scenario,sid)&&identical(z$request_template$address$replicate,1L),
            'W4_PLAN_STREAM','canonical request template required')
        list(scenario=sid,first_slot=as.integer((i-1L)*B),last_slot=as.integer(i*B-1L),roster_capacity=B,
            streams=streams,procedure=procedure,monitor=monitor,target=sc$truth$identity,port=sc$role$qualifiers$port)
    });names(blocks)<-ids
    id<-list(schema='SimLang-W4D1-common-plan-v0.1',capability=cap,study=h$study,source_sha256=h$source_sha256,
        software_manifest_sha256=h$software_manifest_sha256,namespace=namespace,revision=revision,native_plan_id=native$plan_id,
        generation_plan_id=g$plan_id,sequence_contract_id=sequence_id,replication=replication,
        scenario_order=ids,roster_per_scenario=B,declared_minimum=minimum,declared_units=total,
        declared_streams=as.integer(total*mult),declared_inner=inner,streams_per_unit=mult,
        config=h$config,blocks=blocks,methods=list(p$method),evaluations=unname(p$evaluations),
        allocation='preserve_qualified_native_stream_slots_r1',slot_scope='prospective_capacity_not_execution_permission')
    list(schema=id$schema,plan_id=sl_w1e4_hash(id),identity=id,native=native,
        identity_encoding='local_R_serialization_v3_not_portable',status='ProspectiveRoster',
        registered_state_realized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w4d1_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w4d1_compile(source,profile,namespace,revision)),
        'W4_PLAN_REPLAY','common plan differs from source reconstruction')
    invisible(TRUE)
}
sl_w4d1_task_local <- function(plan,slot){
    h<-plan$identity;slot<-sl_5a_int(slot,0L,h$declared_units-1L);B<-h$roster_per_scenario
    loc<-list(scenario_index=as.integer(slot%/%B+1L),replication=as.integer(slot%%B+1L))
    t<-sl_common_task_at_local(plan,slot,'SimLang-W4D1-common-task-v0.1',loc)
    b<-h$blocks[[loc$scenario_index]]
    for(i in seq_along(b$streams)){
        t$identity$streams[[i]]$shape<-b$streams[[i]]$shape
        t$identity$streams[[i]]$algorithm<-b$streams[[i]]$algorithm
    }
    native_id<-NULL
    if(h$capability=='nested_bootstrap'){
        u<-sl_w4b2_task_local(plan$native,slot)
        sl_w1b_need(identical(lapply(t$identity$streams,function(s)s$record),u$identity$streams),
            'W4_TASK_NATIVE','native nested stream parity required')
        native_id<-u$task_id
    }
    t$identity<-c(t$identity,list(native_generation_task_id=native_id,sequence_contract_id=h$sequence_contract_id,
        replication_policy=h$replication$policy,monitoring_look=if(is.null(b$monitor))NULL else loc$replication%%h$replication$monitor_every==0L,
        target=b$target,port=b$port))
    t$task_id<-sl_w1e4_hash(t$identity);t
}
sl_w4d1_select <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'W4_TASK_BATCH','one to 24 distinct integer slots required')
    sl_w4d1_check(plan,source,profile,namespace,revision)
    lapply(slots,function(k)sl_w4d1_task_local(plan,k))
}
sl_w4d1_task_check <- function(tasks,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(tasks,sl_w4d1_select(plan,source,profile,namespace,revision,slots)),
        'W4_TASK_REPLAY','task projection differs from original roster')
    invisible(TRUE)
}
