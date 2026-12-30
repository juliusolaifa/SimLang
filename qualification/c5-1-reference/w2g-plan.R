# W2G1: common prospective plan and task envelope over the five qualified
# scientific profiles. A capability selector is not a new scientific engine.
# Existing scientific elaborators remain the authority; no fallback on refusal.
sl_w2g1_capability <- function(source,profile){
    need<-sl_w1b_need
    need(is.raw(source),'W2_PLAN_SOURCE','raw source required')
    ds<-sl_parse(source,profile,'module')$tree$declarations
    tags<-vapply(ds,function(a)a$tag,character(1))
    need(sum(tags=='study_declaration')==1L&&all(tags %in% c('study_declaration','metric_declaration'))&&sum(tags=='metric_declaration')<=1L,
        'W2_PLAN_MODULE','one study and at most one metric declaration required')
    d<-ds[[which(tags=='study_declaration')]];bs<-d$body
    bt<-vapply(bs,function(a)a$tag,character(1))
    block<-function(t){need(sum(bt==t)==1L,'W2_PLAN_COMPONENT','singleton component required');bs[[which(bt==t)]]$body}
    gen<-block('generate');tar<-block('targets')
    draws<-Filter(function(a)a$tag=='draw',gen)
    methods<-bs[bt=='inline_method'];ev<-block('evaluate')
    outputs<-unlist(lapply(methods,function(m)Filter(function(a)a$tag=='output',m$body)),recursive=FALSE,use.names=FALSE)
    call_name<-function(a){a<-sl_b_ungroup(a);if(identical(a$tag,'call')&&identical(a$callee$tag,'name'))a$callee$name else ''}
    flags<-c(hypothesis=length(tar)==1L&&identical(sl_b_type(tar[[1L]]$type)$domain,'Hypothesis'),
        prediction=length(draws)==2L,composition=any(bt=='operation'),
        custom_metric=any(tags=='metric_declaration'),
        terminal_refusal=any(vapply(outputs,function(a)call_name(a$expression)=='require_spread',logical(1))))
    need(sum(flags)==1L,'W2_PLAN_CAPABILITY','exactly one supported scientific capability required; no fallback')
    list(capability=names(flags)[which(flags)],study=d$name,methods=vapply(methods,function(a)a$name,character(1),USE.NAMES=FALSE),
        evaluations=vapply(ev,function(a)a$name,character(1),USE.NAMES=FALSE),
        draws=vapply(draws,function(a)a$name,character(1),USE.NAMES=FALSE))
}
sl_w2g1_compile <- function(source,profile,namespace,revision,metadata=NULL){
    need<-sl_w1b_need
    c0<-sl_w2g1_capability(source,profile);cap<-c0$capability
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    need(if(cap=='hypothesis')!is.null(metadata)else is.null(metadata),'W2_PLAN_METADATA','explicit source-bound test metadata only for hypothesis profile')
    native<-switch(cap,
        hypothesis=sl_w2b3_plan(source,profile,namespace,revision,metadata),
        prediction=sl_w2c2_plan(source,profile,namespace,revision),
        composition=sl_w2d2_plan(source,profile,namespace,revision),
        custom_metric=sl_w2e2_plan(source,profile,namespace,revision),
        terminal_refusal=sl_w2f2_plan(source,profile,namespace,revision))
    h<-native$identity
    B<-if(cap=='hypothesis')h$replication$replicates else h$replicates
    ids<-h$scenario_order;total<-h$declared_units
    mult<-if(cap=='prediction')2L else 1L
    need(identical(native$plan_id,sl_w1e4_hash(h))&&identical(h$namespace,namespace)&&identical(h$revision,revision)&&
        identical(h$source_sha256,digest::digest(source,algo='sha256',serialize=FALSE))&&
        is.integer(B)&&length(B)==1L&&B>=1L&&length(ids)>=1L&&length(ids)<=24L&&!anyDuplicated(ids)&&
        identical(total,as.integer(length(ids)*B))&&total<=12000L&&
        identical(h$config$capacity,as.integer(total*mult))&&!h$config$state_realized&&!h$config$dispatch_authorized,
        'W2_PLAN_ALIGNMENT','validated native plan and complete prospective roster required')
    sl_5a_config_check(h$config)
    key<-function(k,n)sl_key(k,sl_i3_path(namespace,c0$study,n),revision)
    need(identical(h$study,key('study','study')),'W2_PLAN_STUDY','source study identity required')
    methods<-lapply(c0$methods,function(n)key('method',n))
    evaluations<-lapply(c0$evaluations,function(n)key('evaluation',n))
    if(cap=='hypothesis'){
        need(identical(methods,h$methods)&&setequal(lapply(evaluations,sl_key_token),lapply(h$evaluations,sl_key_token)),
            'W2_PLAN_PORTS','native method and evaluation identities required')
        evaluations<-h$evaluations
    }
    blocks<-lapply(seq_along(ids),function(i){
        sid<-ids[[i]];first<-as.integer((i-1L)*B);last<-as.integer(i*B-1L)
        stream<-function(name,visibility,count,law,request=NULL){
            need(is.integer(count)&&length(count)==1L&&count>=1L&&count<=50000L&&
                identical(law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&identical(law$steps_per_sample,2L),
                'W2_PLAN_STREAM','qualified fixed-consumption Normal stream required')
            if(is.null(request))request<-sl_5a_request(sl_5a_address(namespace,sid,1L,'data',sl_i3_path(sl_key_token(h$study),name)),law$contract,as.integer(2L*count))
            need(identical(request,sl_5a_request_check(request))&&identical(request$address$namespace,namespace)&&
                identical(request$address$scenario,sid)&&identical(request$address$replicate,1L)&&
                identical(request$contract,law$contract)&&identical(request$budget,as.integer(2L*count)),
                'W2_PLAN_STREAM_TEMPLATE','aligned native stream template required')
            list(component=name,visibility=visibility,count=count,request_template=request)
        }
        if(cap=='hypothesis'){
            b<-h$blocks[[i]];l<-b$law
            need(identical(b$scenario,sid)&&identical(b$first_slot,first)&&identical(b$last_slot,last)&&identical(b$replications,B),
                'W2_PLAN_BLOCK','inherited W1 full-plan block required')
            streams<-list(stream(c0$draws[[1L]],'observed',l$count,l$law,b$request_template))
        }else{
            l<-h$laws[[i]];need(identical(l$scenario,sid),'W2_PLAN_BLOCK','aligned native scenario required')
            streams<-if(cap=='prediction')list(stream(c0$draws[[1L]],'observed',l$count,l$observed),
                stream(c0$draws[[2L]],'generator_private',1L,l$future))else list(stream(c0$draws[[1L]],'observed',l$count,l$law))
        }
        need(length(streams)==mult&&!anyDuplicated(vapply(streams,function(a)sl_5a_token(a$request_template$address),character(1))),
            'W2_PLAN_STREAMS','distinct native component requests required')
        list(scenario=sid,first_slot=first,last_slot=last,replications=B,streams=streams)
    })
    names(blocks)<-ids
    identity<-list(schema='SimLang-W2G1-common-plan-v0.1',capability=cap,study=h$study,
        source_sha256=h$source_sha256,software_manifest_sha256=h$software_manifest_sha256,
        metadata_sha256=if(is.null(metadata))NULL else sl_w1e4_hash(metadata),namespace=namespace,revision=revision,
        native_plan_id=native$plan_id,replication=list(seed=h$config$seed,replicates=B,scope='per_scenario',policy='fixed'),
        scenario_order=ids,declared_units=total,declared_streams=as.integer(total*mult),streams_per_unit=mult,
        config=h$config,blocks=blocks,methods=methods,evaluations=evaluations,
        allocation='preserve_qualified_native_stream_slots_r1',slot_scope='immutable_complete_plan_not_subset_or_attempt_order')
    list(schema=identity$schema,plan_id=sl_w1e4_hash(identity),identity=identity,native=native,
        identity_encoding='local_R_serialization_v3_not_portable',status='ProspectiveCompleteRoster',
        registered_state_realized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w2g1_check <- function(plan,source,profile,namespace,revision,metadata=NULL){
    sl_w1b_need(identical(plan,sl_w2g1_compile(source,profile,namespace,revision,metadata)),
        'W2_PLAN_REPLAY','common plan differs from independent source reconstruction')
    invisible(TRUE)
}
# Pure projection of a source-reconstructed local plan. No RNG state is opened.
sl_w2g1_task_local <- function(plan,slot)sl_fixed_common_task_local(plan,slot,'SimLang-W2G1-common-task-v0.1')
# Shared pure prospective projection. Native stream templates remain authoritative.
sl_fixed_common_task_local <- function(plan,slot,schema){
    need<-sl_w1b_need;h<-plan$identity
    need(length(slot)==1L,'W2_TASK_SLOT','one scientific unit slot required')
    loc<-sl_w1g1_locations(plan,slot)
    sl_common_task_at_local(plan,slot,schema,loc)
}
# Shared envelope projection from an explicitly validated roster location.
sl_common_task_at_local <- function(plan,slot,schema,loc){
    need<-sl_w1b_need;h<-plan$identity
    b<-h$blocks[[loc$scenario_index]]
    selector<-sl_5e_selector(b$scenario,loc$replication)
    records<-lapply(seq_along(b$streams),function(i){
        s<-b$streams[[i]];a<-s$request_template$address;a$replicate<-loc$replication
        q<-sl_5a_request(a,s$request_template$contract,s$request_template$budget)
        k<-as.integer(slot*h$streams_per_unit+i-1L)
        need(k>=0L&&k<h$config$capacity,'W2_TASK_STREAM_SLOT','declared native stream slot required')
        list(component=s$component,visibility=s$visibility,count=s$count,record=sl_5a_record(q,k))
    })
    identity<-list(plan_id=plan$plan_id,slot=slot,selector=selector,streams=records,methods=h$methods,evaluations=h$evaluations)
    list(schema=schema,task_id=sl_w1e4_hash(identity),identity=identity,
        study=h$study,capability=h$capability,native_plan_id=h$native_plan_id,state_realized=FALSE,dispatch_authorized=FALSE)
}
sl_w2g1_select <- function(plan,source,profile,namespace,revision,slots,metadata=NULL){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'W2_TASK_BATCH','one to 24 distinct integer slots required')
    sl_w2g1_check(plan,source,profile,namespace,revision,metadata)
    sl_w1g1_locations(plan,slots)
    lapply(slots,function(k)sl_w2g1_task_local(plan,k))
}
sl_w2g1_task_check <- function(tasks,plan,source,profile,namespace,revision,slots,metadata=NULL){
    sl_w1b_need(identical(tasks,sl_w2g1_select(plan,source,profile,namespace,revision,slots,metadata)),
        'W2_TASK_REPLAY','tasks differ from independent source and slot projection')
    invisible(TRUE)
}
