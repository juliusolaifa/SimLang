# Bounded full-cohort orchestration. No new executor or automatic replacement.
sl_6d_profile<-function()sl_installed_profile()
sl_6d_need<-sl_6a_need
sl_6d_roster<-function(h){
  ids<-vapply(h$scenarios,identity,character(1),USE.NAMES=FALSE)
  n<-sl_c5_roster_extent(ids,h$replicates,1L,h$config$capacity,FALSE)
  out<-list();for(s in ids)for(r in seq_len(h$replicates))out[[length(out)+1L]]<-sl_5e_selector(s,r)
  out
}
sl_6d_start<-function(source,namespace,revision,procedure,capacity=24L,profile=sl_6d_profile()){
  sl_6c_contract(procedure)
  s<-sl_5e_start(source,namespace,revision,capacity,profile)
  q<-sl_6a_contract(s$header,profile)
  sl_6d_need(isTRUE(q$supported),'STUDY_SCOPE','qualified sample-mean study required')
  roster<-sl_6d_roster(s$header)
  sl_5e_register(s,roster,profile)
}
sl_6d_check<-function(s,profile=sl_6d_profile()){
  s<-sl_5e_check(s,profile);roster<-sl_6d_roster(s$header)
  q<-sl_6a_contract(s$header,profile)
  sl_6d_need(isTRUE(q$supported),'STUDY_SCOPE','qualified sample-mean study required')
  sl_6d_need(identical(lapply(s$units,function(u)u$selector),roster),'FIXED_ROSTER','complete canonical registration required')
  sl_6d_need(length(s$events)>0L&&identical(s$events[[1L]],sl_5e_event('register',selectors=roster))&&sum(vapply(s$events,function(e)identical(e$kind,'register'),logical(1)))==1L,'FIXED_ROSTER','exact single initial registration required')
  s
}
sl_6d_pending<-function(s,profile=sl_6d_profile()){
  s<-sl_6d_check(s,profile)
  lapply(Filter(function(u)is.null(u$accepted)&&!length(u$conflicts),s$units),function(u)u$selector)
}
# A NULL selection means the complete remaining pending roster, not new draws.
# Non-NULL selections permit bounded interruption between tasks.
sl_6d_run<-function(s,selectors=NULL,profile=sl_6d_profile()){
  s<-sl_6d_check(s,profile)
  sl_6d_need(is.null(s$active),'ACTIVE','resolve open attempt explicitly')
  if(is.null(selectors))selectors<-sl_6d_pending(s,profile)
  sl_5e_run(s,selectors,profile)
}
sl_6d_interrupt<-function(s,reason,profile=sl_6d_profile()){
  s<-sl_6d_check(s,profile);sl_6d_need(!is.null(s$active),'ACTIVE','no open attempt')
  sl_5e_interrupt(s,s$active,reason,profile)
}
sl_6d_save<-function(s,path,profile=sl_6d_profile())sl_5e_save(sl_6d_check(s,profile),path,profile)
sl_6d_restore<-function(path,profile=sl_6d_profile())sl_6d_check(sl_5e_restore(path,profile),profile)
sl_6d_result<-function(s,procedure,profile=sl_6d_profile()){
  s<-sl_6d_check(s,profile);sl_6c_contract(procedure)
  a<-sl_6a_admit(s,profile);b<-sl_6b_evaluate(a,s,profile);c<-sl_6c_evaluate(b,s,procedure,profile)
  pending<-a$counts$Pending;admitted<-a$counts$Admitted
  status<-if(pending>0L)'Incomplete'else if(admitted!=a$declared)'CompleteWithNonadmission'else 'CompleteAdmitted'
  list(schema='SimLang-I6D-study-v0.1',status=status,declared=a$declared,registered=a$registered,admitted=admitted,counts=a$counts,uncertainty=c,scope='bounded_fixed_normal_mean_serial',dispatch_authorized=FALSE)
}
sl_6d_result_check<-function(view,s,profile=sl_6d_profile()){
  z<-sl_6d_result(s,view$uncertainty$contract$id,profile)
  sl_6d_need(identical(view,z),'STUDY_RESULT_INTEGRITY','stale or changed scientific study result');z
}

# C5.1 R02: common compact rectangular prospective roster. R01 still
# owns the request, immutable record and RNG realization. Source-specific
# compilers own all scientific semantics and authorization.
sl_c5_roster_extent <- function(ids,B,mult,capacity,exact_capacity=TRUE){
    need<-sl_w1b_need
    one<-function(x)is.integer(x)&&is.null(attributes(x))&&length(x)==1L&&!is.na(x)&&x>=1L
    need(is.character(ids)&&is.null(attributes(ids))&&length(ids)>=1L&&!anyNA(ids)&&all(nzchar(ids))&&!anyDuplicated(ids)&&
        one(B)&&one(mult)&&one(capacity)&&capacity<=1000000L&&is.logical(exact_capacity)&&length(exact_capacity)==1L&&!is.na(exact_capacity),
        'FIXED_COHORT_CAPACITY','positive exact rectangular roster and allocation capacity required')
    n<-as.double(length(ids))*B;streams<-n*mult
    need(streams<=capacity&&(!exact_capacity||streams==capacity),'FIXED_COHORT_CAPACITY','complete declared roster must fit frozen allocation capacity')
    list(units=as.integer(n),streams=as.integer(streams))
}
# Pure slot mapping does not authorize execution; adaptive maximum capacity
# is not a completed cohort. Never derive scientific order from attempts.
sl_c5_roster_location <- function(plan,slots){
    need<-sl_w1b_need;h<-plan$identity
    B<-if(is.null(h$roster_per_scenario))h$replication$replicates else h$roster_per_scenario
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
        is.integer(slots)&&is.null(attributes(slots))&&length(slots)>0L&&!anyNA(slots)&&
        all(slots>=0L&slots<h$declared_units),'FULL_PLAN_SLOT','zero-based integer slots within the complete plan required')
    list(scenario_index=as.integer(slots %/% B+1L),replication=as.integer(slots %% B+1L))
}
sl_c5_roster_batch <- function(slots,code,message){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&
        !anyNA(slots)&&!anyDuplicated(slots),code,message)
    invisible(TRUE)
}
# Validate the common rectangular envelope once at source reconstruction.
# This is not a generic admission API or proof that a rehashed caller plan
# is source-derived. Existing public replay entry points remain mandatory.
sl_c5_roster_plan_local <- function(plan,exact_capacity=TRUE){
    need<-sl_w1b_need;h<-plan$identity
    B<-if(is.null(h$roster_per_scenario))h$replication$replicates else h$roster_per_scenario
    mult<-if(is.null(h$streams_per_unit))1L else h$streams_per_unit
    e<-sl_c5_roster_extent(h$scenario_order,B,mult,h$config$capacity,exact_capacity)
    need(identical(plan$plan_id,sl_w1e4_hash(h))&&identical(plan$schema,h$schema)&&
        identical(e$units,h$declared_units)&&
        (is.null(h$declared_streams)||identical(e$streams,h$declared_streams))&&
        identical(h$config$namespace,h$namespace)&&
        identical(h$config$seed,h$replication$seed)&&
        isFALSE(plan$registered_state_realized)&&isFALSE(plan$scientific_admission)&&isFALSE(plan$dispatch_authorized)&&
        identical(names(h$blocks),h$scenario_order),'RUNTIME_PLAN_ALIGNMENT','exact source-constructed prospective roster required')
    sl_5a_config_check(h$config)
    for(i in seq_along(h$blocks)){
        b<-h$blocks[[i]];count<-if(is.null(b$roster_capacity))b$replications else b$roster_capacity
        need(identical(b$scenario,h$scenario_order[[i]])&&identical(b$first_slot,as.integer((i-1L)*B))&&
            identical(b$last_slot,as.integer(i*B-1L))&&identical(count,B),
            'RUNTIME_PLAN_BLOCK','exact ordered complete block required')
        templates<-if(is.null(b$streams))list(b$request_template)else lapply(b$streams,function(s)s$request_template)
        need(length(templates)==mult,'RUNTIME_PLAN_STREAMS','exact native stream multiplicity required')
        for(q in templates){
            sl_5a_request_check(q)
            need(identical(q$address$namespace,h$namespace)&&identical(q$address$scenario,b$scenario)&&
                identical(q$address$replicate,1L),'RUNTIME_PLAN_STREAMS','aligned prospective template required')
        }
        need(!anyDuplicated(vapply(templates,function(q)sl_5a_token(q$address),character(1))),
            'RUNTIME_PLAN_STREAMS','distinct native stream identities required')
    }
    plan
}
# R02 invokes R01's established request/record constructor. No change to
# slot order, address, operation contract, budget or stream state.
sl_c5_project_record <- function(template,replication,stream_slot){
    a<-template$address;a$replicate<-replication
    sl_5a_record(sl_5a_request(a,template$contract,template$budget),stream_slot)
}
sl_c5_common_task_at_local <- function(plan,slot,schema,loc){
    need<-sl_w1b_need;h<-plan$identity
    b<-h$blocks[[loc$scenario_index]]
    selector<-sl_5e_selector(b$scenario,loc$replication)
    records<-lapply(seq_along(b$streams),function(i){
        s<-b$streams[[i]]
        k<-as.integer(slot*h$streams_per_unit+i-1L)
        need(k>=0L&&k<h$config$capacity,'W2_TASK_STREAM_SLOT','declared native stream slot required')
        list(component=s$component,visibility=s$visibility,count=s$count,record=sl_c5_project_record(s$request_template,loc$replication,k))
    })
    identity<-list(plan_id=plan$plan_id,slot=slot,selector=selector,streams=records,methods=h$methods,evaluations=h$evaluations)
    list(schema=schema,task_id=sl_w1e4_hash(identity),identity=identity,
        study=h$study,capability=h$capability,native_plan_id=h$native_plan_id,state_realized=FALSE,dispatch_authorized=FALSE)
}

# C5.2 R02: ephemeral, source-bound producer-port realization. Callbacks
# are internal closures built by the qualified scientific adapter, not a
# public operation extension or authorization mechanism. No persistent
# memoization, cross-unit reuse or automatic retry of unavailable results.
sl_c5_producer_records_local <- function(unit,ports,sources,authorize,realize){
    need<-sl_w1b_need
    keys<-names(ports)
    need(is.list(ports)&&length(ports)>0L&&is.character(keys)&&!anyNA(keys)&&
        all(nzchar(keys))&&!anyDuplicated(keys)&&identical(names(sources),keys)&&
        is.list(sources)&&all(vapply(sources,function(x)is.character(x)&&length(x)==1L&&!is.na(x),logical(1)))&&
        !anyDuplicated(lapply(ports,function(p)p$port)),
        'COMP_OPERATION_CUSTODY','distinct ordered source producer ports required')
    rows<-list()
    for(k in keys){
        port<-ports[[k]];ac<-authorize(port)
        need(identical(ac$status,'authorized')&&!ac$oracle,'COMP_ACCESS','operation information not authorized')
        r<-realize(k,sources[[k]])
        if(r$status=='Available')need(identical(r$outcome$type,port$type),'COMP_PORT_TYPE','realized port carrier mismatch')
        rows[[k]]<-list(unit=unit,port=port$port,type=port$type,source=sources[[k]],
            information=ac$information,result=r,result_sha256=sl_w1e4_hash(r))
    }
    rows
}
# Consumer reads the original record only. C03 supplies the authorization
# and exact local port relation; C04 independently checks admission.
# Structural integrity is not authentication or foreign receipt admission.
sl_c5_producer_read_local <- function(ops,unit,operation,ports,sources,name,local_port,access){
    need<-sl_w1b_need
    need(identical(ops$unit,unit)&&identical(ops$operation,operation)&&
        identical(names(ops$ports),names(ports))&&identical(names(sources),names(ports))&&
        is.character(name)&&length(name)==1L&&!is.na(name)&&name %in% names(ports),
        'COMP_OPERATION_CUSTODY','same unit and exact operation inventory required')
    a<-ops$ports[[name]];port<-ports[[name]]
    need(identical(a$unit,unit)&&identical(a$port,port$port)&&identical(a$type,port$type)&&
         identical(a$source,sources[[name]])&&
         identical(a$result_sha256,sl_w1e4_hash(a$result))&&identical(access$status,'authorized')&&!access$oracle&&
         identical(a$information$sources,access$information$sources)&&identical(a$port,local_port$port)&&
         identical(a$type,local_port$type)&&
         (a$result$status!='Available'||identical(a$result$outcome$type,a$type)),
         'COMP_ALIAS_CUSTODY','aligned source operation record required')
    a
}

# C5.4 R02: shared bounded compact-event lifecycle; no scientific fallback.
sl_c5_executor_reason <- function(q)
    paste0('executor_error:',if(is.character(q$code)&&length(q$code)==1L&&!is.na(q$code))q$code else 'HOST_ERROR')
sl_c5_event_run_local <- function(path,plan,s,slots,retry,validate,execute,
                                     apply=sl_w1g3_apply_local,continue_after=function(s,slot)TRUE){
    need<-sl_w1b_need
    need(is.null(s$active)&&all(s$status[slots+1L]==if(retry)'Interrupted'else'Pending')&&all(s$attempts[slots+1L]<s$header$max_attempts),
        'LEDGER_SELECTION','resolve active attempts; no implicit retry or replacement')
    for(slot in slots){
        a<-s$attempts[slot+1L]+1L;s<-sl_w1g3_append_local(path,plan,s,'begin',slot,a,list(retry=retry),validate,apply)
        q<-tryCatch({v<-execute(slot);validate(v,plan,slot);v},error=function(e)e)
        if(inherits(q,'error')){
            s<-sl_w1g3_append_local(path,plan,s,'interrupt',slot,a,list(reason=sl_c5_executor_reason(q)),validate,apply);break
        }
        s<-sl_w1g3_append_local(path,plan,s,'finish',slot,a,q,validate,apply)
        if(!continue_after(s,slot))break
    }
    s
}

# C5.7 R02: prospective work inventory of an internally reconstructed
# source pair. Counts assume all compatible records are retained and
# available, and every required computation succeeds. Not measured work.
sl_c5_extension_work_local <- function(ctx){
    h<-ctx$plan$identity;B<-h$destination_replicates
    need<-sl_w1b_need
    need(identical(names(h$rows),names(ctx$destination$rows))&&
        identical(h$origin_contract,ctx$origin$contract_id)&&
        identical(h$destination_contract,ctx$destination$contract_id)&&
        identical(ctx$plan$plan_id,sl_w1e4_hash(h)),
        'EXT_WORK_CONTEXT','aligned local source pair required')
    rows<-lapply(seq_along(h$rows),function(i){
        r<-h$rows[[i]];dm<-ctx$destination$rows[[i]]$methods
        om<-if(r$overlap>0L)ctx$origin$rows[[r$origin]]$methods else list()
        compatible<-vapply(dm,function(m)length(sl_c5_method_signature_match(om,m))==1L,logical(1))
        keep<-as.integer(r$overlap*sum(compatible))
        list(scenario=r$destination,declared=B,reused_data=r$overlap,new_data=as.integer(B-r$overlap),
            reused_methods=keep,new_methods=as.integer(B*length(dm)-keep))
    });names(rows)<-names(h$rows)
    sum_field<-function(n)as.integer(sum(vapply(rows,function(r)r[[n]],integer(1))))
    list(plan_id=ctx$plan$plan_id,rows=rows,counts=c(reused_data=sum_field('reused_data'),
        new_data=sum_field('new_data'),reused_methods=sum_field('reused_methods'),new_methods=sum_field('new_methods')),
        scope='prospective_all_compatible_evidence_available_not_measured_work',
        reuse_authorized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
# Reconcile the actual invocation ledger with retained local outcomes.
# This is structural bookkeeping, not independent execution attestation.
sl_c5_extension_counts_local <- function(origin,destination,restored){
    n<-function(x)as.integer(sum(x))
    methods<-unlist(lapply(destination,function(r)r$methods),recursive=FALSE)
    c(origin_data=if(restored)0L else as.integer(length(origin)),
        origin_methods=if(restored)0L else n(vapply(origin,function(r)length(r$candidate$methods),integer(1))),
        destination_data=n(vapply(destination,function(r)identical(r$data_status,'NewObservation'),logical(1))),
        destination_methods=n(vapply(methods,function(m)identical(m$status,'NewMethod'),logical(1))),
        reused_data=n(vapply(destination,function(r)identical(r$data_status,'ReusedOrigin'),logical(1))),
        reused_methods=n(vapply(methods,function(m)identical(m$status,'ReusedMethod'),logical(1))),
        blocked_units=n(vapply(destination,function(r)r$status %in% c('Blocked','ObservationUnavailable'),logical(1))))
}

# R02/R03 shared periodic continuation; both source-pair and origin-only
# adapters reconstruct their own exact header and scientific callbacks.
sl_c5_periodic_run_local <- function(path,plan,s,slots,retry,anchor,validate,execute){
    need<-sl_w1b_need
    sl_c5_roster_batch(slots,'LEDGER_BATCH','one to 24 distinct origin slots required')
    n<-sl_c5_checkpoint_count_local(s)
    need(identical(slots,as.integer(seq.int(n,length.out=length(slots))))&&
        all(slots<plan$identity$declared_units)&&tail(slots,1L)<(n%/%100L+1L)*100L&&
        is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&(!retry||length(slots)==1L),
        'CHECKPOINT_SELECTION','ordered origin batch ending at or before next boundary required')
    if(n>0L&&n%%100L==0L)sl_c5_checkpoint_verify_local(path,s,anchor)
    z<-sl_c5_event_run_local(file.path(path,'events'),plan,s,slots,retry,
        validate,execute)
    m<-sl_c5_checkpoint_count_local(z)
    a<-if(m>n&&m%%100L==0L)sl_c5_checkpoint_seal_local(path,z)else NULL
    list(state=z,checkpoint=a)
}
