# W4D3A: single-writer trusted local persistence and adaptive prefix guard.
sl_w4d3_header <- function(plan){
    h<-sl_w1g3_header(plan);h$schema<-'SimLang-W4D3-ledger-v0.1'
    h$retention<-'wave4_compact_replayable_represented_evidence_r1'
    h$event_digits<-8L;h$replication_policy<-plan$identity$replication$policy
    h['sequence_contract_id']<-list(plan$identity$sequence_contract_id)
    sl_w1b_need(2*as.double(h$max_attempts)*h$declared_units<10^h$event_digits,
        'W4_LEDGER_CAPACITY','filename policy covers all registered attempts')
    h
}
sl_w4d3_monitor_initial_local <- function(plan,scenario){
    list(scenario=scenario,recorded=0L,resolved_prefix=0L,covered=0L,status='AwaitingLook',
        next_look=1000L,first_unresolved=NULL,history=list(),last_qualified_look=NULL,
        prefix_tip=sl_w1e4_hash(list(plan_id=plan$plan_id,scenario=scenario,scope='W4D3-persistent-prefix-r1')))
}
# Pure local disposition transition; actual ledger calls follow receipt validation.
sl_w4d3_monitor_advance_local <- function(m,replicate,state,receipt_sha256){
    need<-sl_w1b_need;replicate<-sl_5a_int(replicate,1L,100000L)
    need(identical(m$status,'AwaitingLook')&&identical(replicate,m$recorded+1L)&&replicate<=m$next_look&&
        state %in% c('Covered','Uncovered','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable')&&
        sl_w1g3_digest_ok(receipt_sha256),'W4_MONITOR_PREFIX','next ordered disposition required')
    m$recorded<-replicate
    m$prefix_tip<-sl_w1e4_hash(list(previous=m$prefix_tip,replicate=replicate,receipt_sha256=receipt_sha256,state=state))
    if(!state %in% c('Covered','Uncovered')){
        m$first_unresolved<-list(replicate=replicate,state=state);m['covered']<-list(NULL)
        m$status<-'UncertaintyUnavailable'
        if(replicate==m$next_look)m$history[[length(m$history)+1L]]<-list(N=replicate,K=NULL,set=NULL,disposition=m$status,prefix_tip=m$prefix_tip)
        m['next_look']<-list(NULL);return(m)
    }
    m$resolved_prefix<-replicate;m$covered<-as.integer(m$covered+as.integer(state=='Covered'))
    if(replicate==m$next_look){
        d<-sl_w4c3_decision_local(replicate,m$covered)
        m$last_qualified_look<-d$set;m$status<-d$status;m['next_look']<-list(d$next_look)
        m$history[[length(m$history)+1L]]<-list(N=replicate,K=m$covered,set=d$set,disposition=m$status,prefix_tip=m$prefix_tip)
    }
    m
}
sl_w4d3_base_local <- function(header,plan){
    s<-sl_w1g3_base(header);ids<-plan$identity$scenario_order
    s$monitors<-if(plan$identity$capability=='sequential_precision')
        setNames(lapply(ids,function(id)sl_w4d3_monitor_initial_local(plan,id)),ids)else list()
    s
}
sl_w4d3_location_local <- function(plan,slot){
    slot<-sl_5a_int(slot,0L,plan$identity$declared_units-1L)
    l<-sl_c5_roster_location(plan,slot)
    list(index=l$scenario_index,replicate=l$replication)
}
sl_w4d3_guard_local <- function(s,plan,slot){
    if(plan$identity$capability=='sequential_precision'){
        l<-sl_w4d3_location_local(plan,slot);m<-s$monitors[[l$index]]
        sl_w1b_need(identical(m$status,'AwaitingLook')&&identical(l$replicate,m$recorded+1L)&&l$replicate<=m$next_look,
            'W4_LEDGER_PREFIX','adaptive execution requires next ordered unit before termination')
    }
    invisible(TRUE)
}
sl_w4d3_apply_local <- function(s,plan,event,validate){
    e<-event$record
    if(identical(e$kind,'begin'))sl_w4d3_guard_local(s,plan,e$slot)
    z<-sl_w1g3_apply_local(s,plan,event,validate)
    if(plan$identity$capability=='sequential_precision'&&identical(e$kind,'finish')){
        sl_w4d3_guard_local(s,plan,e$slot);l<-sl_w4d3_location_local(plan,e$slot);q<-e$detail
        z$monitors[[l$index]]<-sl_w4d3_monitor_advance_local(s$monitors[[l$index]],l$replicate,q$record$evidence$state,q$sha256)
    }
    z
}
sl_w4d3_validator <- function(p)function(x,plan,slot)sl_w4d2_validate_local(x,plan,slot,p)
sl_w4d3_start <- function(path,plan,source,profile,namespace,revision){
    sl_w4d1_check(plan,source,profile,namespace,revision)
    sl_c5_event_start_local(path,sl_w4d3_header(plan),function(h)sl_w4d3_base_local(h,plan))
}
sl_w4d3_scan_local <- function(path,plan,p)
    sl_w1g3_scan_local(path,plan,sl_w4d3_header(plan),sl_w4d3_validator(p),sl_w4d3_apply_local,function(h)sl_w4d3_base_local(h,plan))
sl_w4d3_restore <- function(path,plan,source,profile,namespace,revision){
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision);sl_w4d3_scan_local(path,plan,p)
}
sl_w4d3_append_local <- function(path,plan,p,s,kind,slot,attempt,detail)
    sl_w1g3_append_local(path,plan,s,kind,slot,attempt,detail,sl_w4d3_validator(p),sl_w4d3_apply_local)
sl_w4d3_recover <- function(path,plan,source,profile,namespace,revision,reason){
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision);s<-sl_w4d3_scan_local(path,plan,p)
    sl_w1b_need(!is.null(s$active),'LEDGER_ACTIVE','no active attempt to interrupt')
    sl_w4d3_append_local(path,plan,p,s,'interrupt',s$active$slot,s$active$attempt,list(reason=sl_i3_id(reason)))
}
sl_w4d3_slots <- function(plan,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots)&&
        all(slots>=0L&slots<plan$identity$declared_units),'W4_LEDGER_BATCH','bounded distinct registered slots required')
    invisible(TRUE)
}
sl_w4d3_run <- function(path,plan,source,profile,namespace,revision,slots,retry=FALSE){
    need<-sl_w1b_need;sl_w4d3_slots(plan,slots)
    need(is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&is.null(attributes(retry)),'LEDGER_BATCH','explicit scalar retry required')
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision);s<-sl_w4d3_scan_local(path,plan,p)
    sl_w4d3_run_validated_local(path,plan,p,profile,s,slots,retry)
}
# Internal only: plan/context and current state reconstructed in this call.
# Retain exact existing batch/monitor guards and event validation.
sl_w4d3_run_validated_local <- function(path,plan,p,profile,s,slots,retry=FALSE){
    need<-sl_w1b_need;sl_w4d3_slots(plan,slots)
    need(is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&is.null(attributes(retry)),
        'LEDGER_BATCH','explicit scalar retry required')
    adaptive<-plan$identity$capability=='sequential_precision'
    if(adaptive){
        sl_w4d3_guard_local(s,plan,slots[[1L]])
        a<-sl_w4d3_location_local(plan,slots[[1L]]);b<-sl_w4d3_location_local(plan,tail(slots,1L))
        need(identical(slots,as.integer(seq.int(slots[[1L]],length.out=length(slots))))&&identical(a$index,b$index)&&
            b$replicate<=s$monitors[[a$index]]$next_look&&(!retry||length(slots)==1L),
            'W4_LEDGER_PREFIX','contiguous scenario batch within next look; singular retry')
    }
    sl_fixed_ledger_run_local(path,plan,s,slots,retry,sl_w4d3_validator(p),
        function(slot)sl_w4d2_core_local(plan,p,profile,slot),sl_w4d3_apply_local,
        function(s,slot)!adaptive||s$monitors[[sl_w4d3_location_local(plan,slot)$index]]$status=='AwaitingLook')
}
sl_w4d3_audit <- function(path,plan,source,profile,namespace,revision,slots){
    sl_w4d3_slots(plan,slots);p<-sl_w4d2_context_local(plan,source,profile,namespace,revision);s<-sl_w4d3_scan_local(path,plan,p)
    sl_w1b_need(all(s$status[slots+1L]=='Recorded'),'LEDGER_AUDIT_STATUS','recorded units required')
    for(slot in slots)sl_w1b_need(identical(s$terminal[[slot+1L]],sl_w4d2_core_local(plan,p,profile,slot)),
        'LEDGER_SCIENTIFIC_REPLAY','compact evidence differs from deterministic task replay')
    invisible(TRUE)
}

# C5.6: bounded actual first-look driver for one registered scenario.
# Reconstruct source and ledger once per call; no stale caller-supplied
# state or implicit retry. Reuse the same bounded event loop, receipt
# validation and exact conditional decision. First look only, not a
# general automatic adaptive campaign or scientific admission.
sl_c5_first_look_run <- function(path,plan,source,profile,namespace,revision,scenario,through){
    need<-sl_w1b_need;through<-sl_5a_int(through,1L,1000L)
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision);h<-plan$identity
    need(identical(h$capability,'sequential_precision')&&
        identical(h$replication$minimum,1000L)&&identical(h$replication$maximum,100000L)&&
        identical(h$replication$monitor_every,1000L),
        'PREC_FIRST_LOOK','exact registered adaptive profile required')
    need(is.character(scenario)&&length(scenario)==1L&&!is.na(scenario)&&scenario %in% h$scenario_order,
        'PREC_FIRST_LOOK','one registered scenario required')
    s<-sl_w4d3_scan_local(path,plan,p);i<-match(scenario,h$scenario_order)
    m<-s$monitors[[i]]
    need(is.null(s$active)&&identical(m$status,'AwaitingLook')&&
        identical(m$next_look,1000L)&&m$recorded<through&&
        identical(s$status[h$blocks[[i]]$first_slot+m$recorded+1L],'Pending'),
        'PREC_FIRST_LOOK','pending ordered first-look suffix required; resolve interruptions explicitly')
    sl_w4d3_run_to_local(path,plan,p,profile,s,i,through)
}

# Common local bounded driver: callers have reconstructed exact source
# and ledger, checked the requested bound against the current next look,
# and refused active or interrupted attempts. No implicit retry.
sl_w4d3_run_to_local <- function(path,plan,p,profile,s,i,through){
    start<-plan$identity$blocks[[i]]$first_slot
    m<-s$monitors[[i]]
    sl_w1b_need(is.null(s$active)&&identical(m$status,'AwaitingLook')&&
        m$recorded<through&&through<=m$next_look&&
        identical(s$status[start+m$recorded+1L],'Pending'),
        'W4_LEDGER_PREFIX','pending ordered suffix through at most the next look required')
    while(s$monitors[[i]]$recorded<through&&s$monitors[[i]]$status=='AwaitingLook'){
        n<-s$monitors[[i]]$recorded
        slots<-as.integer(start+seq.int(n,min(through-1L,n+23L)))
        s<-sl_w4d3_run_validated_local(path,plan,p,profile,s,slots,FALSE)
        if(!all(s$status[slots+1L]=='Recorded'))break
    }
    s
}

# C7.6D: exactly one explicitly selected original monitoring look.
# No automatic subsequent look, adaptive campaign or altered schedule.
sl_w4d3_next_look_run <- function(path,plan,source,profile,namespace,revision,slot){
    need<-sl_w1b_need
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision);h<-plan$identity
    need(identical(h$capability,'sequential_precision')&&
        identical(h$replication$minimum,1000L)&&identical(h$replication$maximum,100000L)&&
        identical(h$replication$monitor_every,1000L),
        'PREC_NEXT_LOOK','exact registered adaptive profile required')
    loc<-sl_w4d3_location_local(plan,slot)
    s<-sl_w4d3_scan_local(path,plan,p);m<-s$monitors[[loc$index]]
    need(identical(m$status,'AwaitingLook')&&identical(m$next_look,loc$replicate),
        'PREC_NEXT_LOOK','selected slot must be the current exact next monitoring endpoint')
    sl_w4d3_run_to_local(path,plan,p,profile,s,loc$index,loc$replicate)
}

