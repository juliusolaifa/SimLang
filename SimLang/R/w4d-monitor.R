# W4D3B: reconcile persistent monitoring with the qualified block controller.
# Trusted local structural restore only. No external admission or silent refits.
sl_w4d3b_reconcile_local <- function(plan,scenario,states,hashes,m){
    need<-sl_w1b_need;N<-as.integer(length(states));cs<-plan$native$sequence
    need(plan$identity$capability=='sequential_precision'&&scenario %in% plan$identity$scenario_order&&
        is.character(states)&&is.null(attributes(states))&&N<=100000L&&!anyNA(states)&&
        is.character(hashes)&&is.null(attributes(hashes))&&length(hashes)==N&&
        all(vapply(hashes,sl_w1g3_digest_ok,logical(1))),
        'W4_MONITOR_RECONCILE','aligned ordered disposition and receipt inventory required')
    bad<-which(!states %in% c('Covered','Uncovered'))
    need(!length(bad)||(length(bad)==1L&&bad[[1L]]==N&&states[[N]] %in%
        c('Unresolved','TerminalScientificFailure','ValidReferenceUnavailable')),
        'W4_MONITOR_RECONCILE','no recorded evidence beyond unresolved disposition')
    # Reconstruct the independent C3 block representation, grouping by exact looks.
    blocks<-list()
    tip<-sl_w1e4_hash(list(contract_id=cs$contract_id,scenario=scenario,scope='W4C3-ordered-prefix-r1'))
    if(N>0L)for(first in seq.int(1L,N,by=1000L)){
        last<-min(N,first+999L)
        b<-sl_w4c3_block_local(cs$contract_id,scenario,tip,first,states[first:last])
        blocks[[length(blocks)+1L]]<-b;tip<-b$sha256
    }
    c0<-sl_w4c3_restore_local(cs,scenario,blocks);id<-c0$identity
    # The persistent receipt chain is intentionally different from the C3 block
    # chain. Recompute it from retained receipt identities, not from m.
    tip<-sl_w1e4_hash(list(plan_id=plan$plan_id,scenario=scenario,scope='W4D3-persistent-prefix-r1'))
    look_tips<-list()
    if(N>0L)for(j in seq_len(N)){
        tip<-sl_w1e4_hash(list(previous=tip,replicate=j,receipt_sha256=hashes[[j]],state=states[[j]]))
        if(j%%1000L==0L)look_tips[[length(look_tips)+1L]]<-tip
    }
    history<-lapply(seq_along(c0$history),function(i){
        z<-c0$history[[i]];z$prefix_tip<-look_tips[[i]];z
    })
    expected<-list(scenario=scenario,recorded=id$recorded,resolved_prefix=id$resolved_prefix,covered=id$covered,
        status=id$status,next_look=id$next_look,first_unresolved=id$first_unresolved,history=history,
        last_qualified_look=c0$last_qualified_look,prefix_tip=tip)
    need(identical(m,expected),'W4_MONITOR_RECONCILE','incremental monitor differs from ordered evidence reconstruction')
    last<-c0$last_qualified_look
    list(scenario=scenario,recorded=N,resolved_prefix=id$resolved_prefix,covered=id$covered,status=id$status,
        next_look=id$next_look,first_unresolved=id$first_unresolved,point=c0$point,mcse=c0$mcse,
        last_qualified_look=last,look_history=history,receipt_prefix_tip=tip,
        controller_state_id=c0$state_id,precision_achieved=c0$precision_achieved,cap_reached=c0$cap_reached,
        unmet_goal=c0$unmet_goal,applicability=c0$applicability,
        current_prefix_has_look=!is.null(last)&&identical(last$N,N)&&is.null(id$first_unresolved),
        scientific_admission=FALSE,stopping_authorized=FALSE)
}
sl_w4d3b_snapshot_local <- function(s,plan){
    need<-sl_w1b_need;h<-plan$identity;B<-h$roster_per_scenario
    need(identical(s$header,sl_w4d3_header(plan))&&h$capability=='sequential_precision'&&
        identical(names(s$monitors),h$scenario_order)&&length(s$status)==h$declared_units&&
        length(s$terminal)==h$declared_units&&length(s$attempts)==h$declared_units&&
        all(s$status %in% c('Pending','Running','Interrupted','Recorded')),
        'W4_MONITOR_SNAPSHOT','aligned trusted adaptive ledger required')
    recorded<-which(s$status=='Recorded')
    need(identical(which(!vapply(s$terminal,is.null,logical(1))),recorded),
        'W4_MONITOR_SNAPSHOT','terminal receipt inventory differs')
    running<-which(s$status=='Running')
    need(identical(running,if(is.null(s$active))integer()else s$active$slot+1L),
        'W4_MONITOR_SNAPSHOT','active attempt inventory differs')
    rows<-lapply(seq_along(h$scenario_order),function(i){
        sid<-h$scenario_order[[i]];first<-(i-1L)*B+1L;last<-i*B
        ix<-recorded[recorded>=first&recorded<=last];N<-as.integer(length(ix))
        need(identical(ix,if(N>0L)seq.int(first,length.out=N)else integer()),
            'W4_MONITOR_SNAPSHOT','recorded units must be contiguous prefix')
        rr<-s$terminal[ix]
        states<-vapply(rr,function(q)q$record$evidence$state,character(1),USE.NAMES=FALSE)
        hashes<-vapply(rr,function(q)q$sha256,character(1),USE.NAMES=FALSE)
        for(j in seq_along(rr)){
            q<-rr[[j]]
            need(identical(q$sha256,sl_w1e4_hash(q$record))&&identical(q$record$plan_id,plan$plan_id)&&
                identical(q$record$slot,as.integer(ix[[j]]-1L))&&identical(q$record$unit$scenario,sid)&&
                identical(q$record$unit$replicate,j),'W4_MONITOR_SNAPSHOT','receipt identity differs from prefix')
        }
        row<-sl_w4d3b_reconcile_local(plan,sid,states,hashes,s$monitors[[i]])
        live<-which(s$status[first:last] %in% c('Running','Interrupted'))
        need(!length(live)||(length(live)==1L&&live[[1L]]==N+1L&&row$status=='AwaitingLook'),
            'W4_MONITOR_SNAPSHOT','attempt beyond next eligible replicate')
        row$capacity<-B;row$unstarted_or_unrecorded<-as.integer(B-N)
        row$next_attempt_status<-if(row$status!='AwaitingLook')NULL else s$status[first+N]
        row
    });names(rows)<-h$scenario_order
    id<-list(schema='SimLang-W4D3B-monitor-snapshot-v0.1',plan_id=plan$plan_id,
        sequence_contract_id=h$sequence_contract_id,ledger_sequence=s$sequence,ledger_tip=s$tip,
        rows_sha256=sl_w1e4_hash(rows))
    list(identity=id,snapshot_id=sl_w1e4_hash(id),rows=rows,
        evidence='trusted_local_structural_monitor_reconciliation_not_scientific_replay',
        scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w4d3b_snapshot <- function(path,plan,source,profile,namespace,revision){
    s<-sl_w4d3_restore(path,plan,source,profile,namespace,revision)
    sl_w4d3b_snapshot_local(s,plan)
}
sl_w4d3b_check <- function(candidate,path,plan,source,profile,namespace,revision){
    sl_w1b_need(identical(candidate,sl_w4d3b_snapshot(path,plan,source,profile,namespace,revision)),
        'W4_MONITOR_SNAPSHOT','monitor snapshot differs from current trusted ledger')
    invisible(TRUE)
}
