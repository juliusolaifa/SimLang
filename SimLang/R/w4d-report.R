# W4D4: report-only projection from a structurally restored trusted ledger.
# No sampling, fitting, external evidence admission or implicit scientific audit.
sl_w4d4_fixed_local <- function(plan,p,i,states){
    h<-plan$identity;sc<-p$scenarios[[i]];B<-h$roster_per_scenario
    sl_w1b_need(h$capability=='nested_bootstrap'&&identical(sc$id,h$scenario_order[[i]])&&
        length(states)==B,'W4_REPORT_FIXED','aligned fixed outer cohort required')
    a<-sl_w4b3_reduce_local(states,B);names(a$results)<-names(sc$evaluations)
    for(j in seq_along(a$results))a$results[[j]]$contract<-sc$evaluations[[j]]
    a$scenario<-sc$id;a$target<-sc$truth$identity;a$confidence_port<-sc$role$qualifiers$port
    a$nominal_level<-sc$role$qualifiers$level
    a$nominal_scope<-'procedure_nominal_level_not_exact_coverage_reference'
    a
}
# Pure report projection of a reconciled monitor. Its caller is responsible
# for trusted ledger reconstruction, not user-supplied scientific evidence.
sl_w4d4_adaptive_local <- function(plan,p,i,m){
    h<-plan$identity;sc<-p$scenarios[[i]];need<-sl_w1b_need
    need(h$capability=='sequential_precision'&&identical(m$scenario,sc$id)&&
        identical(sc$id,h$scenario_order[[i]])&&identical(m$applicability,'ConditionalOnIdealIIDCompleteOuterBinaryContributions')&&
        identical(m$scientific_admission,FALSE)&&identical(m$stopping_authorized,FALSE),
        'W4_REPORT_ADAPTIVE','aligned conditional monitor required')
    terminal<-m$status %in% c('PrecisionAchieved','BudgetExhausted')
    need(identical(m$point$status,if(terminal)'AvailableAtConditionalStop'else'Withheld')&&
        identical(m$mcse$status,'Withheld')&&is.null(m$mcse$value)&&is.null(m$mcse$denominator),
        'W4_REPORT_ADAPTIVE','conditional point and withheld adaptive MCSE required')
    if(terminal)need(identical(m$point$denominator,m$recorded)&&identical(m$point$value,m$covered/m$recorded)&&
        m$current_prefix_has_look,'W4_REPORT_ADAPTIVE','terminal prefix and denominator required')
    else need(is.null(m$point$value)&&is.null(m$point$denominator),'W4_REPORT_ADAPTIVE','nonterminal point withheld')
    C<-m$point;C['reason']<-list(if(terminal)NULL else if(m$status=='UncertaintyUnavailable')'unresolved_ordered_prefix'else'no_qualified_terminal_prefix')
    U<-m$mcse
    results<-setNames(list(C,U),names(sc$evaluations))
    for(j in seq_along(results))results[[j]]$contract<-sc$evaluations[[j]]
    list(scenario=sc$id,target=sc$truth$identity,confidence_port=sc$role$qualifiers$port,
        population='complete_ordered_resolved_outer_prefix_at_conditional_stop',
        results=results,precision=m,scientific_mcse_authorized=FALSE)
}
sl_w4d4_snapshot_local <- function(s,plan,p){
    h<-plan$identity;need<-sl_w1b_need;B<-h$roster_per_scenario;adaptive<-h$capability=='sequential_precision'
    need(identical(s$header,sl_w4d3_header(plan))&&identical(h$study,p$study)&&
        length(s$status)==h$declared_units&&length(s$terminal)==h$declared_units&&length(s$attempts)==h$declared_units,
        'W4_REPORT_LEDGER','aligned trusted ledger required')
    recorded<-which(s$status=='Recorded')
    need(identical(which(!vapply(s$terminal,is.null,logical(1))),recorded),'W4_REPORT_LEDGER','receipt inventory differs')
    monitor<-if(adaptive)sl_w4d3b_snapshot_local(s,plan)else NULL
    rows<-lapply(seq_along(h$scenario_order),function(i){
        sid<-h$scenario_order[[i]];b<-h$blocks[[i]];ix<-seq.int(b$first_slot,b$last_slot)+1L
        rix<-recorded[recorded>=ix[[1L]]&recorded<=tail(ix,1L)]
        rr<-s$terminal[rix];N<-as.integer(length(rr))
        ledger_counts<-setNames(lapply(c('Pending','Running','Interrupted','Recorded'),function(k)as.integer(sum(s$status[ix]==k))),
            c('Pending','Running','Interrupted','Recorded'))
        inventory<-lapply(seq_along(rr),function(j)list(slot=as.integer(rix[[j]]-1L),sha256=rr[[j]]$sha256))
        if(adaptive){
            m<-monitor$rows[[i]];need(identical(m$recorded,N),'W4_REPORT_PREFIX','monitor and roster differ')
            perf<-sl_w4d4_adaptive_local(plan,p,i,m)
            complete<-m$status %in% c('PrecisionAchieved','BudgetExhausted')
            progress<-list(policy=h$replication$policy,minimum=h$replication$minimum,capacity=B,
                recorded=N,unrecorded=as.integer(B-N),status=m$status,conditional_terminal=complete)
        }else{
            states<-rep('Pending',B)
            for(j in seq_along(rr)){
                q<-rr[[j]];need(identical(q$record$slot,as.integer(rix[[j]]-1L))&&identical(q$record$unit$scenario,sid)&&
                    identical(q$sha256,sl_w1e4_hash(q$record)),'W4_REPORT_FIXED','receipt identity differs')
                states[[rix[[j]]-ix[[1L]]+1L]]<-q$record$evidence$state
            }
            perf<-sl_w4d4_fixed_local(plan,p,i,states)
            progress<-list(policy=h$replication$policy,declared=B,recorded=N,unrecorded=as.integer(B-N),
                status=if(N==B)'RosterRecorded'else'RosterIncomplete')
        }
        list(scenario=sid,progress=progress,ledger_counts=ledger_counts,attempts=sum(s$attempts[ix]),receipt_inventory=inventory,performance=perf)
    });names(rows)<-h$scenario_order
    n<-as.integer(length(recorded))
    status<-if(adaptive){
        st<-vapply(rows,function(r)r$progress$status,character(1))
        if(all(st %in% c('PrecisionAchieved','BudgetExhausted')))'ConditionalScenariosTerminated'
        else if(any(st=='UncertaintyUnavailable'))'UncertaintyUnavailable'else'AdaptiveInProgress'
    }else if(n==h$declared_units)'RosterRecorded'else'RosterIncomplete'
    id<-list(schema='SimLang-W4D4-snapshot-v0.1',plan_id=plan$plan_id,ledger_sequence=s$sequence,ledger_tip=s$tip,
        monitor_snapshot_id=if(adaptive)monitor$snapshot_id else NULL,rows_sha256=sl_w1e4_hash(rows))
    list(schema=id$schema,identity=id,snapshot_id=sl_w1e4_hash(id),status=status,
        replication_policy=h$replication$policy,prospective_minimum=h$declared_minimum,prospective_capacity=h$declared_units,
        recorded=n,attempts=sum(s$attempts),rows=rows,
        scope='trusted_local_structural_reduction_not_scientific_replay',
        ideal_law_exactness=FALSE,scientific_admission=FALSE,scientific_mcse_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w4d4_snapshot <- function(path,plan,source,profile,namespace,revision){
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision)
    s<-sl_w4d3_scan_local(path,plan,p);sl_w4d4_snapshot_local(s,plan,p)
}
sl_w4d4_check <- function(candidate,path,plan,source,profile,namespace,revision){
    sl_w1b_need(identical(candidate,sl_w4d4_snapshot(path,plan,source,profile,namespace,revision)),
        'W4_REPORT_REPLAY','snapshot differs from restored local evidence')
    invisible(TRUE)
}
sl_w4d4_request <- function(execute_source,report_source,source,profile,plan,store,snapshot_label){
    cap<-plan$identity$capability
    sl_w1b_need(cap %in% c('nested_bootstrap','sequential_precision'),'W4_REPORT_CAPABILITY','registered Wave 4 capability required')
    adaptive<-cap=='sequential_precision'
    q<-sl_w3e4_request(execute_source,report_source,source,profile,plan,store,snapshot_label,precision_summary=adaptive)
    q$schema<-'SimLang-W4D4-report-request-v0.1';q['summary']<-list(if(adaptive)'precision'else NULL)
    q
}
sl_w4d4_table_local <- function(s,request){
    need<-sl_w1b_need
    need(identical(s$identity$plan_id,request$plan_id),'W4_REPORT_BINDING','aligned report and snapshot required')
    rows<-lapply(s$rows,function(r){
        a<-r$performance$results
        need(identical(names(a),request$columns),'W4_REPORT_COLUMNS','exact source evaluation order required')
        cells<-lapply(a,function(q)list(status=q$status,value=q$value,reason=q$reason,denominator=q$denominator))
        list(scenario=r$scenario,progress=r$progress,ledger_counts=r$ledger_counts,cells=cells)
    })
    summary<-NULL
    if(identical(request$summary,'precision')){
        summary<-lapply(s$rows,function(r){
            m<-r$performance$precision
            list(scenario=r$scenario,status=m$status,recorded=m$recorded,resolved_prefix=m$resolved_prefix,
                capacity=m$capacity,next_look=m$next_look,first_unresolved=m$first_unresolved,precision_achieved=m$precision_achieved,
                cap_reached=m$cap_reached,unmet_goal=m$unmet_goal,last_qualified_look=m$last_qualified_look,
                current_prefix_has_look=m$current_prefix_has_look,look_history=m$look_history,
                receipt_prefix_tip=m$receipt_prefix_tip,applicability=m$applicability,
                scientific_admission=FALSE,stopping_authorized=FALSE)
        })
    }
    id<-list(schema='SimLang-W4D4-report-v0.1',request=request,snapshot_id=s$snapshot_id,
        rows_sha256=sl_w1e4_hash(rows),summary_sha256=sl_w1e4_hash(summary))
    list(schema=id$schema,identity=id,report_id=sl_w1e4_hash(id),status=s$status,rows=rows,precision_summary=summary,
        scope=s$scope,scientific_admission=FALSE,scientific_mcse_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w4d4_table <- function(path,plan,source,profile,namespace,revision,execute_source,report_source,store,snapshot_label){
    request<-sl_w4d4_request(execute_source,report_source,source,profile,plan,store,snapshot_label)
    s<-sl_w4d4_snapshot(path,plan,source,profile,namespace,revision)
    sl_w4d4_table_local(s,request)
}
sl_w4d4_table_check <- function(candidate,path,plan,source,profile,namespace,revision,execute_source,report_source,store,snapshot_label){
    sl_w1b_need(identical(candidate,sl_w4d4_table(path,plan,source,profile,namespace,revision,execute_source,report_source,store,snapshot_label)),
        'W4_REPORT_TABLE_REPLAY','report differs from native request and trusted ledger')
    invisible(TRUE)
}

# C5.9: W4 source-bound retention adapter. All sealed event bytes are
# retained, including interruptions, unresolved outcomes and contributions.
# RET4 transient arrays are not fabricated or recovered by structural
# restore. Selected native replay remains explicit and same-build only.
sl_c5_w4_seal_record_local <- function(label,source,plan,p,files,snapshot){
    manifest<-sl_c5_seal_bytes_local(sl_installed_manifest(),1024^2)
    retention<-list(RET1='original_source_resolved_contract_plan_and_software_manifest',
        RET2='all_committed_compact_outcomes_reference_operands_and_snapshot',
        RET3='all_event_bytes_task_allocation_projection_and_selected_replay_contract',
        RET4='no_additional_bulky_objects_in_registered_W4_compact_profile',
        omitted_scope='transient_native_arrays_and_sessions_not_exact_historical_byte_recovery',
        automatic_deletion=FALSE)
    h<-list(schema='SimLang-C5-sealed-W4-snapshot-v0.1',label=label,
        plan_id=plan$plan_id,snapshot_id=snapshot$snapshot_id,
        source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        software_sha256=digest::digest(manifest,algo='sha256',serialize=FALSE),
        contract_sha256=sl_w1e4_hash(p),files_sha256=sl_w1e4_hash(files),
        retention=retention,scope='bounded_trusted_local_structural_snapshot_not_scientific_replay')
    list(identity=h,seal_id=sl_w1e4_hash(h),source=source,software_manifest=manifest,
        plan=plan,contracts=p,files=files,snapshot=snapshot,
        scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_c5_w4_seal_validate_local <- function(x,label,source,plan,p){
    sl_5a_fields(x,c('identity','seal_id','source','software_manifest','plan','contracts','files','snapshot','scientific_admission','dispatch_authorized'))
    sl_w1b_need(identical(x$source,source)&&identical(x$plan,plan)&&identical(x$contracts,p),
        'SEAL_CONTEXT','exact source and resolved plan/contract required')
    s<-sl_c5_seal_event_restore_local(x$files,sl_w4d3_header(plan),plan,
        sl_w4d3_validator(p),sl_w4d3_apply_local,function(h)sl_w4d3_base_local(h,plan))
    q<-sl_w4d4_snapshot_local(s,plan,p)
    sl_w1b_need(identical(x,sl_c5_w4_seal_record_local(label,source,plan,p,x$files,q)),
        'SEAL_SNAPSHOT','sealed scientific projection differs from retained event reconstruction')
    invisible(TRUE)
}
sl_c5_w4_seal <- function(path,store,label,plan,source,profile,namespace,revision){
    f<-sl_c5_seal_path_local(store,label)
    sl_w1b_need(!file.exists(f),'SEAL_EXISTS','immutable snapshot label already exists')
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision)
    s<-sl_w4d3_scan_local(path,plan,p)
    files<-sl_c5_seal_event_bytes_local(path,s)
    q<-sl_w4d4_snapshot_local(s,plan,p)
    x<-sl_c5_w4_seal_record_local(label,source,plan,p,files,q)
    sl_c5_seal_write_local(store,label,x,function(v)sl_c5_w4_seal_validate_local(v,label,source,plan,p))
}
sl_c5_w4_seal_restore <- function(store,anchor,plan,source,profile,namespace,revision){
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision)
    sl_c5_seal_read_local(store,anchor,function(v)sl_c5_w4_seal_validate_local(v,anchor$label,source,plan,p))
}
# Explicit selected replay of compact scientific receipts only; no replay
# during ordinary snapshot restore, no universal reconstructibility claim.
sl_c5_w4_seal_audit <- function(store,anchor,plan,source,profile,namespace,revision,slots){
    x<-sl_c5_w4_seal_restore(store,anchor,plan,source,profile,namespace,revision)
    p<-sl_w4d2_context_local(plan,source,profile,namespace,revision)
    s<-sl_c5_seal_event_restore_local(x$files,sl_w4d3_header(plan),plan,
        sl_w4d3_validator(p),sl_w4d3_apply_local,function(h)sl_w4d3_base_local(h,plan))
    sl_w4d3_slots(plan,slots)
    sl_w1b_need(all(s$status[slots+1L]=='Recorded'),'SEAL_AUDIT','only retained recorded units may be replayed')
    for(k in slots)sl_w1b_need(identical(s$terminal[[k+1L]],sl_w4d2_core_local(plan,p,profile,k)),
        'SEAL_AUDIT','retained compact receipt differs from selected scientific replay')
    invisible(TRUE)
}
