# W3E4: fixed-roster reduction of trusted local structurally restored records.
# No generation, fitting, external evidence admission or implicit audit.
sl_w3e4_scenario_local <- function(plan,p,i,rr){
    h<-plan$identity;B<-h$replication$replicates;sid<-h$scenario_order[[i]]
    sc<-p$scenarios[[i]];cap<-h$capability
    present<-!vapply(rr,is.null,logical(1));recorded<-as.integer(sum(present))
    sl_w1b_need(length(rr)==B&&identical(sc$id,sid),'W3_REPORT_ROSTER','aligned complete declared roster required')
    ev<-lapply(rr,function(q)q$record$evidence)
    values<-function(field,admitted,bits=TRUE){
        v<-rep(NA_real_,B)
        for(j in which(present))if(ev[[j]]$status==admitted)
            v[[j]]<-if(bits)sl_w2g2_bits_local(ev[[j]][[field]])else as.double(ev[[j]][[field]])
        v
    }
    if(cap=='quadratic'){
        row<-sl_w2e3_reduce_local(values('squared_error_bits','Available'),B,recorded)
        row$scenario<-sid;row$evaluation<-p$evaluation;row$target<-sc$role$identity;row$estimate_port<-sc$role$qualifiers$port
        variance<-sl_c4_items(plan$native$identity$laws[[i]]$law$law$outcome$payload$parameters$variance)[[1L]]
        row$model_reference<-list(formula='sqrt(variance/n)',variance=variance,n=sc$count,value=sqrt(variance/sc$count),scope='ideal_iid_normal_mean_not_sampler_accuracy_claim')
        return(row)
    }
    if(cap=='support_recovery'){
        row<-sl_w3c4_reduce_local(values('loss','Available',FALSE),B,recorded,sc$p)
        row$scenario<-sid;row$target<-sc$truth$identity;row$evaluation<-p$evaluation;row$estimate_port<-sc$role$qualifiers$port
        row$uncertainty<-list(status='UncertaintyPending',mcse=NULL)
        return(row)
    }
    sl_w1b_need(cap=='regression_comparison','W3_REPORT_CAPABILITY','qualified capability required')
    left<-right<-rep(NA_real_,B);states<-rep('Pending',B)
    for(j in which(present)){
        a<-ev[[j]];states[[j]]<-a$failure_state
        if(!is.null(a$left_bits))left[[j]]<-sl_w2g2_bits_local(a$left_bits)
        if(!is.null(a$right_bits))right[[j]]<-sl_w2g2_bits_local(a$right_bits)
    }
    row<-sl_w3d4_reduce_local(left,right,states,B,sc$error_law$kind)
    names(row$results)<-names(p$evaluations)
    row$contracts<-sc$evaluations;row$scenario<-sid;row$target<-sc$truth$identity
    row
}
sl_w3e4_snapshot <- function(path,plan,source,profile,namespace,revision){
    p<-sl_w3e2_context_local(plan,source,profile,namespace,revision)
    s<-sl_w3e3_scan_local(path,plan,p);h<-plan$identity;B<-h$replication$replicates
    rows<-inventory<-list()
    for(i in seq_along(h$scenario_order)){
        sid<-h$scenario_order[[i]];b<-h$blocks[[i]];ix<-seq.int(b$first_slot,b$last_slot)+1L
        rr<-s$terminal[ix];present<-!vapply(rr,is.null,logical(1))
        sl_w1b_need(length(ix)==B&&all(present==(s$status[ix]=='Recorded')),'W3_REPORT_ROSTER','recorded receipts must agree with declared roster')
        rows[[sid]]<-list(scenario=sid,declared=B,recorded=as.integer(sum(present)),pending=as.integer(sum(!present)),
            ledger_states=s$status[ix],performance=sl_w3e4_scenario_local(plan,p,i,rr))
        inventory[[sid]]<-vapply(rr,function(q)if(is.null(q))NA_character_ else q$sha256,character(1))
    }
    n<-as.integer(sum(s$status=='Recorded'))
    identity<-list(schema='SimLang-W3E4-snapshot-v0.1',plan_id=plan$plan_id,
        ordered_compact_evidence_sha256=sl_w1e4_hash(inventory),rows_sha256=sl_w1e4_hash(rows))
    list(schema=identity$schema,snapshot_id=sl_w1e4_hash(identity),identity=identity,
        identity_encoding='local_R_serialization_v3_not_portable',status=if(n==h$declared_units)'RosterRecorded'else'RosterIncomplete',
        declared=h$declared_units,recorded=n,attempts=sum(s$attempts),operational_tip=s$tip,rows=rows,ordered_compact_evidence=inventory,
        scope='trusted_local_fixed_declared_roster_reduction',evidence_assurance='structural_restore_not_independent_scientific_replay',
        ideal_law_exactness=FALSE,scientific_mcse_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w3e4_check <- function(candidate,path,plan,source,profile,namespace,revision){
    sl_w1b_need(identical(candidate,sl_w3e4_snapshot(path,plan,source,profile,namespace,revision)),
        'W3_REPORT_REPLAY','snapshot differs from independently restored compact evidence')
    invisible(TRUE)
}
# Scoped native report request. Store and snapshot labels are logical names,
# never evaluated as filesystem paths. Caller supplies an explicit trusted
# checkpoint path, plan and expected binding; no arbitrary report evaluation.
sl_w3e4_request <- function(execute_source,report_source,source,profile,plan,store,snapshot_label,precision_summary=FALSE){
    need<-sl_w1b_need
    need(is.raw(execute_source)&&is.raw(report_source)&&is.raw(source)&&
        is.character(store)&&length(store)==1L&&!is.na(store)&&nzchar(store)&&
        is.character(snapshot_label)&&length(snapshot_label)==1L&&!is.na(snapshot_label)&&nzchar(snapshot_label),
        'W3_REPORT_SOURCE','raw requests and explicit logical labels required')
    parse_one<-function(x,tag){
        d<-sl_parse(x,profile,'module')$tree$declarations
        need(length(d)==1L&&identical(d[[1L]]$tag,tag),'W3_REPORT_SOURCE','one scoped request declaration required');d[[1L]]
    }
    study<-parse_one(source,'study_declaration')
    ex<-parse_one(execute_source,'execute_declaration');r<-parse_one(report_source,'report_declaration')
    need(identical(ex$name,study$name)&&identical(r$name,study$name)&&
        identical(plan$identity$source_sha256,digest::digest(source,algo='sha256',serialize=FALSE)),
        'W3_REPORT_STUDY','aligned study and request required')
    bind<-function(a,n,v){
        x<-sl_b_ungroup(a$expression)
        need(identical(a$tag,'binding')&&identical(a$name,n)&&is.null(a$type)&&
            identical(x$tag,'string')&&identical(x$value,v),'W3_REPORT_BINDING','exact logical request label required')
    }
    need(identical(precision_summary,FALSE)||identical(precision_summary,TRUE),'W3_REPORT_SCOPE','explicit report scope required')
    need(length(ex$body)==1L&&length(r$body)==(if(precision_summary)4L else 3L),'W3_REPORT_SCOPE','literal store, snapshot, table and registered optional summary only')
    bind(ex$body[[1L]],'store',store);bind(r$body[[1L]],'store',store);bind(r$body[[2L]],'snapshot',snapshot_label)
    a<-r$body[[3L]];v<-sl_b_ungroup(a$expression)
    need(identical(a$tag,'report_expression')&&sl_f_call(v,'table',length(plan$identity$evaluations)),
        'W3_REPORT_TABLE','one source evaluation table required')
    cols<-vapply(v$arguments,function(a){
        b<-sl_b_ungroup(a$expression)
        need(is.null(a$name)&&identical(b$tag,'name'),'W3_REPORT_COLUMN','plain evaluation identifier required')
        b$name
    },character(1),USE.NAMES=FALSE)
    keys<-lapply(cols,function(n)sl_key('evaluation',sl_i3_path(plan$identity$namespace,study$name,n),plan$identity$revision))
    need(identical(keys,plan$identity$evaluations),'W3_REPORT_COLUMNS','registered evaluations in source order required')
    if(precision_summary){
        q<-r$body[[4L]];z<-sl_b_ungroup(q$expression)
        need(identical(q$tag,'report_expression')&&sl_f_call(z,'summarize',1L),'W3_REPORT_SUMMARY','registered precision summary required')
        arg<-z$arguments[[1L]];v0<-sl_b_ungroup(arg$expression)
        need(is.null(arg$name)&&identical(v0$tag,'name')&&identical(v0$name,'precision'),
            'W3_REPORT_SUMMARY','plain precision identifier required')
    }
    list(schema='SimLang-W3E4-report-request-v0.1',plan_id=plan$plan_id,execute_sha256=digest::digest(execute_source,algo='sha256',serialize=FALSE),
        report_sha256=digest::digest(report_source,algo='sha256',serialize=FALSE),store=store,snapshot_label=snapshot_label,columns=cols,keys=keys,
        path_resolution='explicit_trusted_path_not_source_evaluation')
}
sl_w3e4_table <- function(path,plan,source,profile,namespace,revision,execute_source,report_source,store,snapshot_label){
    request<-sl_w3e4_request(execute_source,report_source,source,profile,plan,store,snapshot_label)
    s<-sl_w3e4_snapshot(path,plan,source,profile,namespace,revision)
    h<-plan$identity
    rows<-lapply(s$rows,function(r){
        perf<-r$performance
        a<-if(h$capability=='regression_comparison')perf$results else setNames(list(perf),request$columns)
        sl_w1b_need(identical(names(a),request$columns),'W3_REPORT_COLUMNS','exact table evaluation order required')
        cells<-lapply(a,function(q)list(status=q$status,value=q$value,reason=q$reason,denominator=q$denominator))
        list(scenario=r$scenario,declared=r$declared,recorded=r$recorded,cells=cells)
    })
    identity<-list(schema='SimLang-W3E4-table-v0.1',request=request,snapshot_id=s$snapshot_id,rows_sha256=sl_w1e4_hash(rows))
    list(schema=identity$schema,table_id=sl_w1e4_hash(identity),identity=identity,rows=rows,
        roster_status=s$status,scope=s$scope,evidence_assurance=s$evidence_assurance,dispatch_authorized=FALSE)
}
sl_w3e4_table_check <- function(candidate,path,plan,source,profile,namespace,revision,execute_source,report_source,store,snapshot_label){
    sl_w1b_need(identical(candidate,sl_w3e4_table(path,plan,source,profile,namespace,revision,execute_source,report_source,store,snapshot_label)),
        'W3_REPORT_TABLE_REPLAY','table differs from restored snapshot and native report request')
    invisible(TRUE)
}
