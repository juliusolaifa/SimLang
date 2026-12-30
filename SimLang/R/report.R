# Reporting is a deterministic projection of the replay-validated scientific result.
sl_6e_profile<-function()sl_installed_profile()
sl_6e_need<-sl_6a_need
sl_6e_report<-function(s,procedure,profile=sl_6e_profile()){
  v<-sl_6d_result(s,procedure,profile);a<-v$uncertainty$performance$admission
  q<-sl_6a_contract(a$header,profile)
  groups<-v$uncertainty$groups
  rows<-do.call(rbind,lapply(groups,function(g){
    sc<-Filter(function(x)identical(x$id,g$scenario),q$ir$scenarios)[[1L]]
    do.call(rbind,lapply(g$results,function(z)data.frame(scenario=g$scenario,n=sc$draw$count,mu=sl_c_rat(sc$design[['\u03bc']])[1L],metric=z$metric,declared=g$declared,registered=g$registered,admitted=g$admitted,point_status=z$point_status,point=if(is.null(z$point))NA_real_ else z$point,uncertainty_status=z$status,mcse=if(is.null(z$mcse))NA_real_ else z$mcse,denominator=if(is.null(z$denominator))NA_integer_ else z$denominator,stringsAsFactors=FALSE)))
  }));rownames(rows)<-NULL
  counts<-do.call(rbind,lapply(groups,function(g)data.frame(scenario=g$scenario,declared=g$declared,registered=g$registered,as.data.frame(g$counts),stringsAsFactors=FALSE)));rownames(counts)<-NULL
  joint<-do.call(rbind,lapply(groups,function(g){
    j<-g$joint
    if(is.null(j))return(data.frame(scenario=g$scenario,left=NA_character_,right=NA_character_,status='Unavailable',scale=NA_real_,normalized=NA_real_,physical=NA_real_))
    m<-j$normalized;ix<-expand.grid(i=seq_len(nrow(m)),k=seq_len(ncol(m)))
    do.call(rbind,lapply(seq_len(nrow(ix)),function(k){i<-ix$i[k];h<-ix$k[k];data.frame(scenario=g$scenario,left=rownames(m)[i],right=colnames(m)[h],status=if(is.na(m[i,h]))'Unavailable'else if(j$physical_unrepresentable[i,h])'FactoredOnly'else'Available',scale=j$scale,normalized=m[i,h],physical=j$physical[i,h])}))
  }));rownames(joint)<-NULL
  list(schema='SimLang-I6E-report-v0.1',status=v$status,declared=v$declared,registered=v$registered,admitted=v$admitted,counts=v$counts,metrics=rows,scenario_counts=counts,joint=joint,provenance=list(header=a$header,allocation=a$allocation,contract=v$uncertainty$contract),evidence=v,scope='bounded_normal_mean_fixed_serial',dispatch_authorized=FALSE)
}
sl_6e_check<-function(report,s,profile=sl_6e_profile()){
  z<-sl_6e_report(s,report$provenance$contract$id,profile)
  sl_6e_need(identical(report,z),'REPORT_INTEGRITY','stale or modified report');z
}
# Locale-independent decimal text with 17 significant digits; missing is explicit.
sl_6e_tsv<-function(d){
  cell<-function(x){if(is.na(x))return('NA');if(is.numeric(x))return(formatC(x,digits=17,format='g',decimal.mark='.'));x<-as.character(x);sl_6e_need(!grepl('[\t\r\n]',x),'REPORT_TEXT','unsafe TSV field');x}
  c(paste(names(d),collapse='\t'),vapply(seq_len(nrow(d)),function(i)paste(vapply(d,function(x)trimws(cell(x[i])),character(1)),collapse='\t'),character(1)))
}
sl_6e_text<-function(z)c('SimLang scientific report',paste('Status:',z$status),paste('Declared:',z$declared,'Registered:',z$registered,'Admitted:',z$admitted),'Bias and RMSE; first-order model-based Monte Carlo uncertainty, not exact finite-sample uncertainty.','NA denotes unavailable, not zero. See separate point and uncertainty statuses.','Scope: bounded fixed Normal sample-mean study; no general language or scalability qualification.','',sl_6e_tsv(z$metrics))
# New directory only. RDS is trusted-local evidence, not canonical interchange.
sl_6e_export<-function(report,s,path,profile=sl_6e_profile()){
  z<-sl_6e_check(report,s,profile)
  manifest<-sl_installed_manifest()
  sl_6e_need(!file.exists(path)&&dir.create(path,recursive=FALSE),'REPORT_PATH','new report directory required')
  writeLines(sl_6e_tsv(z$metrics),file.path(path,'metrics.tsv'),useBytes=TRUE)
  writeLines(sl_6e_tsv(z$scenario_counts),file.path(path,'counts.tsv'),useBytes=TRUE)
  writeLines(sl_6e_tsv(z$joint),file.path(path,'joint.tsv'),useBytes=TRUE)
  writeLines(sl_6e_text(z),file.path(path,'summary.txt'),useBytes=TRUE)
  writeBin(charToRaw(enc2utf8(z$provenance$header$source)),file.path(path,'study.sim'))
  writeLines(c(R.version.string,paste('Platform:',R.version$platform),paste('Serialization: RDS v3')),file.path(path,'environment.txt'),useBytes=TRUE)
  sl_6e_need(file.copy(manifest,file.path(path,'software.sha256')),'REPORT_PATH','software manifest copy failed')
  saveRDS(z,file.path(path,'scientific.rds'),version=3)
  saveRDS(s,file.path(path,'ledger.trusted.rds'),version=3)
  invisible(path)
}
sl_6e_verify_export<-function(path,s,procedure,profile=sl_6e_profile()){
  z<-sl_6e_report(s,procedure,profile)
  expected<-list(metrics.tsv=sl_6e_tsv(z$metrics),counts.tsv=sl_6e_tsv(z$scenario_counts),joint.tsv=sl_6e_tsv(z$joint),summary.txt=sl_6e_text(z))
  for(n in names(expected))sl_6e_need(identical(enc2utf8(readLines(file.path(path,n),warn=FALSE,encoding='UTF-8')),enc2utf8(expected[[n]])),'REPORT_INTEGRITY',paste('changed text',n))
  srcpath<-file.path(path,'study.sim')
  sl_6e_need(identical(readBin(srcpath,'raw',n=file.info(srcpath)$size),charToRaw(enc2utf8(z$provenance$header$source))),'REPORT_INTEGRITY','changed source bytes')
  sl_6e_need(identical(readLines(file.path(path,'software.sha256')),readLines(sl_installed_manifest())),'REPORT_INTEGRITY','changed software manifest')
  sl_6e_need(identical(readRDS(file.path(path,'scientific.rds')),z)&&identical(readRDS(file.path(path,'ledger.trusted.rds')),s),'REPORT_INTEGRITY','changed trusted-local evidence')
  invisible(TRUE)
}

# C6.2 U02: common source-bound native request binder; no filesystem action,
# dispatch, evaluation or scientific admission. Historical wrappers retain
# their original schemas. Only explicit scoped summary kinds are accepted.
sl_c6_request_local <- function(execute_source,report_source,source,profile,plan,store,snapshot_label,summary=NULL,allow_metric=FALSE){
    need<-sl_w1b_need
    need(is.raw(execute_source)&&is.raw(report_source)&&is.raw(source)&&
        is.character(store)&&length(store)==1L&&!is.na(store)&&nzchar(store)&&
        is.character(snapshot_label)&&length(snapshot_label)==1L&&!is.na(snapshot_label)&&nzchar(snapshot_label),
        'W3_REPORT_SOURCE','raw requests and explicit logical labels required')
    parse_one<-function(x,tag){
        d<-sl_parse(x,profile,'module')$tree$declarations
        need(length(d)==1L&&identical(d[[1L]]$tag,tag),'W3_REPORT_SOURCE','one scoped request declaration required');d[[1L]]
    }
    if(allow_metric){
        ds<-sl_parse(source,profile,'module')$tree$declarations
        tags<-vapply(ds,function(a)a$tag,character(1))
        need(sum(tags=='study_declaration')==1L&&sum(tags=='metric_declaration')==1L&&length(tags)==2L,
            'W3_REPORT_SOURCE','one study and its registered metric declaration required')
        study<-ds[[which(tags=='study_declaration')]]
    }else study<-parse_one(source,'study_declaration')
    ex<-parse_one(execute_source,'execute_declaration');r<-parse_one(report_source,'report_declaration')
    need(identical(ex$name,study$name)&&identical(r$name,study$name)&&
        identical(plan$identity$source_sha256,digest::digest(source,algo='sha256',serialize=FALSE)),
        'W3_REPORT_STUDY','aligned study and request required')
    bind<-function(a,n,v){
        x<-sl_b_ungroup(a$expression)
        need(identical(a$tag,'binding')&&identical(a$name,n)&&is.null(a$type)&&
            identical(x$tag,'string')&&identical(x$value,v),'W3_REPORT_BINDING','exact logical request label required')
    }
    need(is.null(summary)||identical(summary,'precision')||identical(summary,'failures'),'W3_REPORT_SCOPE','explicit report scope required')
    need(length(ex$body)==1L&&length(r$body)==(if(!is.null(summary))4L else 3L),'W3_REPORT_SCOPE','literal store, snapshot, table and registered optional summary only')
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
    if(!is.null(summary)){
        q<-r$body[[4L]];z<-sl_b_ungroup(q$expression)
        need(identical(q$tag,'report_expression')&&sl_f_call(z,'summarize',1L),'W3_REPORT_SUMMARY','registered summary required')
        arg<-z$arguments[[1L]];v0<-sl_b_ungroup(arg$expression)
        need(is.null(arg$name)&&identical(v0$tag,'name')&&identical(v0$name,summary),
            'W3_REPORT_SUMMARY','plain registered summary identifier required')
    }
    list(schema='SimLang-W3E4-report-request-v0.1',plan_id=plan$plan_id,execute_sha256=digest::digest(execute_source,algo='sha256',serialize=FALSE),
        report_sha256=digest::digest(report_source,algo='sha256',serialize=FALSE),store=store,snapshot_label=snapshot_label,columns=cols,keys=keys,
        path_resolution='explicit_trusted_path_not_source_evaluation')
}

# C6.4 U02: exact registered Normal report, not a new scientific reducer.
# Preserve each complete result record (including absent values and MCSE
# premises), the current source-bound snapshot and operational dispositions.
sl_c6_normal_report_local <- function(ctx,s,p){
    q<-ctx$plan;h<-q$identity;request<-ctx$binding$identity$request
    snap<-sl_w1g4_snapshot_local(s,q,p,sl_w1f1_procedure())
    need<-sl_w1b_need
    need(identical(request$keys,h$evaluations)&&identical(names(snap$rows),h$scenario_order)&&
        identical(snap$operational_tip,s$tip),'PUBLIC_REPORT_BINDING','exact source report and event prefix required')
    rows<-lapply(seq_along(h$scenario_order),function(i){
        sid<-h$scenario_order[[i]];b<-h$blocks[[sid]];ix<-seq.int(b$first_slot,b$last_slot)+1L
        cells<-snap$rows[[sid]]
        need(identical(names(cells),request$columns)&&
            identical(unname(lapply(cells,function(v)v$contract$key)),request$keys),
            'PUBLIC_REPORT_COLUMNS','exact ordered registered evaluation identities required')
        co<-setNames(vapply(c('Pending','Running','Interrupted','Recorded'),
            function(z)as.integer(sum(s$status[ix]==z)),integer(1)),c('Pending','Running','Interrupted','Recorded'))
        sc<-p$static$semantic$scenarios[[i]]
        need(identical(sc$id,sid),'PUBLIC_REPORT_SCENARIO','exact source scenario required')
        list(scenario=sid,public_design=sc$design[unlist(p$static$semantic$structure$public,use.names=FALSE)],
            declared=length(ix),recorded=co[['Recorded']],ledger_counts=co,attempts=sum(s$attempts[ix]),cells=cells)
    })
    op<-sl_c6_execution_view_local(s,ctx,'restore')
    id<-list(schema='SimLang-C6-report-v0.1',binding_id=ctx$binding$binding_id,request=request,
        snapshot_id=snap$snapshot_id,operational_tip=s$tip,sequence=s$sequence,
        rows_sha256=sl_w1e4_hash(rows),snapshot_custody='unsealed_current_view_not_named_historical_restore')
    list(schema=id$schema,report_id=sl_w1e4_hash(id),identity=id,status=snap$status,
        declared=snap$declared,recorded=snap$recorded,attempts=snap$attempts,
        operational_status=op$status,ledger_counts=op$counts,active=op$active,orphans=s$orphans,
        columns=request$columns,rows=rows,snapshot=snap,
        scope=snap$scope,evidence_assurance=snap$evidence_assurance,
        ideal_law_exactness=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
# The report label is bound by the native source; C6.4 is a current view
# only. It neither publishes a sealed snapshot nor restores a historical
# one by name. No new event, sampling, task replay or implicit execution.
sl_report <- function(source,execute_source,report_source,namespace,revision,capability,
                      store,snapshot_label,path,metadata=NULL){
    ctx<-sl_c6_execution_context_local(source,execute_source,report_source,namespace,revision,capability,
        store,snapshot_label,metadata)
    paths<-sl_c6_execution_paths_local(path)
    sl_c6_execution_store_check_local(paths,ctx)
    q<-ctx$plan;profile<-ctx$profile
    # One source-validated prefix for both science and operational reporting.
    if(ctx$route=='normal'){
        s<-sl_w1g3_restore(paths$ledger,q,source,profile,namespace,revision,metadata)
        p<-sl_w1d1_contracts(source,profile,namespace,revision,metadata)
        return(sl_c6_normal_report_local(ctx,s,p))
    }
    if(ctx$route=='fixed_common'){
        p<-sl_w2g2_context_local(q,source,profile,namespace,revision,metadata)
        s<-sl_w2g3_scan_local(paths$ledger,q,p);snap<-sl_w2g4_snapshot_local(s,q,p)
    }else if(ctx$route=='structured_fixed'){
        p<-sl_w3e2_context_local(q,source,profile,namespace,revision)
        s<-sl_w3e3_scan_local(paths$ledger,q,p);snap<-sl_w3e4_snapshot_local(s,q,p)
    }else{
        sl_w1b_need(ctx$route=='nested_adaptive','PUBLIC_REPORT_SCOPE','registered report adapter required')
        p<-sl_w4d2_context_local(q,source,profile,namespace,revision)
        s<-sl_w4d3_scan_local(paths$ledger,q,p);snap<-sl_w4d4_snapshot_local(s,q,p)
    }
    sl_c6_registered_report_local(ctx,s,snap)
}

# C6.5: project native result records without changing status, uncertainty,
# population or denominator. A custom-metric MCSE record retains its native
# mcse field (no fabricated denominator or universal admission flag).
sl_c6_registered_cells_local <- function(r,cap,columns){
    if(cap=='hypothesis')a<-r$point
    else if(cap %in% c('prediction','composition'))a<-setNames(list(r$point),columns)
    else if(cap=='custom_metric')a<-setNames(list(r$point,r$uncertainty),columns)
    else if(cap=='terminal_refusal')a<-c(r$point$results,setNames(list(r$paired),tail(columns,1L)))
    else if(cap %in% c('quadratic','support_recovery'))a<-setNames(list(r$performance),columns)
    else a<-r$performance$results
    sl_w1b_need(identical(names(a),columns)&&all(vapply(a,function(x)is.list(x)&&
        is.character(x$status)&&length(x$status)==1L&&!is.na(x$status),logical(1))),
        'PUBLIC_REPORT_COLUMNS','exact registered result inventory required')
    a
}
sl_c6_registered_report_local <- function(ctx,s,snap){
    q<-ctx$plan;h<-q$identity;request<-ctx$binding$identity$request;cap<-h$capability
    need<-sl_w1b_need
    adaptive<-identical(cap,'sequential_precision')
    need(identical(request$keys,h$evaluations)&&identical(names(snap$rows),h$scenario_order)&&
        identical(snap$identity$plan_id,q$plan_id)&&
        identical(if(ctx$route=='nested_adaptive')snap$identity$ledger_tip else snap$operational_tip,s$tip),
        'PUBLIC_REPORT_BINDING','exact registered snapshot and ledger prefix required')
    rows<-lapply(seq_along(h$scenario_order),function(i){
        sid<-h$scenario_order[[i]];b<-h$blocks[[i]];ix<-seq.int(b$first_slot,b$last_slot)+1L
        r<-snap$rows[[sid]]
        need(identical(r$scenario,sid),'PUBLIC_REPORT_SCENARIO','aligned scenario required')
        cells<-sl_c6_registered_cells_local(r,cap,request$columns)
        co<-setNames(vapply(c('Pending','Running','Interrupted','Recorded'),
            function(z)as.integer(sum(s$status[ix]==z)),integer(1)),c('Pending','Running','Interrupted','Recorded'))
        list(scenario=sid,declared=if(adaptive)NULL else length(ix),capacity=length(ix),recorded=co[['Recorded']],
            ledger_counts=co,attempts=sum(s$attempts[ix]),cells=cells,
            progress=if(ctx$route=='nested_adaptive')r$progress else NULL)
    })
    summary<-NULL
    if(identical(request$summary,'precision'))summary<-sl_w4d4_table_local(snap,request)$precision_summary
    if(identical(request$summary,'failures'))summary<-lapply(snap$rows,function(r)
        list(scenario=r$scenario,counts=r$point$counts,availability_classification_complete=r$point$availability_classification_complete,
            paired_classification_complete=r$paired$classification_complete))
    op<-sl_c6_execution_view_local(s,ctx,'restore')
    id<-list(schema='SimLang-C6-report-v0.1',binding_id=ctx$binding$binding_id,request=request,
        snapshot_id=snap$snapshot_id,operational_tip=s$tip,sequence=s$sequence,
        rows_sha256=sl_w1e4_hash(rows),summary_sha256=sl_w1e4_hash(summary),
        snapshot_custody='unsealed_current_view_not_named_historical_restore')
    list(schema=id$schema,report_id=sl_w1e4_hash(id),identity=id,status=snap$status,
        declared=if(adaptive)NULL else h$declared_units,prospective_capacity=h$declared_units,
        recorded=snap$recorded,attempts=snap$attempts,operational_status=op$status,ledger_counts=op$counts,
        active=op$active,orphans=s$orphans,columns=request$columns,rows=rows,summary=summary,snapshot=snap,
        scope=snap$scope,evidence_assurance='structural_restore_not_independent_scientific_replay',
        ideal_law_exactness=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
