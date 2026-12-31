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
sl_c6_request_local <- function(execute_source,report_source,source,profile,plan,store,snapshot_label,summary=NULL,allow_metric=FALSE,periodic_origin=FALSE){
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
    need(is.logical(periodic_origin)&&length(periodic_origin)==1L&&!is.na(periodic_origin),
        'W3_REPORT_SCOPE','explicit request policy scope required')
    need(length(ex$body)==(if(periodic_origin)3L else 1L)&&length(r$body)==(if(!is.null(summary))4L else 3L),
        'W3_REPORT_SCOPE','registered execute fields and report table required')
    policy<-NULL
    if(periodic_origin){
        need(is.null(summary)&&!allow_metric&&identical(plan$identity$replication$policy,'fixed'),
            'PUBLIC_ORIGIN_POLICY','fixed registered origin scope required')
        policy<-sl_c7_periodic_policy_local(ex$body[2:3])
    }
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
    out<-list(schema='SimLang-W3E4-report-request-v0.1',plan_id=plan$plan_id,execute_sha256=digest::digest(execute_source,algo='sha256',serialize=FALSE),
        report_sha256=digest::digest(report_source,algo='sha256',serialize=FALSE),store=store,snapshot_label=snapshot_label,columns=cols,keys=keys,
        path_resolution='explicit_trusted_path_not_source_evaluation')
    if(periodic_origin)out$periodic_policy<-policy
    out
}

# C7.6C1: exact native binding to the EXISTING every-100 policy. This
# is validation only; no publication, execution, retention or reuse here.
sl_c7_periodic_policy_local <- function(fields){
    need<-sl_w1b_need
    need(length(fields)==2L&&identical(vapply(fields,function(x)x$name,character(1)),c('checkpoint','retain'))&&
        all(vapply(fields,function(x)identical(x$tag,'binding')&&is.null(x$type),logical(1))),
        'PUBLIC_ORIGIN_POLICY','exact checkpoint and retain bindings required')
    c0<-sl_b_ungroup(fields[[1L]]$expression);r<-sl_b_ungroup(fields[[2L]]$expression)
    need(identical(c0$tag,'call')&&identical(c0$callee$tag,'name')&&identical(c0$callee$name,'every')&&
        length(c0$arguments)==2L&&is.null(c0$arguments[[1L]]$name)&&identical(c0$arguments[[2L]]$name,'unit'),
        'PUBLIC_ORIGIN_POLICY','literal every(count, unit=replicates) required')
    n<-sl_f_integer(sl_f_literal(c0$arguments[[1L]]$expression))
    u<-sl_b_ungroup(c0$arguments[[2L]]$expression)
    need(identical(n,100L)&&identical(u$tag,'name')&&identical(u$name,'replicates')&&
        identical(r$tag,'name')&&identical(r$name,'replicate_results'),
        'PUBLIC_ORIGIN_POLICY','only registered every-100 and replicate-results retention supported')
    list(checkpoint='every_100_recorded_units_r1',every=100L,unit='replicates',
        retain='replicate_results',backend='serial',scope='prospective_policy_binding_only')
}
# Reconstruct from the base source alone. No destination revision is
# invented. The prospective plan is not permission to execute, nor a
# W5 source-pair receipt. A later lifecycle increment must bind actual
# retained evidence and its verified compatibility to the origin identity.
sl_c7_origin_plan_local <- function(source,profile,namespace,revision){
    need<-sl_w1b_need
    p<-sl_w5b1_contracts(source,profile,namespace,revision)
    need(length(p$specs)==1L&&identical(p$specs[[1L]]$critical_family,'StudentT')&&
        all(vapply(p$rows,function(x)identical(vapply(x$evaluations,function(e)e$operation,character(1),USE.NAMES=FALSE),c('rmse','coverage')),logical(1))),
        'PUBLIC_ORIGIN_SCOPE','registered single Student origin with RMSE and coverage required')
    list(contract=p,plan=sl_w1g1_plan(source,profile,namespace,revision,p$metadata))
}
sl_c7_origin_request_local <- function(source,execute_source,report_source,profile,namespace,revision,store,snapshot_label){
    z<-sl_c7_origin_plan_local(source,profile,namespace,revision)
    p<-z$contract;plan<-z$plan
    request<-sl_c6_request_local(execute_source,report_source,source,profile,plan,store,snapshot_label,periodic_origin=TRUE)
    id<-list(schema='SimLang-C7-origin-request-v0.1',origin_contract=p$contract_id,plan_id=plan$plan_id,
        source_sha256=p$identity$source_sha256,software_manifest_sha256=p$identity$software_manifest_sha256,
        namespace=namespace,revision=revision,request=request)
    list(identity=id,binding_id=sl_w1e4_hash(id),plan=plan,contract=p,
        status='ProspectiveOriginPolicyBound',filesystem_action=FALSE,
        scientific_admission=FALSE,dispatch_authorized=FALSE)
}

# C6.4 U02: exact registered Normal report, not a new scientific reducer.
# Preserve each complete result record (including absent values and MCSE
# premises), the current source-bound snapshot and operational dispositions.
sl_c6_normal_report_local <- function(ctx,s,p,snap=NULL){
    q<-ctx$plan;h<-q$identity;request<-ctx$binding$identity$request
    if(is.null(snap))snap<-sl_w1g4_snapshot_local(s,q,p,sl_w1f1_procedure())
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
                      store,snapshot_label,path,metadata=NULL,checkpoint_anchor=NULL,resources=NULL,evaluation_profile=NULL){
    sl_sr_profile_local(evaluation_profile,capability)
    if(!is.null(resources))sl_rc2_resources_local(resources,capability)
    if(sl_rc1_public_route_local(capability)){
        l<-sl_rc1_public_lifecycle_local(source,execute_source,report_source,namespace,revision,
            store,snapshot_label,metadata,checkpoint_anchor,capability=capability,resources=resources,evaluation_profile=evaluation_profile)
        return(sl_m1_report_entry_local(source,namespace,revision,NULL,path,l$context$m2,l=l))
    }
    if(identical(capability,'retained_origin')){
        sl_w1b_need(is.null(metadata),'PUBLIC_NOMINAL_METADATA','origin metadata derived from source')
        return(sl_c7_origin_report_local(source,execute_source,report_source,namespace,revision,store,snapshot_label,path,checkpoint_anchor))
    }
    sl_w1b_need(is.null(checkpoint_anchor),'PUBLIC_ORIGIN_ANCHOR','checkpoint anchor only for retained origin')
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

# C6.7: locally reconstruct the same native report, never accept a caller
# supplied report or an exported projection as scientific evidence.
sl_c6_report_custody_local <- function(source,execute_source,report_source,namespace,revision,capability,
                                       store,snapshot_label,path,metadata,seal_store,snapshot_anchor,checkpoint_anchor=NULL,
                                       resources=NULL,evaluation_profile=NULL,extension=FALSE){
    sl_sr_profile_local(evaluation_profile,capability)
    need<-sl_w1b_need
    if(!is.null(resources))sl_rc2_resources_local(resources,capability)
    need(identical(extension,FALSE)||identical(extension,TRUE),'PUBLIC_REPORT_CUSTODY','explicit logical extension selection required')
    historical<-!is.null(seal_store)||!is.null(snapshot_anchor)
    need(if(extension)identical(capability,'common_probability')&&is.null(evaluation_profile)&&
             !is.null(seal_store)&&!is.null(snapshot_anchor)&&is.null(metadata)&&is.null(checkpoint_anchor)
         else if(historical)is.null(path)&&!is.null(seal_store)&&!is.null(snapshot_anchor)&&is.null(metadata)&&is.null(checkpoint_anchor)
         else !is.null(path),'PUBLIC_REPORT_CUSTODY','choose live source-bound store or independently anchored W4 snapshot')
    if(sl_rc1_public_route_local(capability)){
        r<-if(extension){
            l<-sl_rc1_public_lifecycle_local(source,execute_source,report_source,namespace,revision,
                store,snapshot_label,NULL,NULL,capability,resources,evaluation_profile)
            sl_rc4_extension_read_local(l,seal_store,snapshot_anchor,path)
        }else if(historical)sl_snapshot(source,execute_source,report_source,namespace,revision,
            capability,store,snapshot_label,seal_store,'restore',anchor=snapshot_anchor,resources=resources,evaluation_profile=evaluation_profile)else
            sl_report(source,execute_source,report_source,namespace,revision,capability,store,snapshot_label,
                path,metadata,checkpoint_anchor,resources,evaluation_profile)
        r$identity$snapshot_id<-r$snapshot_id
        r$identity$snapshot_anchor<-snapshot_anchor
        r$report_id<-sl_w1e4_hash(r$identity)
        r$columns<-r$identity$request$columns
        r$declared<-sum(vapply(r$rows,function(x)x$declared,integer(1)))
        r$recorded<-sum(vapply(r$rows,function(x)as.integer(x$status_counts[['Recorded']]),integer(1)))
        r$attempts<-sum(vapply(r$rows,function(x)x$attempts,integer(1)))
        r$status<-if(r$recorded==r$declared)'CompleteRecorded'else'Incomplete'
        r$evidence_assurance<-if(extension){
            if(is.null(path))'independently_anchored_extension_chain'else'live_append_verified_with_anchored_extension_chain'
        }else if(historical)'independently_anchored_common_event_prefix'else'current_common_event_prefix'
        return(r)
    }
    if(!historical)return(sl_report(source,execute_source,report_source,namespace,revision,capability,
        store,snapshot_label,path,metadata,checkpoint_anchor))
    x<-sl_snapshot(source,execute_source,report_source,namespace,revision,capability,store,snapshot_label,
        seal_store,'restore',anchor=snapshot_anchor)
    ctx<-sl_c6_execution_context_local(source,execute_source,report_source,namespace,revision,capability,
        store,snapshot_label,NULL)
    q<-ctx$plan;p<-x$contracts
    s<-sl_c5_seal_event_restore_local(x$files,sl_w4d3_header(q),q,sl_w4d3_validator(p),
        sl_w4d3_apply_local,function(h)sl_w4d3_base_local(h,q))
    r<-sl_c6_registered_report_local(ctx,s,x$snapshot)
    r$identity$snapshot_custody<-'independently_anchored_historical_W4'
    r$identity$snapshot_anchor<-snapshot_anchor
    r$report_id<-sl_w1e4_hash(r$identity)
    r
}

# Inspection is a lossless typed view. A missing field is a zero-length
# named-list selection, whereas a present NULL remains a named NULL.
# No conversion of missing, withheld, interval or MCSE values to zero.
sl_c6_report_inspection_local <- function(r){
    need<-sl_w1b_need
    rows<-lapply(r$rows,function(row){
        need(identical(names(row$cells),r$columns),'PUBLIC_REPORT_COLUMNS','exact ordered report cells required')
        cells<-lapply(row$cells,function(cell){
            need(is.list(cell)&&!is.null(names(cell))&&!anyDuplicated(names(cell))&&
                is.character(cell[['status']])&&length(cell[['status']])==1L&&!is.na(cell[['status']]),
                'PUBLIC_REPORT_CELL','typed native report cell required')
            select<-function(n)cell[intersect(n,names(cell))]
            list(status=cell[['status']],fields=names(cell),values=select(c('value','mcse','point','lower','upper')),
                denominator=select('denominator'),reason=select('reason'),
                population=select(c('population','contract','conditioning_premise')),
                uncertainty=select(c('uncertainty','uncertainty_scope','uncertainty_admitted','applicability','numerical','joint')),
                record=cell)
        })
        out<-row;out$cells<-cells;out
    })
    list(schema='SimLang-C6-report-inspection-v0.1',report_id=r$report_id,identity=r$identity,
        status=r$status,operational_status=r$operational_status,columns=r$columns,
        accounting=r[intersect(c('declared','prospective_capacity','recorded','attempts','ledger_counts','active','orphans'),names(r))],
        rows=rows,summary=r[intersect('summary',names(r))],scope=r$scope,
        evidence_assurance=r$evidence_assurance,ideal_law_exactness=FALSE,
        scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_inspect_report <- function(source,execute_source,report_source,namespace,revision,capability,
                              store,snapshot_label,path=NULL,metadata=NULL,seal_store=NULL,snapshot_anchor=NULL,
                              checkpoint_anchor=NULL,resources=NULL,evaluation_profile=NULL,extension=FALSE){
    sl_sr_profile_local(evaluation_profile,capability)
    r<-sl_c6_report_custody_local(source,execute_source,report_source,namespace,revision,capability,
        store,snapshot_label,path,metadata,seal_store,snapshot_anchor,checkpoint_anchor,resources,evaluation_profile,extension)
    sl_c6_report_inspection_local(r)
}
# A same-build local export contains the exact report, source and provenance.
# It does not contain an authoritative replacement ledger. Verification
# reconstructs the expected bytes from independent custody and never
# deserializes export bytes, even when a caller supplies a matching digest.
sl_export_report <- function(source,execute_source,report_source,namespace,revision,capability,
                             store,snapshot_label,export_path,action,path=NULL,metadata=NULL,
                             seal_store=NULL,snapshot_anchor=NULL,anchor=NULL,checkpoint_anchor=NULL,resources=NULL,evaluation_profile=NULL,extension=FALSE){
    sl_sr_profile_local(evaluation_profile,capability)
    need<-sl_w1b_need
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&action %in% c('publish','verify'),
        'PUBLIC_EXPORT_ACTION','explicit publish or verify required')
    need(is.character(export_path)&&length(export_path)==1L&&!is.na(export_path)&&nzchar(export_path)&&
        dir.exists(dirname(export_path)),'PUBLIC_EXPORT_PATH','explicit trusted local export file required')
    need(if(action=='publish')is.null(anchor)&&!file.exists(export_path) else is.list(anchor),
        'PUBLIC_EXPORT_CUSTODY','new file for publish or independently retained anchor for verify')
    for(directory in Filter(Negate(is.null),list(path,seal_store))){
        parent<-normalizePath(dirname(export_path),mustWork=TRUE)
        custody<-normalizePath(directory,mustWork=TRUE)
        need(!identical(parent,custody)&&!startsWith(parent,paste0(custody,.Platform$file.sep)),
            'PUBLIC_EXPORT_PATH','export must be separate from evidence custody directory')
    }
    if(action=='verify'){
        sl_5a_fields(anchor,c('sha256','report_id','snapshot_id'))
        need(all(vapply(anchor,sl_w1g3_digest_ok,logical(1))),'PUBLIC_EXPORT_ANCHOR','exact independent producer anchor required')
    }
    r<-sl_c6_report_custody_local(source,execute_source,report_source,namespace,revision,capability,
        store,snapshot_label,path,metadata,seal_store,snapshot_anchor,checkpoint_anchor,resources,evaluation_profile,extension)
    z<-list(schema='SimLang-C6-report-export-v0.1',source=source,execute_source=execute_source,
        report_source=report_source,metadata=metadata,
        software_manifest=sl_c5_seal_bytes_local(sl_installed_manifest(),1024^2),
        environment=list(R=R.version.string,platform=R.version$platform,arch=R.version$arch,
            digest=as.character(utils::packageVersion('digest'))),
        report=r,inspection=sl_c6_report_inspection_local(r),
        custody='same_build_projection_requires_independent_source_and_evidence',
        scientific_admission=FALSE,dispatch_authorized=FALSE)
    if(!is.null(resources))z$resources<-sl_rc2_resources_local(resources,capability)
    # Serialization v2 avoids ALTREP-specific representation. This is a
    # local R artifact, not a portable wire format or signature.
    bytes<-serialize(z,NULL,version=2)
    need(length(bytes)>0L&&length(bytes)<=64*1024^2,'PUBLIC_EXPORT_SIZE','bounded report artifact required')
    sha<-function(b)digest::digest(b,algo='sha256',serialize=FALSE)
    expected<-list(sha256=sha(bytes),report_id=r$report_id,snapshot_id=r$identity$snapshot_id)
    if(action=='publish'){
        tmp<-tempfile('.simlang-report-',tmpdir=dirname(export_path))
        on.exit(unlink(tmp),add=TRUE)
        writeBin(bytes,tmp)
        need(identical(sl_c5_seal_bytes_local(tmp),bytes),'PUBLIC_EXPORT_ROUNDTRIP','exact export readback required')
        need(!file.exists(export_path)&&isTRUE(file.rename(tmp,export_path)),
            'PUBLIC_EXPORT_PUBLISH','new export publication failed')
        return(expected)
    }
    b<-sl_c5_seal_bytes_local(export_path)
    need(identical(sha(b),anchor$sha256),'PUBLIC_EXPORT_DIGEST','export bytes differ from producer anchor')
    need(identical(anchor$report_id,expected$report_id)&&identical(anchor$snapshot_id,expected$snapshot_id),
        'PUBLIC_EXPORT_IDENTITY','export does not describe reconstructed evidence prefix')
    need(identical(b,bytes)&&identical(anchor,expected),'PUBLIC_EXPORT_CONTENT','export differs from independently reconstructed projection')
    list(verified=TRUE,anchor=expected,scope=z$custody,scientific_admission=FALSE,dispatch_authorized=FALSE)
}

# C7.6C3: source-bound origin report is a current projection of retained
# full records. No replay, sampling, new scientific reducer or import.
sl_c7_origin_report_local <- function(source,execute_source,report_source,namespace,revision,store,snapshot_label,path,anchor){
    profile<-sl_installed_profile()
    ctx<-sl_c7_origin_context_local(source,execute_source,report_source,profile,namespace,revision,store,snapshot_label)
    s<-sl_c5_event_scan_local(file.path(path,'events'),ctx$plan,sl_c7_origin_ledger_header_local(ctx),sl_c7_origin_validator_local(ctx))
    sl_c7_origin_verify_boundary_local(path,s,anchor)
    p<-ctx$origin$procedures;q<-ctx$binding$plan
    # The roster is the original prospective source roster. The snapshot
    # records the actual W5 lineage identity, not a substituted W1 allocation.
    snap<-sl_w1g4_snapshot_local(s,q,p,sl_w1f1_procedure(),
        values_local=sl_c7_origin_values_local,ledger_plan_id=ctx$plan$plan_id,
        evidence_scope='trusted_local_retained_origin_complete_cohort_reduction')
    sl_c6_normal_report_local(list(plan=q,binding=ctx$binding),s,p,snap)
}
