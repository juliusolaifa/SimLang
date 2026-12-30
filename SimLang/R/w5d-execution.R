# W5D1 aggregate fingerprints use R serialization v2, which serializes
# ALTREP vectors as ordinary values rather than their lazy representation.
# Local same-build identity only; not a portable canonical wire format.
sl_w5d1_hash <- function(x)digest::digest(serialize(x,NULL,version=2),algo='sha256',serialize=FALSE)
# W5D1: actual incremental execution in one trusted call, bounded selected
# roster. No caller-supplied receipts are trusted, no persistence or dispatch.
# Full external replay remains W5C. Counts concern actual local invocations.
sl_w5d1_execute <- function(old_source,new_source,profile,namespace,old_revision,new_revision,origin_slots,destination_slots){
    need<-sl_w1b_need
    plan<-sl_w5b2_plan(old_source,new_source,profile,namespace,old_revision,new_revision)
    ctx<-sl_w5c1_context(plan,old_source,new_source,profile,namespace,old_revision,new_revision)
    sl_w5d1_core_local(ctx,old_source,new_source,profile,origin_slots,destination_slots)
}
# Internal only: restored cache must be validated within this call by W5D2.
sl_w5d1_core_local <- function(ctx,old_source,new_source,profile,origin_slots,destination_slots,restored=NULL){
    need<-sl_w1b_need;plan<-ctx$plan;h<-plan$identity
    persistent<-!is.null(restored)
    validate<-function(x,n){
        need(is.integer(x)&&is.null(attributes(x))&&length(x)<=24L&&!anyNA(x)&&
            !anyDuplicated(x)&&all(x>=0L&x<n),'EXT_EXEC_SLOTS','at most 24 distinct bounded integer slots required')
        sort(x)
    }
    origin_slots<-validate(origin_slots,h$origin_units)
    destination_slots<-validate(destination_slots,h$destination_units)
    counts<-c(origin_data=0L,origin_methods=0L,destination_data=0L,destination_methods=0L,
        reused_data=0L,reused_methods=0L,blocked_units=0L)
    tick<-function(n,k=1L)counts[[n]]<<-as.integer(counts[[n]]+k)
    compute<-function(p,source,u,obs,selected)sl_w5d1_values_local(p,source,profile,u,obs,selected)
    projections<-sl_w5d1_projections_local
    # Only freshly generated receipts enter this lexical local cache.
    old<-if(persistent)restored else setNames(lapply(origin_slots,function(k){
        a<-sl_w5d1_origin_record_local(ctx,old_source,profile,k)
        tick('origin_data');tick('origin_methods',as.integer(length(a$candidate$methods)))
        a
    }),as.character(origin_slots))
    dest<-setNames(lapply(destination_slots,function(k){
        B<-h$destination_replicates;sid<-names(h$rows)[[k%/%B+1L]];j<-as.integer(k%%B+1L)
        t<-sl_w5b2_task_local(plan,sid,j);rec<-t$identity$allocation_record
        u<-list(study=ctx$destination$identity$study,scenario=sid,replicate=j)
        inherited<-identical(t$identity$allocation_status,'OriginAllocationCandidate')
        cached<-if(inherited)old[[as.character(rec$slot)]]else NULL
        r<-list(task=t,unit=u,observation=NULL,data_status=NULL,methods=list(),status='Blocked')
        if(inherited&&is.null(cached)){
            tick('blocked_units');r$data_status<-'OriginNotRetained';return(r)
        }
        if(inherited){
            obs<-cached$observation
            need(identical(obs$identity$record,rec)&&identical(obs$identity$config,h$config)&&
                identical(obs$identity$data_signature_sha256,ctx$destination$rows[[sid]]$data_sha256)&&
                (persistent||identical(obs$identity$sample_sha256,sl_w1e4_hash(obs$sample))),
                'EXT_EXEC_DATA_CUSTODY','in-call origin record and signature required')
            tick('reused_data');r$data_status<-'ReusedOrigin'
        }else{
            tick('destination_data');obs<-sl_w5c1_new_local(ctx,sid,j);r$data_status<-'NewObservation'
        }
        r$observation<-obs
        if(obs$identity$status!='Available'){
            tick('blocked_units');r$status<-'ObservationUnavailable';return(r)
        }
        dm<-ctx$destination$rows[[sid]]$methods;fresh<-character();reuse<-list()
        for(m in names(dm)){
            om<-if(inherited)ctx$origin$rows[[obs$identity$unit$scenario]]$methods else list()
            ix<-sl_c5_method_signature_match(om,dm[[m]],'EXT_EXEC_AMBIGUOUS')
            q<-if(length(ix))cached$projections[[names(om)[[ix]]]]else NULL
            if(!is.null(q)&&all(vapply(q,function(x)x$status=='Available',logical(1)))){
                need(identical(names(q),names(dm[[m]]$roles)),'EXT_EXEC_PORTS','aligned output names required')
                reuse[[m]]<-list(projection=q,origin_method=names(om)[[ix]],origin_candidate_sha256=if(persistent)sl_w5d1_hash(cached$candidate)else sl_w1e4_hash(cached$candidate))
                tick('reused_methods')
            }else fresh<-c(fresh,m)
        }
        v<-compute(ctx$destination,new_source,u,obs,fresh)
        tick('destination_methods',as.integer(length(v$methods)))
        qnew<-projections(ctx$destination,u,v)
        r$methods<-setNames(lapply(names(dm),function(m){
            roles<-dm[[m]]$roles
            for(role in roles)sl_d_role_check(ctx$destination$procedures$static$ir$rho,role)
            if(!is.null(reuse[[m]])){
                z<-reuse[[m]]
                list(status='ReusedMethod',projection=z$projection,roles=roles,origin_method=z$origin_method,
                    origin_candidate_sha256=z$origin_candidate_sha256,local_candidate=NULL)
            }else list(status='NewMethod',projection=qnew[[m]],roles=roles,origin_method=NULL,
                origin_candidate_sha256=NULL,local_candidate=v$methods[[m]])
        }),names(dm))
        r$status<-if(all(vapply(r$methods,function(m)all(vapply(m$projection,function(x)x$status=='Available',logical(1))),logical(1))))'CompletePreview'else'PartiallyWithheld'
        r
    }),as.character(destination_slots))
    need(identical(counts,sl_c5_extension_counts_local(old,dest,persistent)),
        'EXT_EXEC_COUNTS','actual invocation counts differ from retained outcome inventory')
    id<-list(schema=if(persistent)'SimLang-W5D2-restored-extension-v0.1'else'SimLang-W5D1-in-call-extension-v0.2',hash_encoding='R-serialization-v2-local',plan_id=plan$plan_id,
        origin_slots=origin_slots,destination_slots=destination_slots,counts=counts,
        origin_sha256=sl_w5d1_hash(old),destination_sha256=sl_w5d1_hash(dest))
    list(identity=id,execution_id=sl_w5d1_hash(id),origin=old,destination=dest,
        scientific_admission=FALSE,aggregation_authorized=FALSE,persistence_qualified=FALSE,dispatch_authorized=FALSE)
}

# Trusted lexical boundary: no imported execution object or admission
# flags. Source reconstruction and optional anchored restore happen here.
sl_c5_extension_evaluate <- function(old_source,new_source,profile,namespace,old_revision,new_revision,
                                     origin_slots,destination_slots,checkpoint=NULL,expected_sha256=NULL){
    ctx<-sl_w5d2_context(old_source,new_source,profile,namespace,old_revision,new_revision)
    persistent<-!is.null(checkpoint)
    sl_w1b_need(persistent==!is.null(expected_sha256)&&(!persistent||identical(origin_slots,integer())),
        'EXT_ADMISSION_CUSTODY','explicit fresh execution or anchored origin restore required')
    cache<-if(persistent)sl_w5d2_restore_local(checkpoint,expected_sha256,ctx)else NULL
    z<-sl_w5d1_core_local(ctx,old_source,new_source,profile,
        if(persistent)cache$header$slots else origin_slots,destination_slots,
        restored=if(persistent)cache$origin else NULL)
    a<-sl_c5_extension_admit_local(ctx,z,persistent)
    list(execution=z,admission=a,evaluation=sl_c5_extension_evaluate_local(ctx,a),
        checkpoint_sha256=expected_sha256,scope='bounded_registered_local_extension_evaluation',
        general_scientific_admission=FALSE,dispatch_authorized=FALSE)
}

# Single shared scientific origin realization, independent of any destination.
sl_w5d1_values_local <- function(p,source,profile,u,obs,selected){
    if(!length(selected)||obs$identity$status!='Available')return(NULL)
    v<-sl_w5c2_values_local(p,source,profile,u$scenario,u$replicate,obs,unname(selected))
    sl_w1b_need(setequal(names(v$methods),selected),'EXT_EXEC_METHODS','selected execution inventory mismatch')
    v
}
sl_w5d1_projections_local <- function(p,u,v){
    if(is.null(v))return(list())
    setNames(lapply(names(v$methods),function(m)sl_w5c2_projection_local(p,u$scenario,m,v)),names(v$methods))
}
sl_w5d1_origin_record_local <- function(ctx,source,profile,slot){
    obs<-sl_w5c1_origin_local(ctx,slot);u<-obs$identity$unit;p<-ctx$origin
    v<-sl_w5d1_values_local(p,source,profile,u,obs,names(p$rows[[u$scenario]]$methods))
    list(observation=obs,candidate=v,projections=sl_w5d1_projections_local(p,u,v))
}

# C7.6C4 R02/R03/C04: standalone periodic origin evidence may cross into
# the existing W5 extension engine only through source-reconstructed,
# independently anchored current boundary custody. This adapter never
# calls the origin scientific executor or treats a missing record as new.
sl_c7_extension_from_origin_local <- function(old_source,new_source,origin_execute_source,origin_report_source,
        profile,namespace,old_revision,new_revision,old_store,origin_snapshot_label,path,anchor,destination_slots){
    need<-sl_w1b_need
    sl_c5_roster_batch(destination_slots,'EXT_EXEC_SLOTS','one to 24 distinct destination slots required')
    need(is.character(path)&&length(path)==1L&&!is.na(path)&&dir.exists(path)&&!is.null(anchor),
        'EXT_ORIGIN_CUSTODY','existing trusted origin directory and independent checkpoint anchor required')
    origin<-sl_c7_origin_context_local(old_source,origin_execute_source,origin_report_source,
        profile,namespace,old_revision,old_store,origin_snapshot_label)
    s<-sl_c5_event_scan_local(file.path(path,'events'),origin$plan,
        sl_c7_origin_ledger_header_local(origin),sl_c7_origin_validator_local(origin))
    # Current exact boundary only; no silent historical-prefix selection.
    sl_c5_checkpoint_verify_local(path,s,anchor)
    need(length(s$orphans)==0L,'EXT_ORIGIN_CUSTODY','orphan-free anchored prefix required')
    ctx<-sl_w5d2_context(old_source,new_source,profile,namespace,old_revision,new_revision)
    h<-ctx$plan$identity;o<-origin$plan$identity
    need(identical(origin$origin,ctx$origin)&&identical(o$origin_contract,h$origin_contract)&&
        identical(o$config,h$config)&&identical(o$origin_templates,h$origin_templates)&&
        identical(o$origin_units,h$origin_units)&&identical(o$origin_replicates,h$origin_replicates),
        'EXT_ORIGIN_COMPATIBILITY','exact origin source, contracts and reserved allocation required')
    need(all(destination_slots>=0L&destination_slots<h$destination_units),'EXT_EXEC_SLOTS','declared destination slots required')
    # Only requested inherited slots enter the bounded cache. Other origin
    # records remain in their original ledger; absent inherited slots block.
    tasks<-lapply(sort(destination_slots),function(k){
        sid<-names(h$rows)[[k%/%h$destination_replicates+1L]]
        sl_w5b2_task_local(ctx$plan,sid,as.integer(k%%h$destination_replicates+1L))
    })
    inherited<-Filter(function(t)identical(t$identity$allocation_status,'OriginAllocationCandidate'),tasks)
    slots<-sort(unique(vapply(inherited,function(t)t$identity$allocation_record$slot,integer(1))))
    slots<-slots[s$status[slots+1L]=='Recorded']
    cache<-setNames(lapply(slots,function(k){
        x<-s$terminal[[k+1L]]
        sl_c7_origin_validator_local(origin)(x,origin$plan,k)
        a<-x$origin[[1L]]
        need(identical(a$observation$identity$record,sl_w5b2_origin_local(ctx$plan,k)),
            'EXT_ORIGIN_COMPATIBILITY','exact retained allocation record required')
        a
    }),as.character(slots))
    z<-sl_w5d1_core_local(ctx,old_source,new_source,profile,slots,destination_slots,restored=cache)
    a<-sl_c5_extension_admit_local(ctx,z,TRUE)
    list(execution=z,admission=a,evaluation=sl_c5_extension_evaluate_local(ctx,a),
        checkpoint_sha256=anchor$sha256,origin_custody=list(binding_id=origin$binding$binding_id,
            plan_id=origin$plan$plan_id,anchor=anchor,sequence=s$sequence,tip=s$tip,
            selected_origin_slots=slots,origin_replayed=FALSE),
        scope='bounded_registered_local_extension_evaluation',general_scientific_admission=FALSE,dispatch_authorized=FALSE)
}
