# W4B2: registered outer Normal observations and nested empirical indices.
# All primitive positions reserved; chunks are an internal bounded draw detail.
# No bootstrap means, interval, population admission or performance here.
sl_w4b2_plan <- function(source,profile,namespace,revision){
    p<-sl_w4b1_contracts(source,profile,namespace,revision)
    # Reuse scalar Normal sampling-only projection with coverage evaluation key.
    q<-p;q$evaluation<-p$evaluations[[1L]]
    g<-sl_fixed_normal_scalar_plan_local(q,source,profile,namespace,revision,'SimLang-W4B2-outer-plan-v0.1',FALSE)
    h<-g$identity;N<-h$declared_units;B<-h$replicates
    h$config<-sl_5a_config(namespace,p$replication$seed,as.integer(2L*N))
    g$identity<-h;g$plan_id<-sl_w1e4_hash(h)
    blocks<-lapply(seq_along(p$scenarios),function(i){
        s<-p$scenarios[[i]];pr<-s$procedure;l<-h$laws[[i]]
        a<-sl_5a_address(namespace,s$id,1L,'data',sl_i3_path(sl_key_token(p$study),p$observed))
        b<-sl_5a_address(namespace,s$id,1L,'resampling',sl_i3_path(sl_key_token(p$method),p$output,'empirical_indices'))
        contract<-sl_i3_path('SimLang-W4B2-empirical-index-v0.1',sl_5b_backend,sl_w1e4_hash(pr))
        list(scenario=s$id,first_slot=as.integer((i-1L)*B),last_slot=as.integer(i*B-1L),count=s$count,procedure=pr,
            data_request=sl_5a_request(a,l$law$contract,as.integer(2L*s$count)),
            inner_request=sl_5a_request(b,contract,pr$randomization$budget))
    })
    id<-list(schema='SimLang-W4B2-plan-v0.1',study=p$study,source_sha256=p$source_sha256,
        software_manifest_sha256=h$software_manifest_sha256,namespace=namespace,revision=revision,
        scenario_order=h$scenario_order,replicates=B,declared_units=N,declared_streams=as.integer(2L*N),
        declared_inner=p$replication$declared_inner,config=h$config,outer_plan_id=g$plan_id,blocks=blocks,
        allocation='scenario_then_outer_replication_then_data_resampling_r1',
        slot_scope='immutable_complete_plan_not_subset_or_attempt_order')
    list(identity=id,plan_id=sl_w1e4_hash(id),outer=g,status='ProspectiveCompleteRoster',
        registered_state_realized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w4b2_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w4b2_plan(source,profile,namespace,revision)),'BOOT_PLAN_REPLAY','plan differs from source replay')
    invisible(TRUE)
}
sl_w4b2_task_local <- function(plan,slot){
    h<-plan$identity;slot<-sl_5a_int(slot,0L,h$declared_units-1L)
    i<-slot%/%h$replicates+1L;j<-slot%%h$replicates+1L;b<-h$blocks[[i]]
    project<-function(r,k)sl_c5_project_record(r,j,as.integer(2L*slot+k))
    id<-list(plan_id=plan$plan_id,slot=slot,unit=list(study=h$study,scenario=b$scenario,replicate=j),
        streams=list(project(b$data_request,0L),project(b$inner_request,1L)),procedure=b$procedure)
    list(identity=id,task_id=sl_w1e4_hash(id),state_realized=FALSE,dispatch_authorized=FALSE)
}
# Pure bounded mapping over ordered groups of four primitive numerators.
# A zero attempt denotes exhaustion; no fallback and no partial index payload.
sl_w4b2_indices_local <- function(numerators,grid){
    need<-sl_w1b_need
    need(identical(grid,sl_w4b1_grid_local(grid$grid,grid$count))&&
        is.double(numerators)&&is.null(attributes(numerators))&&length(numerators)>=4L&&length(numerators)<=100000L&&length(numerators)%%4L==0L&&
        all(is.finite(numerators)&numerators==floor(numerators)&numerators>=1&numerators<=grid$grid),
        'BOOT_INDEX_GRID','complete four-position blocks of exact grid numerators required')
    m<-length(numerators)%/%4L;attempt<-integer(m);chosen<-numeric(m)
    for(k in 1:4){
        v<-numerators[seq.int(k,length(numerators),by=4L)]
        take<-attempt==0L&v<=grid$accept_through
        attempt[take]<-k;chosen[take]<-v[take]
    }
    failed<-which(attempt==0L)
    indices<-if(length(failed))NULL else as.integer(1+(chosen-1)-floor((chosen-1)/grid$count)*grid$count)
    list(status=if(length(failed))'Unresolved'else'Available',indices=indices,attempts=attempt,
        first_failed=if(length(failed))failed[[1L]]else NULL,failed_count=as.integer(length(failed)))
}
sl_w4b2_resample_local <- function(config,record,procedure){
    need<-sl_w1b_need;pr<-procedure;g<-pr$randomization
    need(identical(pr,sl_w4b1_procedure(pr$count))&&identical(record$request$budget,g$budget)&&
        identical(record$request$address$role,'resampling')&&identical(record$request$contract,
            sl_i3_path('SimLang-W4B2-empirical-index-v0.1',sl_5b_backend,sl_w1e4_hash(pr)))&&
        record$slot>=0L&&record$slot<config$capacity,'BOOT_STREAM','registered resampling request required')
    start<-sl_5b_at(config,record,0L);cursor<-start
    n<-pr$count;B<-pr$inner_replicates;per<-g$steps_per_resample
    # Chunk only on complete resample boundaries; all blocks consumed even on failure.
    spans<-sl_c5_reserved_chunks(B,per,g$budget)
    indices<-integer(n*B);counts<-integer(4L);failed<-0L;first<-NULL;chunks<-list()
    for(span in spans){
        j<-span$first;end<-span$last;steps<-span$steps;offset<-cursor$used
        need(identical(offset,span$offset),'BOOT_CONSUMPTION','exact ordered reserved chunk offset required')
        batch<-sl_5b_draw_local(cursor,steps);cursor<-batch$cursor
        need(identical(cursor$record,record)&&identical(cursor$used,offset+steps)&&batch$primitive_steps==steps,
            'BOOT_CONSUMPTION','exact reserved primitive consumption required')
        z<-sl_w4b2_indices_local(batch$numerators,g$grid)
        counts<-counts+tabulate(z$attempts,nbins=4L)
        failed<-failed+z$failed_count
        if(z$status=='Available')indices[seq.int((j-1L)*n+1L,end*n)]<-z$indices
        else if(is.null(first)){
            k<-z$first_failed-1L
            first<-list(inner=as.integer(j+k%/%n),index=as.integer(k%%n+1L))
        }
        chunks[[length(chunks)+1L]]<-list(first_inner=j,last_inner=end,first_offset=offset,primitive_steps=steps,
            numerators_sha256=sl_w1e4_hash(batch$numerators),failed_count=z$failed_count)
    }
    need(cursor$used==g$budget&&sum(counts)+failed==B*n,'BOOT_COMPLETION','complete reserved child roster required')
    sl_c5_reserved_ledger_check(chunks,B,n,g$attempts_per_index,g$budget,failed)
    if(failed>0L)indices<-NULL
    list(schema='SimLang-W4B2-resampling-v0.1',status=if(failed>0L)'Unresolved'else'Available',
        code=if(failed>0L)'INDEX_REJECTION_EXHAUSTED'else NULL,backend=sl_5b_backend,
        contract=record$request$contract,procedure_sha256=sl_w1e4_hash(pr),start=start,cursor=cursor,
        primitive_steps=g$budget,shape=list(B,n),order='row-major',indices=indices,
        indices_sha256=if(is.null(indices))NULL else sl_w1e4_hash(indices),
        accepted_attempt_counts=counts,failed_count=failed,first_failed=first,chunks=chunks,
        ideal_iid_grid_exactness=FALSE,scientific_admission=FALSE)
}
sl_w4b2_unit_local <- function(plan,p,slot){
    h<-plan$identity;t<-sl_w4b2_task_local(plan,slot);u<-t$identity
    z<-sl_fixed_normal_sample_local(plan$outer,p,slot,u$streams[[1L]]$slot)
    need<-sl_w1b_need;s<-z$scenario
    need(identical(z$unit,u$unit)&&identical(z$sample$start$record,u$streams[[1L]])&&
        identical(z$sample$cursor$record,u$streams[[1L]])&&identical(z$sample$cursor$used,u$streams[[1L]]$request$budget)&&
        identical(s$procedure,u$procedure),'BOOT_OUTER_CUSTODY','source-bound observed sample and task required')
    r<-list(unit=u$unit,task_id=t$task_id,sample=z$sample,observation_sha256=NULL,resampling=NULL,method_access=NULL,
        status='GeneratorUnavailable',ideal_law_exactness=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
    if(z$sample$status=='Available'){
        need(identical(z$sample$payload$shape,list(s$count))&&length(z$sample$payload$items)==s$count,'BOOT_OBSERVED','exact observed extent required')
        ac<-sl_d_access(p$policy,p$method,sl_d_derive(p$policy,list(sl_d_information(p$policy,p$observed_token),sl_d_information(p$policy,p$public_token))))
        deny<-sl_d_access(p$policy,p$method,sl_d_information(p$policy,p$truth_token))
        need(ac$status=='authorized'&&!ac$oracle&&deny$status=='denied','BOOT_ACCESS','observations and public count only')
        r$method_access<-ac;r$observation_sha256<-sl_w1e4_hash(z$sample$payload)
        r$resampling<-sl_w4b2_resample_local(h$config,u$streams[[2L]],s$procedure)
        r$status<-if(r$resampling$status=='Available')'ResamplingAvailable'else'ResamplingUnresolved'
    }
    list(schema='SimLang-W4B2-unit-v0.1',plan_id=plan$plan_id,slot=slot,receipt=r,receipt_sha256=sl_w1e4_hash(r))
}
sl_w4b2_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'BOOT_BATCH','one to 24 distinct integer slots required')
    sl_w4b2_plan_check(plan,source,profile,namespace,revision)
    sl_w1b_need(all(slots>=0L&slots<plan$identity$declared_units),'BOOT_SLOT','declared outer slots required')
    p<-sl_w4b1_contracts(source,profile,namespace,revision)
    lapply(slots,function(k)sl_w4b2_unit_local(plan,p,k))
}
sl_w4b2_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w4b2_execute(plan,source,profile,namespace,revision,slots)),
        'BOOT_RESAMPLING_REPLAY','receipt differs from deterministic registered resampling replay')
    invisible(TRUE)
}
