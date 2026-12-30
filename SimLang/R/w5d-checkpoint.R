# W5D2: bounded trusted-local origin checkpoint, same source pair/build/R.
# Caller must retain the producer's digest independently of checkpoint bytes.
# R serialization is NOT an untrusted wire format; no hostile-file support,
# signature, concurrent writer, fsync, or general cross-revision migration.
sl_w5d2_header_local <- function(ctx,slots){
    h<-ctx$plan$identity
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&
        !anyNA(slots)&&!anyDuplicated(slots)&&all(slots>=0L&slots<h$origin_units),
        'EXT_CHECKPOINT_SLOTS','one to 24 distinct origin slots required')
    list(schema='SimLang-W5D2-origin-checkpoint-v0.1',plan_id=ctx$plan$plan_id,
        origin_contract=ctx$origin$contract_id,destination_contract=ctx$destination$contract_id,
        software_manifest_sha256=ctx$origin$identity$software_manifest_sha256,
        numerical_environment=list(R=R.version.string,platform=R.version$platform,arch=R.version$arch,
            digest=as.character(utils::packageVersion('digest'))),
        slots=sort(slots),encoding='R-serialization-v2-local',custody='trusted_local_single_writer_anchored_bytes')
}
sl_w5d2_context <- function(old_source,new_source,profile,namespace,old_revision,new_revision){
    plan<-sl_w5b2_plan(old_source,new_source,profile,namespace,old_revision,new_revision)
    sl_w5c1_context(plan,old_source,new_source,profile,namespace,old_revision,new_revision)
}
sl_w5d2_record_local <- function(ctx,old_source,new_source,profile,slots){
    h<-sl_w5d2_header_local(ctx,slots)
    z<-sl_w5d1_core_local(ctx,old_source,new_source,profile,h$slots,integer())
    list(header=h,origin=z$origin,origin_sha256=sl_w5d1_hash(z$origin),production_counts=z$identity$counts)
}
sl_w5d2_bytes_local <- function(x)serialize(x,NULL,version=2)
sl_w5d2_digest_local <- function(bytes)digest::digest(bytes,algo='sha256',serialize=FALSE)
sl_w5d2_publish <- function(path,old_source,new_source,profile,namespace,old_revision,new_revision,slots){
    need<-sl_w1b_need
    need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path)&&dir.exists(dirname(path))&&!file.exists(path),
        'EXT_CHECKPOINT_PATH','new trusted local file required')
    ctx<-sl_w5d2_context(old_source,new_source,profile,namespace,old_revision,new_revision)
    x<-sl_w5d2_record_local(ctx,old_source,new_source,profile,slots)
    bytes<-sl_w5d2_bytes_local(x)
    need(length(bytes)>0L&&length(bytes)<=64L*1024L^2,'EXT_CHECKPOINT_SIZE','bounded checkpoint required')
    tmp<-tempfile('.simlang-w5d2-',tmpdir=dirname(path));on.exit(unlink(tmp),add=TRUE)
    writeBin(bytes,tmp)
    check<-readBin(tmp,'raw',n=length(bytes)+1L)
    need(identical(check,bytes)&&identical(unserialize(check),x),'EXT_CHECKPOINT_ROUNDTRIP','exact checkpoint readback required')
    need(!file.exists(path)&&isTRUE(file.rename(tmp,path)),'EXT_CHECKPOINT_PUBLISH','publication failed')
    list(schema='SimLang-W5D2-producer-anchor-v0.1',sha256=sl_w5d2_digest_local(bytes),
        header=x$header,origin_sha256=x$origin_sha256,production_counts=x$production_counts)
}
# Trusted external digest must be checked against bytes BEFORE deserialization.
# Structural/source checks do not certify a forged checkpoint and anchor pair.
sl_w5d2_restore_local <- function(path,expected_sha256,ctx){
    need<-sl_w1b_need
    need(sl_w1g3_digest_ok(expected_sha256),'EXT_CHECKPOINT_ANCHOR','independently retained producer digest required')
    need(is.character(path)&&length(path)==1L&&!is.na(path)&&file.exists(path)&&!dir.exists(path),
        'EXT_CHECKPOINT_PATH','existing trusted local file required')
    n<-file.info(path)$size
    need(length(n)==1L&&!is.na(n)&&n>0&&n<=64*1024^2,'EXT_CHECKPOINT_SIZE','bounded checkpoint required')
    bytes<-readBin(path,'raw',n=as.integer(n)+1L)
    need(length(bytes)==n&&identical(sl_w5d2_digest_local(bytes),expected_sha256),
        'EXT_CHECKPOINT_DIGEST','checkpoint bytes differ from retained producer digest')
    sl_w5d2_check_record_local(unserialize(bytes),ctx)
}
# Common in-memory validation of locally retained origin records.
sl_w5d2_check_record_local <- function(x,ctx){
    need<-sl_w1b_need
    sl_5a_fields(x,c('header','origin','origin_sha256','production_counts'))
    h<-sl_w5d2_header_local(ctx,x$header$slots)
    sl_w5d2_check_origin_records_local(x,ctx,h)
}
# The source-pair and standalone headers are reconstructed by their own
# custody adapters. Scientific origin-record validation has one owner.
sl_w5d2_check_origin_records_local <- function(x,ctx,h){
    need<-sl_w1b_need
    sl_5a_fields(x,c('header','origin','origin_sha256','production_counts'))
    need(identical(x$header,h)&&identical(names(x$origin),as.character(h$slots))&&
        identical(x$origin_sha256,sl_w5d1_hash(x$origin)),
        'EXT_CHECKPOINT_CONTEXT','exact source pair, build, environment, slots and retained value fingerprint required')
    counts<-c(origin_data=as.integer(length(h$slots)),origin_methods=0L,destination_data=0L,destination_methods=0L,
        reused_data=0L,reused_methods=0L,blocked_units=0L)
    for(i in seq_along(h$slots)){
        a<-x$origin[[i]];sl_5a_fields(a,c('observation','candidate','projections'))
        obs<-a$observation;u<-obs$identity$unit;rec<-sl_w5b2_origin_local(ctx$plan,h$slots[[i]])
        p<-ctx$origin;row<-p$rows[[rec$request$address$scenario]]
        need(identical(obs$identity$record,rec)&&identical(obs$identity$config,ctx$plan$identity$config)&&
            identical(obs$identity$owner_contract,p$contract_id)&&identical(obs$identity$source_sha256,p$identity$source_sha256)&&
            identical(obs$identity$software_manifest_sha256,p$identity$software_manifest_sha256)&&
            identical(obs$identity$data_signature_sha256,row$data_sha256)&&
            identical(u,list(study=p$identity$study,scenario=rec$request$address$scenario,replicate=rec$request$address$replicate))&&
            identical(obs$sample$start$record,rec)&&identical(obs$sample$cursor$record,rec)&&
            identical(obs$sample$cursor$used,rec$request$budget)&&identical(obs$sample$primitive_steps,rec$request$budget)&&
            identical(obs$identity$status,obs$sample$status),
            'EXT_CHECKPOINT_OBSERVATION','source-bound origin stream and receipt required')
        if(obs$identity$status=='Available'){
            v<-a$candidate;bits<-lapply(obs$sample$payload$items,function(y)y$bits)
            need(identical(v$unit,u)&&identical(v$source_sha256,p$identity$source_sha256)&&
                identical(v$observation$bits,bits)&&identical(names(v$methods),names(row$methods)),
                'EXT_CHECKPOINT_METHOD','retained origin method and observation alignment required')
            q<-setNames(lapply(names(v$methods),function(m)sl_w5c2_projection_local(p,u$scenario,m,v)),names(v$methods))
            need(identical(a$projections,q),'EXT_CHECKPOINT_PROJECTION','retained projections differ from retained candidate')
            counts[['origin_methods']]<-as.integer(counts[['origin_methods']]+length(v$methods))
        }else need(is.null(a$candidate)&&identical(a$projections,list()),'EXT_CHECKPOINT_UNAVAILABLE','unavailable observation cannot carry methods')
    }
    need(identical(x$production_counts,counts),'EXT_CHECKPOINT_COUNTS','producer count inventory differs')
    x
}
sl_w5d2_resume <- function(path,expected_sha256,old_source,new_source,profile,namespace,old_revision,new_revision,destination_slots){
    ctx<-sl_w5d2_context(old_source,new_source,profile,namespace,old_revision,new_revision)
    x<-sl_w5d2_restore_local(path,expected_sha256,ctx)
    z<-sl_w5d1_core_local(ctx,old_source,new_source,profile,x$header$slots,destination_slots,restored=x$origin)
    list(schema='SimLang-W5D2-resume-v0.1',checkpoint_sha256=expected_sha256,
        producer_counts=x$production_counts,execution=z,origin_replayed=FALSE,
        custody='trusted_local_anchored_restore',scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w5d2_audit <- function(path,expected_sha256,old_source,new_source,profile,namespace,old_revision,new_revision){
    ctx<-sl_w5d2_context(old_source,new_source,profile,namespace,old_revision,new_revision)
    x<-sl_w5d2_restore_local(path,expected_sha256,ctx)
    expected<-sl_w5d2_record_local(ctx,old_source,new_source,profile,x$header$slots)
    sl_w1b_need(identical(x,expected),'EXT_CHECKPOINT_REPLAY','retained checkpoint differs from independent origin execution')
    invisible(TRUE)
}

# C5.5: source-bound W5 origin prefix adapter over the existing R02/R03
# lifecycle and W5D1 realization. No second scientific executor.
# Full source pair and allocation lineage unchanged; checkpoint policy is
# explicit runtime configuration, not new source grammar.
sl_w5d3_plan_local <- function(ctx)
    list(plan_id=ctx$plan$plan_id,identity=list(declared_units=ctx$plan$identity$origin_units))
sl_w5d3_header_local <- function(ctx){
    h<-sl_w1g3_header(sl_w5d3_plan_local(ctx))
    h$schema<-'SimLang-W5D3-origin-event-v0.1'
    h$retention<-'anchored_origin_records_r1'
    h$event_digits<-8L
    h$checkpoint_policy<-'every_100_recorded_units_r1'
    q<-sl_w5d2_header_local(ctx,0L);q$slots<-NULL
    h$source_pair<-q
    h
}
sl_w5d3_validator_local <- function(ctx)function(x,plan,slot){
    sl_w1b_need(identical(x$header$slots,slot)&&identical(x$header$plan_id,plan$plan_id),
        'EXT_CHECKPOINT_SLOTS','one exact origin unit required')
    sl_w5d2_check_record_local(x,ctx);invisible(TRUE)
}
sl_w5d3_start_local <- function(path,ctx){
    sl_w1b_need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path)&&
        dir.exists(dirname(path))&&!file.exists(path)&&isTRUE(dir.create(path)),
        'LEDGER_PATH','new trusted origin directory required')
    sl_c5_event_start_local(file.path(path,'events'),sl_w5d3_header_local(ctx))
}
sl_w5d3_scan_local <- function(path,ctx)
    sl_c5_event_scan_local(file.path(path,'events'),sl_w5d3_plan_local(ctx),sl_w5d3_header_local(ctx),sl_w5d3_validator_local(ctx))
sl_w5d3_restore_local <- function(path,ctx,anchor){
    s<-sl_w5d3_scan_local(path,ctx)
    sl_c5_checkpoint_verify_local(path,s,anchor)
    s
}
# Trusted locally reconstructed state only. Explicit anchored restore for
# continuation at a boundary; refuse crossing a boundary in one batch.
# A failed checkpoint publication is not successful scheduled custody.
sl_w5d3_run_local <- function(path,ctx,old_source,new_source,profile,s,slots,retry=FALSE,anchor=NULL){
    need<-sl_w1b_need;plan<-sl_w5d3_plan_local(ctx)
    need(identical(s$header,sl_w5d3_header_local(ctx)),'LEDGER_HEADER','exact source-bound origin state required')
    sl_c5_periodic_run_local(path,plan,s,slots,retry,anchor,sl_w5d3_validator_local(ctx),function(slot){
        # Preserve existing W5D2 local v2 value representation.
        unserialize(sl_w5d2_bytes_local(sl_w5d2_record_local(ctx,old_source,new_source,profile,slot)))
    })
}

# C7.6C2: native request-bound origin, without a future destination.
# The W1 prospective plan supplies exact templates and roster; actual
# execution identity binds the W5 reserved lineage, not the W1 plan id.
sl_c7_origin_context_local <- function(source,execute_source,report_source,profile,namespace,revision,store,snapshot_label){
    b<-sl_c7_origin_request_local(source,execute_source,report_source,profile,namespace,revision,store,snapshot_label)
    h<-b$plan$identity; p<-b$contract
    need<-sl_w1b_need
    need(identical(names(h$blocks),names(p$rows))&&identical(h$replication,p$identity$replication),
        'PUBLIC_ORIGIN_PLAN','aligned origin contracts and roster required')
    id<-list(schema='SimLang-C7-origin-allocation-v0.1',binding_id=b$binding_id,
        origin_contract=p$contract_id,origin_units=h$declared_units,origin_replicates=h$replication$replicates,
        declared_units=h$declared_units,
        config=sl_w5_origin_config_local(namespace,h$replication$seed),
        origin_templates=lapply(h$blocks,function(x)x$request_template))
    list(binding=b,plan=list(identity=id,plan_id=sl_w1e4_hash(id)),origin=p,
        origin_laws=lapply(h$blocks,function(x)x$law))
}
sl_c7_origin_record_header_local <- function(ctx,slot){
    sl_w1b_need(is.integer(slot)&&length(slot)==1L&&!is.na(slot)&&slot>=0L&&slot<ctx$plan$identity$origin_units,
        'EXT_CHECKPOINT_SLOTS','one exact origin slot required')
    list(schema='SimLang-C7-origin-record-v0.1',plan_id=ctx$plan$plan_id,
        origin_contract=ctx$origin$contract_id,binding_id=ctx$binding$binding_id,
        software_manifest_sha256=ctx$origin$identity$software_manifest_sha256,
        numerical_environment=list(R=R.version.string,platform=R.version$platform,arch=R.version$arch,
            digest=as.character(utils::packageVersion('digest'))),
        slots=slot,encoding='R-serialization-v2-local',custody='trusted_local_single_writer_anchored_bytes')
}
sl_c7_origin_record_local <- function(ctx,source,profile,slot){
    h<-sl_c7_origin_record_header_local(ctx,slot)
    old<-setNames(list(sl_w5d1_origin_record_local(ctx,source,profile,slot)),as.character(slot))
    x<-list(header=h,origin=old,origin_sha256=sl_w5d1_hash(old),
        production_counts=sl_c5_extension_counts_local(old,list(),FALSE))
    unserialize(sl_w5d2_bytes_local(x))
}
sl_c7_origin_validator_local <- function(ctx)function(x,plan,slot){
    sl_w1b_need(identical(plan$plan_id,ctx$plan$plan_id),'PUBLIC_ORIGIN_PLAN','exact origin allocation required')
    sl_w5d2_check_origin_records_local(x,ctx,sl_c7_origin_record_header_local(ctx,slot))
    invisible(TRUE)
}
sl_c7_origin_ledger_header_local <- function(ctx){
    h<-sl_w1g3_header(ctx$plan)
    h$schema<-'SimLang-C7-origin-event-v0.1'
    h$retention<-'replicate_results'
    h$event_digits<-8L
    h$checkpoint_policy<-ctx$binding$identity$request$periodic_policy$checkpoint
    h$origin_binding<-ctx$binding$identity
    h
}
# Internal lifecycle only; the public API and scientific report are later
# increments. Reconstruct the exact source/request on every entry, not a
# caller-supplied state or a destination-specific credential.
sl_c7_origin_lifecycle_local <- function(source,execute_source,report_source,namespace,revision,store,snapshot_label,
                                         path,action,slots=NULL,retry=FALSE,anchor=NULL,reason=NULL){
    need<-sl_w1b_need
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&action %in% c('start','run','restore','recover','audit'),
        'PUBLIC_ORIGIN_ACTION','explicit origin action required')
    need(is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&(action=='run'||!retry),
        'PUBLIC_ORIGIN_RETRY','explicit retry only for run')
    if(action %in% c('run','audit'))sl_c5_roster_batch(slots,'LEDGER_BATCH','one to 24 distinct origin slots required')
    else need(is.null(slots),'PUBLIC_ORIGIN_SLOTS','slots only for run or audit')
    if(action=='recover')sl_i3_id(reason)else need(is.null(reason),'PUBLIC_ORIGIN_REASON','reason only for recovery')
    need(is.null(anchor)||action %in% c('run','restore','audit'),'PUBLIC_ORIGIN_ANCHOR','anchor only for boundary read/continuation')
    profile<-sl_installed_profile()
    ctx<-sl_c7_origin_context_local(source,execute_source,report_source,profile,namespace,revision,store,snapshot_label)
    plan<-ctx$plan;header<-sl_c7_origin_ledger_header_local(ctx);validate<-sl_c7_origin_validator_local(ctx)
    execute<-function(slot)sl_c7_origin_record_local(ctx,source,profile,slot)
    events<-file.path(path,'events')
    cp<-NULL
    if(action=='start'){
        need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path)&&
            dir.exists(dirname(path))&&!file.exists(path)&&isTRUE(dir.create(path)),
            'LEDGER_PATH','new trusted origin directory required')
        s<-sl_c5_event_start_local(events,header)
    }else{
        s<-sl_c5_event_scan_local(events,plan,header,validate)
        n<-sl_c5_checkpoint_count_local(s)
        if(action=='run'){
            z<-sl_c5_periodic_run_local(path,plan,s,slots,retry,anchor,validate,execute)
            s<-z$state;cp<-z$checkpoint
        }else if(action=='recover'){
            need(!is.null(s$active),'LEDGER_ACTIVE','explicit active attempt required')
            need(n==0L||n%%100L!=0L,'CHECKPOINT_BOUNDARY','recovery after an anchored boundary requires separate qualification')
            s<-sl_c5_event_append_local(events,plan,s,'interrupt',s$active$slot,s$active$attempt,list(reason=reason),validate)
        }else{
            sl_c7_origin_verify_boundary_local(path,s,anchor)
            if(action=='audit'){
                need(all(slots>=0L&slots<plan$identity$declared_units)&&all(s$status[slots+1L]=='Recorded'),
                    'LEDGER_AUDIT_STATUS','recorded origin units required')
                for(slot in slots)need(identical(s$terminal[[slot+1L]],execute(slot)),
                    'LEDGER_SCIENTIFIC_REPLAY','origin evidence differs from independent replay')
            }
        }
    }
    list(binding_id=ctx$binding$binding_id,plan_id=plan$plan_id,state=s,checkpoint=cp,
        scope='trusted_local_source_bound_origin_lifecycle',scientific_admission=FALSE,dispatch_authorized=FALSE)
}

# Common boundary read for lifecycle and public report.
sl_c7_origin_verify_boundary_local <- function(path,s,anchor){
    n<-sl_c5_checkpoint_count_local(s)
    if(!is.null(anchor)||n>0L&&n%%100L==0L)sl_c5_checkpoint_verify_local(path,s,anchor)
    invisible(TRUE)
}
