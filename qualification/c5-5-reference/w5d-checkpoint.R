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
    x<-unserialize(bytes)
    sl_5a_fields(x,c('header','origin','origin_sha256','production_counts'))
    h<-sl_w5d2_header_local(ctx,x$header$slots)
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
