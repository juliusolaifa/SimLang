# W5C1: deterministic verification of represented observation receipts.
# Same installed software and prospective W5B2 lineage only. No historic
# migration, method receipt reuse, evaluation admission, or execution ledger.
sl_w5c1_context <- function(plan,old_source,new_source,profile,namespace,old_revision,new_revision){
    sl_w5b2_check(plan,old_source,new_source,profile,namespace,old_revision,new_revision)
    h<-plan$identity
    a<-sl_w5b1_contracts(old_source,profile,namespace,old_revision)
    b<-sl_w5b1_contracts(new_source,profile,namespace,new_revision)
    need<-sl_w1b_need
    need(identical(a$contract_id,h$origin_contract)&&identical(b$contract_id,h$destination_contract),
        'EXT_RECEIPT_CONTEXT','source-bound contracts required')
    laws<-function(s,p,r)sl_w1d4_plan(s,profile,namespace,r,p$metadata,
        lapply(names(p$rows),function(k)sl_5e_selector(k,1L)))$laws
    list(plan=plan,origin=a,destination=b,origin_laws=laws(old_source,a,old_revision),
        destination_laws=laws(new_source,b,new_revision))
}
# The receipt's origin identity does not depend on a destination revision.
# Only called with source-reconstructed context and locally projected record.
sl_w5c1_sample_local <- function(ctx,side,record){
    need<-sl_w1b_need;h<-ctx$plan$identity
    need(side %in% c('origin','destination'),'EXT_RECEIPT_SIDE','explicit allocation owner required')
    a<-record$request$address;p<-ctx[[side]];l<-ctx[[paste0(side,'_laws')]][[a$scenario]]
    need(!is.null(l)&&identical(record$request$contract,l$law$contract)&&
        identical(record$request$budget,as.integer(l$count*2L))&&
        identical(l$law$steps_per_sample,2L)&&identical(l$law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&
        identical(a$namespace,h$config$namespace)&&record$slot>=0L&&record$slot<h$config$capacity,
        'EXT_RECEIPT_STREAM','source-aligned bounded stream required')
    cursor<-sl_5b_at(h$config,record,0L);k<-record$request$budget
    batch<-sl_5b_draw_local(cursor,k)
    sample<-sl_5c_sample_local(cursor,l$law,l$count,k,batch)
    need(identical(sample$start,cursor)&&identical(sample$cursor$record,record)&&
        identical(sample$cursor$used,k)&&identical(sample$primitive_steps,k)&&
        length(sample$numerators)==k&&identical(sample$count,l$count),
        'EXT_RECEIPT_CONSUMPTION','exact fixed primitive consumption required')
    if(sample$status=='Available')need(identical(sample$payload$shape,list(l$count))&&
        length(sample$payload$items)==l$count,'EXT_RECEIPT_SHAPE','represented observation shape required')
    id<-list(schema='SimLang-W5C1-observation-v0.1',owner_contract=p$contract_id,
        source_sha256=p$identity$source_sha256,software_manifest_sha256=p$identity$software_manifest_sha256,
        unit=list(study=p$identity$study,scenario=a$scenario,replicate=a$replicate),
        data_signature_sha256=p$rows[[a$scenario]]$data_sha256,config=h$config,record=record,
        sample_sha256=sl_w1e4_hash(sample),status=sample$status)
    list(identity=id,receipt_id=sl_w1e4_hash(id),sample=sample,
        ideal_law_exactness=FALSE,scientific_admission=FALSE,method_reuse_authorized=FALSE)
}
sl_w5c1_origin_local <- function(ctx,slot)
    sl_w5c1_sample_local(ctx,'origin',sl_w5b2_origin_local(ctx$plan,slot))
sl_w5c1_link_local <- function(ctx,scenario,replicate,receipt){
    need<-sl_w1b_need
    t<-sl_w5b2_task_local(ctx$plan,scenario,replicate);r<-t$identity$allocation_record
    inherited<-identical(t$identity$allocation_status,'OriginAllocationCandidate')
    need(inherited,'EXT_RECEIPT_NEW','new allocation cannot consume an origin receipt')
    expected<-sl_w5c1_origin_local(ctx,r$slot)
    need(identical(receipt,expected),'EXT_RECEIPT_REPLAY','origin observation differs from deterministic source and stream replay')
    need(identical(receipt$identity$data_signature_sha256,ctx$destination$rows[[scenario]]$data_sha256),
        'EXT_RECEIPT_SIGNATURE','destination scientific data signature mismatch')
    available<-identical(receipt$identity$status,'Available')
    id<-list(schema='SimLang-W5C1-link-v0.1',plan_id=ctx$plan$plan_id,task_id=t$task_id,
        destination_contract=ctx$destination$contract_id,destination=t$identity$destination,
        origin_receipt_id=receipt$receipt_id,origin_unit=receipt$identity$unit,
        allocation_record=r,observation_sha256=if(available)sl_w1e4_hash(receipt$sample$payload)else NULL,
        status=if(available)'VerifiedObservationLink'else'OriginObservationUnavailable')
    list(identity=id,link_id=sl_w1e4_hash(id),receipt=receipt,
        observation_link_verified=available,scientific_admission=FALSE,method_reuse_authorized=FALSE,
        dispatch_authorized=FALSE)
}
# External evidence boundary: rebuild both sources and the allocation first.
sl_w5c1_verify <- function(plan,old_source,new_source,profile,namespace,old_revision,new_revision,scenario,replicate,receipt){
    ctx<-sl_w5c1_context(plan,old_source,new_source,profile,namespace,old_revision,new_revision)
    sl_w5c1_link_local(ctx,scenario,replicate,receipt)
}
sl_w5c1_new_local <- function(ctx,scenario,replicate){
    t<-sl_w5b2_task_local(ctx$plan,scenario,replicate)
    sl_w1b_need(identical(t$identity$allocation_status,'NewAllocation'),'EXT_RECEIPT_ORIGIN','preserved stream requires explicit origin receipt')
    sl_w5c1_sample_local(ctx,'destination',t$identity$allocation_record)
}
