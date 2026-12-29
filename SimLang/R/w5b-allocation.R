# W5B2: prospective append-only allocation over a single reserved lineage.
# The origin is planned here, not an externally verified historical receipt.
# Destination logical unit and immutable allocation request are distinct.
sl_w5b2_plan <- function(old_source,new_source,profile,namespace,old_revision,new_revision){
    need<-sl_w1b_need
    need(!identical(old_revision,new_revision),'EXT_REVISION','distinct source revisions required')
    a<-sl_w5b1_contracts(old_source,profile,namespace,old_revision)
    b<-sl_w5b1_contracts(new_source,profile,namespace,new_revision)
    z<-sl_w5b1_compare(a,b,old_source,new_source,profile,namespace,old_revision,new_revision)
    need(z$identity$seed_match,'EXT_SEED','changed seed requires a separate lineage; no extension')
    A<-a$identity$replication$replicates;B<-b$identity$replication$replicates
    probe<-function(s,p,r)sl_w1d4_plan(s,profile,namespace,r,p$metadata,
        lapply(names(p$rows),function(k)sl_5e_selector(k,1L)))
    pa<-probe(old_source,a,old_revision);pb<-probe(new_source,b,new_revision)
    templates<-function(p,q){
        ids<-names(p$rows)
        need(identical(names(q$laws),ids)&&length(q$tasks)==length(ids),'EXT_LAW_ROSTER','source-aligned law roster required')
        setNames(lapply(seq_along(ids),function(i){
            r<-q$tasks[[i]]$request;l<-q$laws[[i]]
            need(identical(r,sl_5a_request_check(r))&&identical(r$address$scenario,ids[[i]])&&
                identical(r$address$replicate,1L)&&identical(l$count,p$rows[[i]]$count)&&
                identical(l$law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&
                identical(r$contract,l$law$contract)&&identical(r$budget,as.integer(2L*l$count)),
                'EXT_LAW','aligned Normal allocation template required')
            r
        }),ids)
    }
    ta<-templates(a,pa);tb<-templates(b,pb)
    N<-as.integer(length(ta)*A);M<-as.integer(length(tb)*B)
    # Reserve enough slots for both bounded source rosters from the outset.
    config<-sl_5a_config(namespace,a$identity$replication$seed,24000L)
    all_templates<-c(unname(ta),unname(tb))
    need(!anyDuplicated(vapply(all_templates,function(r)sl_5a_token(r$address),character(1))),
        'EXT_ADDRESS','revision-qualified origin and destination addresses must be distinct')
    next_slot<-N
    rows<-lapply(seq_along(tb),function(i){
        c0<-z$identity$rows[[i]];j<-match(c0$origin,names(ta));overlap<-c0$overlap
        old_slots<-integer()
        if(overlap>0L){
            need(length(j)==1L&&!is.na(j)&&identical(ta[[j]]$contract,tb[[i]]$contract)&&
                identical(ta[[j]]$budget,tb[[i]]$budget),'EXT_STREAM_CONTRACT','compatible represented sampler required')
            old_slots<-as.integer((j-1L)*A+seq_len(overlap)-1L)
        }
        new_slots<-as.integer(next_slot+seq_len(B-overlap)-1L)
        next_slot<<-as.integer(next_slot+length(new_slots))
        list(destination=names(tb)[[i]],origin=c0$origin,overlap=overlap,
            origin_index=if(overlap>0L)as.integer(j)else NULL,slots=c(old_slots,new_slots))
    })
    names(rows)<-names(tb)
    slots<-unlist(lapply(rows,function(r)r$slots),use.names=FALSE)
    need(length(slots)==M&&!anyDuplicated(slots)&&next_slot<=config$capacity&&
        identical(sort(slots[slots>=N]),as.integer(N+seq_len(next_slot-N)-1L)),
        'EXT_SLOT','distinct destination slots and contiguous appended allocation required')
    id<-list(schema='SimLang-W5B2-allocation-v0.1',origin_contract=a$contract_id,destination_contract=b$contract_id,
        comparison_id=z$comparison_id,origin_revision=old_revision,destination_revision=new_revision,
        origin_source_sha256=a$identity$source_sha256,destination_source_sha256=b$identity$source_sha256,
        config=config,origin_replicates=A,destination_replicates=B,origin_templates=ta,destination_templates=tb,
        origin_units=N,destination_units=M,allocated_units=next_slot,rows=rows,
        allocation='prospective_reserved_append_only_full_stream_r1',
        origin_receipts='NotVerified')
    list(identity=id,plan_id=sl_w1e4_hash(id),status='ProspectiveAllocationCompatibility',
        state_realized=FALSE,reuse_authorized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w5b2_record_local <- function(template,replicate,slot){
    a<-template$address;a$replicate<-replicate
    sl_5a_record(sl_5a_request(a,template$contract,template$budget),slot)
}
sl_w5b2_origin_local <- function(plan,slot){
    h<-plan$identity;slot<-sl_5a_int(slot,0L,h$origin_units-1L);A<-h$origin_replicates
    sl_w5b2_record_local(h$origin_templates[[slot%/%A+1L]],as.integer(slot%%A+1L),slot)
}
sl_w5b2_task_local <- function(plan,scenario,replicate){
    h<-plan$identity;need<-sl_w1b_need
    need(is.character(scenario)&&length(scenario)==1L&&!is.na(scenario)&&scenario %in% names(h$rows),
        'EXT_SCENARIO','destination scenario required')
    replicate<-sl_5a_int(replicate,1L,h$destination_replicates)
    r<-h$rows[[scenario]];slot<-r$slots[[replicate]]
    origin<-replicate<=r$overlap
    rec<-if(origin)sl_w5b2_origin_local(plan,slot)else sl_w5b2_record_local(h$destination_templates[[scenario]],replicate,slot)
    id<-list(plan_id=plan$plan_id,destination=list(scenario=scenario,replicate=replicate),
        allocation_record=rec,allocation_status=if(origin)'OriginAllocationCandidate'else'NewAllocation',
        origin_receipt_status='NotVerified')
    list(identity=id,task_id=sl_w1e4_hash(id),reuse_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w5b2_check <- function(plan,old_source,new_source,profile,namespace,old_revision,new_revision){
    sl_w1b_need(identical(plan,sl_w5b2_plan(old_source,new_source,profile,namespace,old_revision,new_revision)),
        'EXT_ALLOCATION_REPLAY','source-reconstructed allocation required')
    invisible(TRUE)
}
