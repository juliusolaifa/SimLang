# W1G2: direct realization of selected full-plan scientific units.
# A local context is constructed afresh per batch, never imported from callers.
# No general dispatch, persistence, attempt ledger or cohort aggregation.
sl_w1g2_core_local <- function(plan,p,source,profile,slot) {
    need <- sl_w1b_need
    h <- plan$identity; q <- sl_w1g1_task_local(plan,slot)
    selector <- q$selector; rec <- q$prospective_record
    l <- h$blocks[[selector$scenario]]$law
    need(identical(p$study,h$study)&&identical(p$source_sha256,h$source_sha256)&&
         identical(rec$request$contract,l$law$contract)&&
         identical(l$law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&
         identical(l$law$steps_per_sample,2L)&&identical(rec$slot,slot)&&
         identical(rec$request$budget,as.integer(l$count*2L)),
         'FULL_TASK_CONTEXT','locally validated complete-plan allocation and Normal law required')
    cursor <- sl_5b_at(h$config,rec,0L)
    k <- rec$request$budget
    b <- sl_5b_draw_local(cursor,k)
    need(identical(b$cursor$used,k)&&identical(b$cursor$record,rec)&&
         identical(b$primitive_steps,k)&&length(b$numerators)==k&&length(b$uniforms)==k,
         'FULL_TASK_STEPS','fixed complete primitive batch required')
    sample <- sl_5c_sample_local(cursor,l$law,l$count,k,b)
    task <- list(selector=selector,request=rec$request)
    testing <- identical(p$schema,'SimLang-W2B1-hypothesis-contracts-v0.1')
    receipt <- if(testing)sl_w2b3_finish_local(p,source,profile,selector,task,l,sample)else
        sl_w1d4_finish_validated(p,source,profile,selector,task,l,sample)
    list(schema=if(testing)'SimLang-W2B3-task-receipt-v0.1'else'SimLang-W1G2-task-receipt-v0.1',plan_id=plan$plan_id,slot=slot,
         selector=selector,receipt=receipt,receipt_sha256=sl_w1e4_hash(receipt),
         scope='complete_plan_selected_unit_represented_observation',
         ideal_law_exactness=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w1g2_execute <- function(plan,source,profile,namespace,revision,metadata,slots) {
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&
                length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
                'FULL_TASK_BATCH','one to 24 distinct integer slots required')
    sl_w1g1_check(plan,source,profile,namespace,revision,metadata)
    sl_w1g1_locations(plan,slots)
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    lapply(slots,function(slot)sl_w1g2_core_local(plan,p,source,profile,slot))
}
sl_w1g2_check <- function(receipts,plan,source,profile,namespace,revision,metadata,slots) {
    sl_w1b_need(identical(receipts,sl_w1g2_execute(plan,source,profile,namespace,revision,metadata,slots)),
                'FULL_TASK_REPLAY','selected-unit receipts differ from separately supplied complete-plan replay')
    invisible(TRUE)
}
