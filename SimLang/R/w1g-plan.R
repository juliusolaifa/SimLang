# W1G1: compact full-cohort planning for the fixed W1 Normal profile.
# Prospective allocation only. Never reuse the probe registry's slots.
# No state realization, sampling, admission, checkpoint or dispatch.
sl_w1g1_plan <- function(source,profile,namespace,revision,metadata,profile_kind='estimation') {
    need <- sl_w1b_need
    need(profile_kind %in% c('estimation','hypothesis'),'FULL_PLAN_PROFILE','explicit profile required')
    testing <- identical(profile_kind,'hypothesis')
    p <- if(testing)sl_w2b1_contracts(source,profile,namespace,revision,metadata)else
        sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    sem <- p$static$semantic; r <- sem$replication
    ids <- vapply(sem$scenarios,function(s)s$id,character(1),USE.NAMES=FALSE)
    B <- r$replicates; n <- length(ids)*as.double(B)
    need(identical(r$policy,'fixed')&&identical(r$scope,'per_scenario')&&
         is.integer(B)&&length(B)==1L&&B>=1L&&length(ids)>=1L&&length(ids)<=24L&&
         !anyDuplicated(ids)&&n<=12000,
         'FULL_PLAN_SCOPE','fixed per-scenario profile; up to 24 scenarios and 12000 units')
    need(all(vapply(sem$evaluations,function(e)e$operation %in%
         (if(testing)c('rejection_rate','size','power','paired_difference')else c('rmse','coverage','paired_difference','mcse')),logical(1))),
         'FULL_PLAN_EVALUATION','W1 evaluation profile required')
    # Existing qualified law/count validation, once per scenario. No draws.
    probe <- sl_w1d4_plan(source,profile,namespace,revision,metadata,
                           lapply(ids,function(s)sl_5e_selector(s,1L)),profile_kind)
    need(identical(names(probe$laws),ids)&&identical(probe$study,p$study)&&
         identical(probe$source_sha256,p$source_sha256),
         'FULL_PLAN_LAW','source-aligned scenario generator templates required')
    blocks <- lapply(seq_along(ids),function(i) {
        sid <- ids[[i]]; q <- probe$tasks[[i]]$request; law <- probe$laws[[sid]]
        need(identical(probe$tasks[[i]]$selector,sl_5e_selector(sid,1L))&&
             identical(q$address$scenario,sid)&&identical(q$address$replicate,1L)&&
             identical(q$address$role,'data')&&identical(q$contract,law$law$contract)&&
             identical(q$budget,as.integer(law$count*law$law$steps_per_sample)),
             'FULL_PLAN_TEMPLATE','aligned data request template required')
        list(scenario=sid,first_slot=as.integer((i-1)*B),
             last_slot=as.integer(i*B-1),replications=B,law=law,request_template=q)
    })
    names(blocks) <- ids
    total <- as.integer(n); config <- sl_5a_config(namespace,r$seed,total)
    methods <- unname(lapply(sem$structure$methods,function(m)m$key))
    evaluations <- unname(lapply(unlist(sem$structure$evaluation_order,use.names=FALSE),
                                  function(x)sem$evaluations[[x]]$key))
    identity <- list(schema=if(testing)'SimLang-W2B3-full-plan-v0.1'else'SimLang-W1G1-full-plan-v0.1',study=p$study,
        source_sha256=p$source_sha256,metadata_sha256=sl_w1e4_hash(metadata),
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        namespace=namespace,revision=revision,replication=r,scenario_order=ids,
        declared_units=total,config=config,blocks=blocks,methods=methods,evaluations=evaluations,
        allocation='canonical_scenario_then_replication_zero_based_full_stream_slots_r1',
        slot_scope='immutable_complete_plan_not_subset_or_attempt_order')
    list(schema=identity$schema,plan_id=sl_w1e4_hash(identity),identity=identity,
         identity_encoding='local_R_serialization_v3_not_portable',
         status='ProspectiveCompleteRoster',registered_state_realized=FALSE,
         scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w1g1_check <- function(plan,source,profile,namespace,revision,metadata) {
    sl_w1b_need(identical(plan,sl_w1g1_plan(source,profile,namespace,revision,metadata)),
                'FULL_PLAN_REPLAY','full plan differs from independent source reconstruction')
    invisible(TRUE)
}
# Arithmetic projection of locally validated plan. Not an evidence admission API.
sl_w1g1_locations <- function(plan,slots) {
    need <- sl_w1b_need
    h <- plan$identity; B <- h$replication$replicates
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>0L&&
         !anyNA(slots)&&all(slots>=0L&slots<h$declared_units),
         'FULL_PLAN_SLOT','zero-based integer slots within the complete plan required')
    list(scenario_index=as.integer(slots %/% B+1L),replication=as.integer(slots %% B+1L))
}
sl_w1g1_task_local <- function(plan,slot) {
    sl_w1b_need(length(slot)==1L,'FULL_PLAN_SLOT','one slot required')
    l <- sl_w1g1_locations(plan,slot); h <- plan$identity
    b <- h$blocks[[l$scenario_index]]; a <- b$request_template$address
    a$replicate <- l$replication
    selector <- sl_5e_selector(b$scenario,l$replication)
    q <- sl_5a_request(a,b$request_template$contract,b$request_template$budget)
    list(plan_id=plan$plan_id,selector=selector,
         prospective_record=sl_5a_record(q,slot),methods=h$methods,
         state_realized=FALSE,dispatch_authorized=FALSE)
}
# Externally supplied plan is replayed once for the whole batch. Caller order
# cannot change allocation. No new scientific unit or stream is allocated.
sl_w1g1_select <- function(plan,source,profile,namespace,revision,metadata,slots) {
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&
                length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
                'FULL_PLAN_BATCH','one to 24 distinct integer slots required')
    sl_w1g1_check(plan,source,profile,namespace,revision,metadata)
    sl_w1g1_locations(plan,slots)
    lapply(slots,function(s)sl_w1g1_task_local(plan,s))
}
