# W1F4: model-scoped uncertainty admission into a separate local snapshot.
# Reconstruct all evidence from source/roster/receipts; never accept caller MCSE.
# Point rows are retained unchanged. Neither snapshot authorizes dispatch.
sl_w1f4_snapshot <- function(plan,source,profile,namespace,revision,metadata,selectors,receipts,
                             procedure='fixed_iid_paired_coverage_v1') {
    need <- sl_w1b_need
    z <- sl_w1f3_mcse(plan,source,profile,namespace,revision,metadata,selectors,receipts,procedure)
    c0 <- z$moments$contracts
    parent <- c0$snapshot
    k <- c0$procedure
    need(identical(z$schema,'SimLang-W1F3-numerical-mcse-v0.1')&&
         identical(parent$schema,'SimLang-W1E4-snapshot-v0.1')&&
         identical(k,sl_w1f1_procedure(procedure))&&
         identical(z$uncertainty_authorized,FALSE)&&identical(z$dispatch_authorized,FALSE)&&
         identical(parent$snapshot_id,sl_w1e4_hash(parent$identity))&&
         identical(names(parent$rows),names(z$groups)),
         'UNCERTAINTY_SNAPSHOT_SCOPE','reconstructed bounded preview and point snapshot required')
    rows <- parent$rows
    requested <- 0L; admitted <- 0L
    for(sid in names(rows)) {
        pending <- names(Filter(function(x)identical(x$operation,'mcse'),rows[[sid]]))
        need(identical(as.character(pending),as.character(names(z$groups[[sid]]))),
             'UNCERTAINTY_REQUESTS','exact declared uncertainty evaluations required')
        for(n in pending) {
            u <- z$groups[[sid]][[n]]; c1 <- u$contract
            r <- rows[[sid]][[n]]
            ix <- which(vapply(parent$rows[[sid]],function(x)identical(x$key,c1$point_evaluation),logical(1)))
            need(length(ix)==1L,'UNCERTAINTY_POINT','unique associated point evaluation required')
            p <- parent$rows[[sid]][[ix]]
            paired <- parent$performance$results[[sid]][[ix]]
            m <- z$moments$groups[[sid]][[n]]
            need(identical(r$status,'UncertaintyPending')&&is.null(r$value)&&is.null(r$denominator)&&
                 identical(r$key,c1$evaluation)&&identical(r$dependencies,list(p$key))&&
                 identical(p$operation,'paired_difference')&&identical(p$target,r$target)&&
                 identical(c1$target,r$target)&&identical(c1$cohort,paired$contract$cohort)&&
                 identical(c1$ordered_operands,paired$contract$dependencies)&&
                 identical(c1$ports,paired$contract$ports)&&identical(c1$roles,paired$contract$roles)&&
                 identical(c1$snapshot_id,parent$snapshot_id)&&
                 identical(c1$contribution_sha256,sl_w1e4_hash(paired$contributions))&&
                 identical(c1$point_status,p$status)&&identical(c1$point,p$value)&&
                 identical(c1$declared,r$declared)&&identical(c1$registered,r$registered)&&
                 identical(c1$paired_available,p$available)&&identical(c1,m$contract)&&
                 identical(c1$applicability,'ApplicableUnderRegisteredModelAssumption'),
                 'UNCERTAINTY_ALIGNMENT','evaluation, target, cohort and provenance must agree')
            ok <- identical(u$status,'NumericalMCSEAvailable')
            if(ok) {
                q <- u$numerical
                need(identical(p$status,'Available')&&isTRUE(c1$moments_ready)&&
                     identical(c1$denominator,p$denominator)&&identical(p$denominator,p$declared)&&
                     identical(c1$paired_available,p$declared)&&p$declared>=k$minimum_replications&&
                     identical(q$n,p$declared)&&identical(q$difference_mean,p$value)&&
                     identical(u$moments_sha256,sl_w1e4_hash(m$moments))&&
                     identical(q$joint_counts,m$moments$joint_counts)&&
                     identical(u$mcse,q$mcse)&&is.double(q$mcse)&&length(q$mcse)==1L&&
                     is.finite(q$mcse)&&q$mcse>=0&&
                     identical(q$observed_zero_variation,q$mcse==0)&&
                     identical(q$population_zero_variance_established,FALSE),
                     'UNCERTAINTY_ADMISSION','complete applicable paired moments and finite numerical MCSE required')
                admitted <- admitted+1L
            } else {
                need(u$status %in% c('Withheld','InsufficientReplications')&&
                     identical(u$status,c1$status)&&!isTRUE(c1$moments_ready)&&
                     is.null(u$mcse)&&is.null(u$numerical)&&is.null(u$moments_sha256)&&
                     is.null(c1$denominator)&&is.null(m$moments),
                     'UNCERTAINTY_WITHHOLD','unavailable uncertainty must carry no numerical estimate')
            }
            requested <- requested+1L
            # Preserve explicit NULL fields; do not impute or modify parent rows.
            r[c('available','denominator','status','value','reason')] <-
                list(c1$paired_available,if(ok)c1$denominator else NULL,
                     if(ok)'Available'else u$status,if(ok)u$mcse else NULL,u$reason)
            r$uncertainty <- list(admitted=ok,procedure=k,applicability=c1$applicability,
                point_evaluation=p$key,point_status=p$status,point_value=p$value,
                ordered_operands=c1$ordered_operands,ports=c1$ports,roles=c1$roles,
                target=c1$target,cohort=c1$cohort,point_snapshot_id=parent$snapshot_id,
                contribution_sha256=c1$contribution_sha256,moments_sha256=u$moments_sha256,
                numerical_sha256=if(ok)sl_w1e4_hash(u$numerical)else NULL,
                observed_zero_variation=u$observed_zero_variation,
                population_zero_variance_established=FALSE,
                scope='model_based_represented_paired_coverage_mcse_not_confidence_bound')
            rows[[sid]][[n]] <- r
        }
    }
    scope <- 'bounded_registered_point_and_model_based_paired_coverage_uncertainty'
    status <- if(!identical(parent$status,'PointPerformanceAvailable')||admitted!=requested)
        'PerformanceIncomplete' else if(requested==0L)'PointPerformanceAvailableNoUncertaintyRequested'else'PerformanceAvailable'
    identity <- list(schema='SimLang-W1F4-integrated-snapshot-v0.1',
        point_snapshot_id=parent$snapshot_id,point_identity=parent$identity,
        numerical_preview_sha256=sl_w1e4_hash(z),rows_sha256=sl_w1e4_hash(rows),
        procedure=k,scope=scope)
    list(schema=identity$schema,snapshot_id=sl_w1e4_hash(identity),identity=identity,
         identity_encoding='local_R_serialization_v3_not_portable',status=status,
         point_status=parent$status,uncertainty_requested=requested,uncertainty_admitted=admitted,
         rows=rows,numerical_preview=z,scope=scope,
         uncertainty_authorized=admitted>0L,dispatch_authorized=FALSE)
}
sl_w1f4_check <- function(candidate,plan,source,profile,namespace,revision,metadata,selectors,receipts,
                          procedure='fixed_iid_paired_coverage_v1') {
    sl_w1b_need(identical(candidate,sl_w1f4_snapshot(plan,source,profile,namespace,revision,metadata,selectors,receipts,procedure)),
                'INTEGRATED_UNCERTAINTY_REPLAY','integrated snapshot differs from separately supplied evidence reconstruction')
    invisible(TRUE)
}
