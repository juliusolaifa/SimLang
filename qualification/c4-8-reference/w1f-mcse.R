# W1F3: bounded paired-coverage numerical MCSE, conditional on registered model.
# Count arithmetic is exact within B<=24; division/sqrt are represented binary64.
# Kernel alone neither establishes scientific custody nor admits uncertainty.
sl_w1f3_binary_mcse <- function(counts) {
    m <- sl_w1f2_binary_moments(counts)
    B <- as.double(m$n)
    d <- as.double(m$joint_counts$n10)-as.double(m$joint_counts$n01)
    k <- as.double(m$joint_counts$n10)+as.double(m$joint_counts$n01)
    numerator <- B*k-d*d
    denominator <- B*B*(B-1)
    sl_w1b_need(numerator>=0&&denominator>0,'MCSE_VARIANCE','nonnegative exact count numerator and positive denominator required')
    v <- numerator/denominator
    s <- sqrt(v)
    sl_w1b_need(is.finite(v)&&is.finite(s)&&(numerator==0||s>0),'MCSE_NUMERICAL','finite represented MCSE required')
    list(n=m$n,joint_counts=m$joint_counts,difference_mean=d/B,
         variance_numerator=numerator,variance_denominator=denominator,
         estimated_mean_variance=v,mcse=s,observed_zero_variation=numerator==0,
         population_zero_variance_established=FALSE,
         representation='bounded_exact_count_numerator_denominator_binary64_division_sqrt',
         variance_convention='sample_variance_over_replication_count')
}
sl_w1f3_mcse <- function(plan,source,profile,namespace,revision,metadata,selectors,receipts,
                         procedure='fixed_iid_paired_coverage_v1') {
    need <- sl_w1b_need
    z <- sl_w1f2_moments(plan,source,profile,namespace,revision,metadata,selectors,receipts,procedure)
    groups <- list()
    for(sid in names(z$groups)) {
        group <- list()
        for(n in names(z$groups[[sid]])) {
            u <- z$groups[[sid]][[n]]
            c0 <- u$contract
            q <- NULL
            if(identical(u$status,'MomentsAvailable')) {
                need(isTRUE(c0$moments_ready)&&identical(c0$applicability,'ApplicableUnderRegisteredModelAssumption')&&
                     identical(c0$snapshot_id,z$contracts$snapshot$snapshot_id)&&
                     identical(c0$denominator,u$moments$n)&&
                     identical(u$moments,sl_w1f2_binary_moments(u$moments$joint_counts)),
                     'MCSE_ALIGNMENT','reconstructed ready moments and complete cohort required')
                q <- sl_w1f3_binary_mcse(u$moments$joint_counts)
                need(identical(q$difference_mean,c0$point),'MCSE_POINT','paired point and uncertainty contributions must agree')
            } else {
                need(u$status %in% c('Withheld','InsufficientReplications')&&is.null(u$moments)&&
                     !isTRUE(c0$moments_ready),'MCSE_STATUS','unavailable moments must remain withheld')
            }
            group[[n]] <- list(contract=c0,status=if(is.null(q))u$status else'NumericalMCSEAvailable',
                reason=if(is.null(q))c0$reason else NULL,
                moments_sha256=if(is.null(q))NULL else sl_w1e4_hash(u$moments),
                numerical=q,mcse=if(is.null(q))NULL else q$mcse,
                observed_zero_variation=if(is.null(q))NULL else q$observed_zero_variation,
                population_zero_variance_established=FALSE,
                uncertainty_admitted=FALSE)
        }
        groups[[sid]] <- group
    }
    list(schema='SimLang-W1F3-numerical-mcse-v0.1',moments=z,groups=groups,
         scope='bounded_model_based_paired_coverage_numerical_preview',
         numerical_mcse_realized=any(vapply(unlist(groups,recursive=FALSE,use.names=FALSE),
             function(x)identical(x$status,'NumericalMCSEAvailable'),logical(1))),
         uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w1f3_check <- function(candidate,plan,source,profile,namespace,revision,metadata,selectors,receipts,
                           procedure='fixed_iid_paired_coverage_v1') {
    sl_w1b_need(identical(candidate,sl_w1f3_mcse(plan,source,profile,namespace,revision,metadata,selectors,receipts,procedure)),
                'MCSE_REPLAY','numerical MCSE differs from separately supplied evidence reconstruction')
    invisible(TRUE)
}
