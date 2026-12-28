# W1F1: model-scoped paired Monte Carlo uncertainty contracts, no numerical MCSE.
# Book I ch6/8 and Book II ch11: applicability is distinct from point admission.
sl_w1f1_procedure <- function(id='fixed_iid_paired_coverage_v1') {
    sl_w1b_need(identical(id,'fixed_iid_paired_coverage_v1'),'MCSE_PROCEDURE','registered paired coverage procedure required; no fallback')
    list(id=id,replication='fixed_iid_outer_units_conditional_on_scenario_model',
         independence='model_assumption_not_proved_by_pseudorandom_streams',
         within_unit_dependence='retain_joint_paired_contributions',
         population='complete_declared_eligible_cohort',
         reference='exact_fixed_represented_source_factor',
         moment_assumption='bounded_binary_indicator_difference_finite_second_moment',
         contribution='left_minus_right',sample_covariance_denominator='B-1',
         mean_variance_denominator='B',minimum_replications=2L,
         zero_variation='observed_zero_not_population_zero',
         guarantee='model_based_empirical_mcse_not_certified_exact_or_confidence_bound',
         ideal_law_exactness=FALSE,fallback=FALSE)
}
sl_w1f1_contracts <- function(plan,source,profile,namespace,revision,metadata,selectors,receipts,
                              procedure='fixed_iid_paired_coverage_v1') {
    need <- sl_w1b_need
    k <- sl_w1f1_procedure(procedure)
    # Never accept an externally supplied snapshot, point estimate or count.
    z <- sl_w1e4_snapshot(plan,source,profile,namespace,revision,metadata,selectors,receipts)
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    sem <- p$static$semantic; ir <- p$static$ir
    g <- sl_reg_get(ir$rho,ir$B$G[[1L]],'generator')$payload
    r <- sl_reg_get(ir$rho,ir$B$R[[1L]],'replication')$payload
    # W1B recognizes only one unconditioned observed Normal draw and fixed counts.
    # W1D4 verifies exact plan/source alignment and represented sampler custody.
    # The iid outer model is an explicit scoped assumption, not an RNG proof.
    need(identical(r$policy,'fixed')&&identical(r$scope,'per_scenario')&&
         identical(r$replicates,sem$replication$replicates)&&
         identical(r$seed,sem$replication$seed)&&
         identical(g$observation,sem$structure$observed)&&
         all(vapply(sem$scenarios,function(sc)identical(sc$draw$law$type$law,'Normal'),logical(1)))&&
         identical(p$study,z$identity$study)&&identical(p$source_sha256,z$identity$source_sha256),
         'MCSE_APPLICABILITY','bounded fixed Normal observation profile required')
    need(all(vapply(plan$laws,function(l)identical(l$law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&
         identical(l$law$law$outcome$type$law,'Normal'),logical(1))),
         'MCSE_APPLICABILITY','registered represented Normal sampler required')
    groups <- list()
    for(sid in names(z$performance$results)) {
        res <- z$performance$results[[sid]]; evs <- z$performance$contracts$contracts[[sid]]
        co <- z$performance$contracts$cohorts[[sid]]
        need(identical(co$population,'eligible')&&identical(co$declared,r$replicates),
             'MCSE_POPULATION','declared eligible population required')
        resolve <- function(key) {
            ix <- which(vapply(evs,function(e)identical(e$key,key),logical(1)))
            need(length(ix)==1L,'MCSE_DEPENDENCY','unique source evaluation required')
            res[[ix]]
        }
        group <- list()
        for(n in names(evs)) {
            u <- evs[[n]]
            if(!identical(u$operation,'mcse'))next
            need(length(u$dependencies)==1L&&identical(res[[n]]$status,'UncertaintyPending')&&
                 is.null(res[[n]]$value)&&identical(u$cohort,co),'MCSE_REQUEST','pending source-bound uncertainty request required')
            pair <- resolve(u$dependencies[[1L]])
            e <- pair$contract
            need(identical(e$operation,'paired_difference')&&length(e$dependencies)==2L&&
                 identical(e$identity,u$identity)&&identical(e$cohort,co)&&
                 identical(e$ports,u$ports)&&identical(e$roles,u$roles),
                 'MCSE_ALIGNMENT','paired evaluation, target, ports and cohort must agree')
            left <- resolve(e$dependencies[[1L]]); right <- resolve(e$dependencies[[2L]])
            # The pair is already independently reconstructed from source and receipts.
            need(identical(left$contract$operation,'coverage')&&identical(right$contract$operation,'coverage')&&
                 identical(left$contract$cohort,co)&&identical(right$contract$cohort,co)&&
                 identical(lapply(pair$contributions,function(x)x$selector),co$registered_units),
                 'MCSE_PAIR','aligned common eligible coverage pair required')
            complete <- isTRUE(co$roster_complete)&&identical(pair$status,'Available')&&
                        identical(pair$denominator,co$declared)&&pair$available==co$declared
            ready <- complete&&co$declared>=k$minimum_replications
            status <- if(!complete)'Withheld'else if(!ready)'InsufficientReplications'else'ReadyForMoments'
            reason <- if(!complete)pair$reason else if(!ready)'sample_covariance_requires_at_least_two_units'else NULL
            # Retain the ordered contributions by identity, not a new arbitrary vector.
            group[[n]] <- list(evaluation=u$key,point_evaluation=e$key,ordered_operands=e$dependencies,
                ports=u$ports,roles=u$roles,target=u$identity,cohort=co,
                snapshot_id=z$snapshot_id,contribution_sha256=sl_w1e4_hash(pair$contributions),
                point_status=pair$status,point=pair$value,declared=co$declared,registered=co$registered,
                paired_available=pair$available,denominator=if(ready)co$declared else NULL,
                applicability='ApplicableUnderRegisteredModelAssumption',status=status,reason=reason,
                moments_ready=ready,mcse=NULL,uncertainty_admitted=FALSE)
        }
        groups[[sid]] <- group
    }
    list(schema='SimLang-W1F1-uncertainty-contracts-v0.1',procedure=k,
         snapshot=z,replication=r,groups=groups,scope='bounded_paired_coverage_uncertainty_contracts',
         numerical_mcse_realized=FALSE,uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w1f1_check <- function(candidate,plan,source,profile,namespace,revision,metadata,selectors,receipts,
                          procedure='fixed_iid_paired_coverage_v1') {
    sl_w1b_need(identical(candidate,sl_w1f1_contracts(plan,source,profile,namespace,revision,metadata,selectors,receipts,procedure)),
                'MCSE_CONTRACT_REPLAY','uncertainty contract differs from separately supplied evidence reconstruction')
    invisible(TRUE)
}
