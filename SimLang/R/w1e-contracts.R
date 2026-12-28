# W1E1: source-bound performance contracts and roster accounting only.
# No caller-supplied denominator, contribution, receipt admission or reduction.
sl_w1e1_contracts <- function(plan,source,profile,namespace,revision,metadata,selectors) {
    need <- sl_w1b_need
    sl_w1d4_plan_check(plan,source,profile,namespace,revision,metadata,selectors)
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    sem <- p$static$semantic; reg <- p$static$ir$rho
    order <- unlist(sem$structure$evaluation_order,use.names=FALSE)
    declared <- sem$replication$replicates
    contracts <- list(); cohorts <- list()
    for(sc in p$scenarios) {
        sid <- sc$id
        units <- Filter(function(s)identical(s$scenario,sid),plan$selectors)
        cohort <- list(study=p$study,source_sha256=p$source_sha256,scenario=sid,
            population='eligible',eligibility='all_declared_outer_units_in_scenario',
            declared=declared,registered=length(units),unregistered=declared-length(units),
            registered_units=units,roster_complete=length(units)==declared,
            evidence_status='not_assessed',denominator=NULL)
        cohorts[[sid]] <- cohort
        contracts[[sid]] <- sl_w1e1_evaluations_local(p,sc,cohort)
    }
    list(schema='SimLang-W1E1-performance-contracts-v0.1',study=p$study,source_sha256=p$source_sha256,
        roster=plan$selectors,cohorts=cohorts,contracts=contracts,aggregation_authorized=FALSE,uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w1e1_check <- function(candidate,plan,source,profile,namespace,revision,metadata,selectors) {
    sl_w1b_need(identical(candidate,sl_w1e1_contracts(plan,source,profile,namespace,revision,metadata,selectors)),
        'PERFORMANCE_CONTRACT_REPLAY','performance contract differs from reconstruction')
    invisible(TRUE)
}

# Internal: source-validated procedure/scenario and locally constructed cohort.
sl_w1e1_evaluations_local <- function(p,sc,cohort) {
    need <- sl_w1b_need
    sem <- p$static$semantic; reg <- p$static$ir$rho
    order <- unlist(sem$structure$evaluation_order,use.names=FALSE)
    evs <- list()
    for(n in order) {
        ev <- sem$evaluations[[n]]; op <- ev$operation
        dep <- unlist(ev$dependencies,use.names=FALSE)
        need(op %in% c('rmse','coverage','paired_difference','mcse'),'PERFORMANCE_SCOPE','unsupported evaluation in W1E1 profile')
        ports <- list(); roles <- list(); identity <- NULL
        if(op %in% c('rmse','coverage')) {
            port <- sl_i3_canonical(ev$operands[[1L]])
            found <- list()
            for(m in sc$roles) for(a in m) if(identical(a$qualifiers$port,port)) found[[length(found)+1L]] <- a
            need(length(found)==1L,'PERFORMANCE_PORT','unique declared producer required')
            a <- found[[1L]]; sl_d_role_check(reg,a)
            need(identical(a$role,if(op=='rmse')'Estimate'else'ConfidenceSet'),'PERFORMANCE_ROLE','incompatible scientific role')
            ports <- list(port); roles <- found; identity <- a$identity
        } else {
            ds <- lapply(dep,function(k)evs[[k]])
            need(all(vapply(ds,function(x)!is.null(x),logical(1))),'PERFORMANCE_DEPENDENCY','unresolved evaluation dependency')
            if(op=='paired_difference') {
                need(length(ds)==2L&&all(vapply(ds,function(x)x$operation=='coverage',logical(1))),'PERFORMANCE_PAIR','coverage pair required')
                need(identical(ds[[1L]]$identity,ds[[2L]]$identity)&&identical(ds[[1L]]$cohort,ds[[2L]]$cohort),'PERFORMANCE_PAIR','paired target and cohort must agree')
                ports <- c(ds[[1L]]$ports,ds[[2L]]$ports); roles <- c(ds[[1L]]$roles,ds[[2L]]$roles); identity <- ds[[1L]]$identity
            } else {
                need(length(ds)==1L&&ds[[1L]]$operation=='paired_difference','PERFORMANCE_MCSE','paired difference required')
                ports <- ds[[1L]]$ports; roles <- ds[[1L]]$roles; identity <- ds[[1L]]$identity
            }
        }
        evs[[n]] <- list(key=ev$key,operation=op,dependencies=ev$operands[if(length(dep))seq_along(dep)else integer()],
            ports=ports,roles=roles,identity=identity,cohort=cohort,result_type=ev$result_type,
            contribution=switch(op,rmse='squared_error',coverage='coverage_indicator',paired_difference='paired_indicator_difference',mcse='pending_uncertainty_contract'),
            transform=switch(op,rmse='sqrt',coverage='identity',paired_difference='identity',mcse='pending'),
            denominator_policy='complete_declared_eligible_cohort',missing_operands='withhold_point_estimate',
            pairing=if(op %in% c('paired_difference','mcse'))'same_scientific_unit'else NULL,
            status=if(op=='mcse')'UncertaintyPending'else'ContractCandidate',value=NULL)
    }
    evs
}
