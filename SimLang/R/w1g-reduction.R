# W1G4: full-plan compact evidence reduction, trusted local single-writer scope.
# No caller-supplied contributions, denominators, cached results or external receipts.
# No implicit execution or scientific replay on restore. No authentication claim.
# A complete fixed paired cohort of at most 12000 units has exact integer-valued
# binary64 products below 2^53, including B^2*(B-1). Division/sqrt are represented.
sl_w1g4_joint <- function(a,b) sl_c4_full_binary_joint(a,b)
# Reconstruct source-bound port/role inventory once per scenario, including the
# fixed represented reference. Only structurally validated local evidence enters.
sl_w1g4_ports_local <- function(p,i) {
    need <- sl_w1b_need
    sc <- p$scenarios[[i]]; sem <- p$static$semantic$scenarios[[i]]
    reg <- p$static$ir$rho; id <- p$static$scenarios[[i]]$target
    need(identical(sc$id,sem$id)&&identical(sc$id,p$static$scenarios[[i]]$id),
         'FULL_REDUCTION_SCENARIO','scenario alignment required')
    tc <- sl_d_instance_check(reg,id); factor <- names(tc$context_schema)
    need(length(factor)==1L,'FULL_REDUCTION_REFERENCE','single source factor required')
    v <- sem$design[[factor]]
    need(identical(id$context[[factor]],sl_i3_canonical(list(kind='decimal',exact=v$exact))),
         'FULL_REDUCTION_REFERENCE','exact target context required')
    o <- sl_a4_realize(tc$carrier,list(v$literal),'literal','source_factor')
    truth <- if(identical(o$status,'Available')&&length(o$payload$items)==1L&&
                 identical(o$payload$items[[1L]]$relation,'exact'))o$payload$items[[1L]]$bits else NULL
    ports <- list()
    for(m in names(sc$roles))for(n in names(sc$roles[[m]])) {
        r <- sc$roles[[m]][[n]];sl_d_role_check(reg,r)
        need(identical(r$identity,id)&&r$role %in% c('Estimate','ConfidenceSet'),
             'FULL_REDUCTION_ROLE','source-aligned scalar estimate or interval required')
        ports[[length(ports)+1L]] <- list(method=m,output=n,port=r$qualifiers$port,
            role=r$role,role_sha256=sl_w1e4_hash(r))
    }
    list(truth_bits=truth,ports=ports)
}
sl_w1g4_values_local <- function(template,records) {
    need <- sl_w1b_need
    P <- length(template$ports); B <- length(records)
    values <- matrix(NA_real_,B,P)
    for(i in seq_len(B)) {
        x <- records[[i]]
        if(is.null(x)||identical(x$status,'GeneratorUnavailable'))next
        need(identical(x$truth_bits,template$truth_bits)&&length(x$rows)==P,
             'FULL_REDUCTION_INVENTORY','exact source truth and output inventory required')
        for(j in seq_len(P)) {
            a <- x$rows[[j]];t <- template$ports[[j]]
            need(identical(a[c('method','output','port','role','role_sha256')],t),
                 'FULL_REDUCTION_PORT','compact output identity differs from source')
            if(!identical(a$status,'RegisteredAdmitted'))next
            need(!is.null(template$truth_bits),'FULL_REDUCTION_REFERENCE','admitted output requires exact reference')
            if(identical(t$role,'Estimate')) {
                e <- sl_a4_unhex(a$estimate_bits)-sl_a4_unhex(template$truth_bits)
                if(is.finite(e))values[i,j] <- e
            } else values[i,j] <- as.double(a$membership)
        }
    }
    values
}
# Only locally constructed contracts and a canonical scenario matrix reach this
# reducer. NA is absent contribution, not a false binary membership.
sl_w1g4_reduce_local <- function(evs,ports,values,procedure) {
    need <- sl_w1b_need
    B <- nrow(values);res <- list();operands <- list()
    for(n in names(evs)) {
        e <- evs[[n]];op <- e$operation
        resolve <- function(key) {
            ix <- which(vapply(evs,function(x)identical(x$key,key),logical(1)))
            need(length(ix)==1L&&names(evs)[ix] %in% names(res),'FULL_REDUCTION_DEPENDENCY','unique resolved source evaluation required')
            names(evs)[ix]
        }
        v <- NULL; joint <- NULL; uncertainty <- NULL
        available <- 0L;status <- 'Withheld';value <- NULL;den <- NULL
        reason <- 'incomplete_admitted_operands'
        if(op %in% c('rmse','coverage')) {
            ix <- which(vapply(ports,function(x)identical(x$port,e$ports[[1L]]),logical(1)))
            need(length(ix)==1L,'FULL_REDUCTION_PORT','unique source port required')
            v <- values[,ix];available <- sum(!is.na(v))
            if(op=='coverage')need(all(v[!is.na(v)] %in% 0:1),'FULL_REDUCTION_BINARY','binary coverage contribution required')
            if(available==B) {
                z <- if(op=='rmse')sl_6b_reduce(v,list(metric='rmse',contribution='squared_error',transform='sqrt'))else
                    list(status='Available',value=mean(v),reason=NULL)
                status <- z$status;value <- z$value;reason <- z$reason
                if(status=='Available')den <- B
            }
            operands[n] <- list(v)
        } else if(op=='paired_difference') {
            dep <- vapply(e$dependencies,resolve,character(1))
            a <- operands[[dep[1L]]];b <- operands[[dep[2L]]]
            available <- sum(!is.na(a)&!is.na(b));reason <- 'incomplete_paired_operands'
            if(available==B) {
                joint <- sl_w1g4_joint(a,b)
                value <- joint$difference;status <- 'Available';den <- B;reason <- NULL
            }
        } else {
            need(identical(op,'mcse'),'FULL_REDUCTION_EVALUATION','unsupported reduction')
            dep <- resolve(e$dependencies[[1L]]);pair <- res[[dep]]
            available <- pair$available;reason <- pair$reason
            if(identical(pair$status,'Available')) {
                if(B<procedure$minimum_replications) {
                    status <- 'InsufficientReplications';reason <- 'sample_covariance_requires_at_least_two_units'
                } else {
                    need(!is.null(pair$joint)&&identical(pair$joint$n,B),'FULL_REDUCTION_MCSE','complete paired moments required')
                    value <- pair$joint$mcse;status <- 'Available';den <- B;reason <- NULL
                }
            }
            uncertainty <- list(admitted=status=='Available',procedure=procedure,
                applicability='ApplicableUnderRegisteredModelAssumption',
                point_evaluation=pair$contract$key,point_value=pair$value,ordered_operands=pair$contract$dependencies,
                moments_sha256=if(is.null(pair$joint))NULL else sl_w1e4_hash(pair$joint),
                observed_zero_variation=if(status=='Available')pair$joint$observed_zero_variation else NULL,
                population_zero_variance_established=FALSE)
        }
        res[[n]] <- list(contract=e,available=available,denominator=den,status=status,value=value,
                         reason=reason,joint=joint,uncertainty=uncertainty)
    }
    res
}
sl_w1g4_snapshot <- function(path,plan,source,profile,namespace,revision,metadata,
                             procedure='fixed_iid_paired_coverage_v1') {
    k <- sl_w1f1_procedure(procedure)
    s <- sl_w1g3_restore(path,plan,source,profile,namespace,revision,metadata)
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    sl_w1g4_snapshot_local(s,plan,p,k)
}
# C6.4: same reducer over a locally reconstructed state, so the report and
# operational dispositions use the identical retained event prefix.
sl_w1g4_snapshot_local <- function(s,plan,p,k,values_local=sl_w1g4_values_local,
                                  ledger_plan_id=plan$plan_id,evidence_scope='trusted_local_fixed_normal_complete_cohort_reduction') {
    need <- sl_w1b_need
    h <- plan$identity; sem <- p$static$semantic; B <- h$replication$replicates
    need(identical(s$header$plan_id,ledger_plan_id)&&identical(p$study,h$study)&&identical(p$source_sha256,h$source_sha256)&&
         identical(sem$replication,h$replication)&&identical(h$replication$policy,'fixed')&&
         identical(h$replication$scope,'per_scenario')&&
         all(vapply(h$blocks,function(b)identical(b$law$law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&
             identical(b$law$law$law$outcome$type$law,'Normal'),logical(1))),
         'FULL_REDUCTION_MODEL','fixed unconditioned represented Normal profile required')
    rows <- list(); inventory <- list()
    for(i in seq_along(h$scenario_order)) {
        sid <- h$scenario_order[[i]];b <- h$blocks[[i]]
        ix <- seq.int(b$first_slot,b$last_slot)+1L
        rr <- s$terminal[ix];present <- !vapply(rr,is.null,logical(1))
        need(identical(p$scenarios[[i]]$id,sid)&&all(present==(s$status[ix]=='Recorded')),
             'FULL_REDUCTION_COHORT','complete prospective roster and terminal evidence alignment required')
        co <- list(study=p$study,source_sha256=p$source_sha256,scenario=sid,
            population='eligible',eligibility='all_declared_outer_units_in_scenario',
            declared=B,registered=B,unregistered=0L,first_slot=b$first_slot,last_slot=b$last_slot,
            roster_complete=TRUE,recorded=sum(present),evidence_status='trusted_local_structural_replay',denominator=NULL)
        evs <- sl_w1e1_evaluations_local(p,p$scenarios[[i]],co)
        template <- sl_w1g4_ports_local(p,i)
        values <- values_local(template,rr)
        rows[[sid]] <- sl_w1g4_reduce_local(evs,template$ports,values,k)
        inventory[[sid]] <- vapply(rr,function(x)if(is.null(x))NA_character_ else sl_w1e4_hash(x),character(1))
    }
    nrecorded <- sum(s$status=='Recorded')
    flat <- unlist(rows,recursive=FALSE,use.names=FALSE)
    complete <- nrecorded==h$declared_units&&all(vapply(flat,function(r)identical(r$status,'Available'),logical(1)))
    identity <- list(schema='SimLang-W1G4-snapshot-v0.1',plan_id=ledger_plan_id,
        ordered_compact_evidence_sha256=sl_w1e4_hash(inventory),rows_sha256=sl_w1e4_hash(rows),procedure=k)
    list(schema=identity$schema,snapshot_id=sl_w1e4_hash(identity),identity=identity,
         identity_encoding='local_R_serialization_v3_not_portable',
         status=if(complete)'PerformanceAvailable'else'PerformanceIncomplete',
         declared=h$declared_units,recorded=nrecorded,attempts=sum(s$attempts),
         operational_tip=s$tip,rows=rows,ordered_compact_evidence=inventory,
         scope=evidence_scope,
         evidence_assurance='structural_restore_not_independent_scientific_replay',
         ideal_law_exactness=FALSE,dispatch_authorized=FALSE)
}
sl_w1g4_check <- function(candidate,path,plan,source,profile,namespace,revision,metadata,
                          procedure='fixed_iid_paired_coverage_v1') {
    sl_w1b_need(identical(candidate,sl_w1g4_snapshot(path,plan,source,profile,namespace,revision,metadata,procedure)),
                'FULL_REDUCTION_REPLAY','snapshot differs from independently restored compact evidence')
    invisible(TRUE)
}

# C7.6C3: convert validated W5 represented origin projections into the
# same complete-roster contribution matrix. The common reducer owns
# RMSE, coverage, missingness and denominators. No compact receipt is
# fabricated and no unavailable value is interpreted as zero.
sl_c7_origin_values_local <- function(template,records){
    need<-sl_w1b_need
    values<-matrix(NA_real_,length(records),length(template$ports))
    if(is.null(template$truth_bits))return(values)
    for(i in seq_along(records)){
        x<-records[[i]]
        if(is.null(x))next
        a<-x$origin[[1L]]
        if(a$observation$identity$status!='Available')next
        for(j in seq_along(template$ports)){
            t<-template$ports[[j]]
            y<-a$candidate$methods[[t$method]]$outputs[[t$output]]
            v<-a$projections[[t$method]][[t$output]]
            need(!is.null(y)&&!is.null(v)&&identical(y$port,t$port)&&
                identical(sl_w1e4_hash(y$role),t$role_sha256)&&identical(v$role,t$role),
                'FULL_REDUCTION_PORT','exact retained origin port required')
            if(v$status!='Available')next
            if(t$role=='Estimate'){
                e<-sl_a4_unhex(v$value$bits)-sl_a4_unhex(template$truth_bits)
                if(is.finite(e))values[i,j]<-e
            }else values[i,j]<-as.double(sl_w1d3_membership(v$value$lower_bits,v$value$upper_bits,template$truth_bits))
        }
    }
    values
}
