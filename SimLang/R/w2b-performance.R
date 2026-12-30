# W2B3: bounded in-call registered represented hypothesis testing.
# Reuse full-plan projection and fixed-consumption sampling. No durable ledger,
# external receipt admission, general dispatch or ideal-law calibration.
sl_w2b3_plan <- function(source,profile,namespace,revision,metadata)
    sl_w1g1_plan(source,profile,namespace,revision,metadata,'hypothesis')
sl_w2b3_finish_local <- function(p,source,profile,selector,task,l,sample) {
    need <- sl_w1b_need
    sc <- p$scenarios[[selector$scenario]]
    unit <- list(study=p$study,scenario=selector$scenario,replicate=selector$replicate)
    need(!is.null(sc)&&identical(sc$id,selector$scenario),'TEST_SCENARIO','source scenario required')
    truth <- sc$hypothesis_truth$value
    need(is.logical(truth)&&length(truth)==1L&&!is.na(truth),'TEST_TRUTH','Boolean source truth required')
    out <- list(schema='SimLang-W2B3-receipt-v0.1',unit=unit,source_sha256=p$source_sha256,
        task=task,sample=sample,source_mean_conversions=l$source_mean_conversions,
        hypothesis_truth=truth,methods=NULL,rows=NULL,status='GeneratorUnavailable',
        scope='registered_represented_observations',ideal_law_exactness=FALSE,
        aggregation_authorized=FALSE,dispatch_authorized=FALSE)
    if(sample$status!='Available')return(out)
    need(identical(sample$payload$shape,list(l$count))&&length(sample$payload$items)==l$count,
         'TEST_SAMPLE','sample extent mismatch')
    x <- vapply(sample$payload$items,function(a){
        z <- sl_a4_unhex(a$bits)
        need(identical(a$kind,'binary64')&&is.finite(z)&&identical(sl_a4_hex(z),a$bits),
             'TEST_SAMPLE','finite represented observation required')
        z
    },numeric(1),USE.NAMES=FALSE)
    m <- sl_w1d2_realize_validated(p,source,profile,selector$scenario,selector$replicate,x)
    need(identical(m$unit,unit)&&identical(m$observation$bits,
         as.list(vapply(sample$payload$items,function(a)a$bits,character(1),USE.NAMES=FALSE)))&&
         identical(names(m$methods),names(sc$roles)),'TEST_CUSTODY','aligned observation and method inventory required')
    rows <- list()
    for(n in names(sc$roles)) {
        rows[[n]] <- list()
        need(identical(names(m$methods[[n]]$outputs),names(sc$roles[[n]])),
             'TEST_PORT','exact output inventory required')
        for(k in names(sc$roles[[n]])) {
            a <- m$methods[[n]]$outputs[[k]];role <- sc$roles[[n]][[k]]
            sl_d_role_check(p$static$ir$rho,role)
            need(identical(a$unit,unit)&&identical(a$role,role)&&
                 identical(a$port,role$qualifiers$port)&&identical(role$identity,sc$target)&&
                 identical(role$role,'TestDecision'),'TEST_ADMISSION','aligned decision role required')
            value <- NULL;stat <- NULL;crit <- NULL
            status <- a$status
            need(status %in% c('Available','Unavailable','Diagnostic','Blocked'),'TEST_ADMISSION','known outcome disposition required')
            if(status=='Available') {
                r <- a$result
                need(identical(r$schema,'SimLang-W2B2-decision-preview-v0.1')&&
                     identical(r$status,'Available')&&!r$ideal_comparison_certified,
                     'TEST_ADMISSION','represented decision preview required')
                stat <- r$statistic_bits;crit <- r$critical_bits
                q <- sl_w2b2_compare_bits(stat,crit)
                need(identical(r$comparison,sl_i3_canonical(q))&&identical(r$decision,q$decision),
                     'TEST_ADMISSION','decision differs from retained operands')
                value <- q$decision;status <- sl_c3_admission_disposition('registered_decision',status,TRUE,TRUE)
            } else need(is.null(a$result$decision),'TEST_ADMISSION','failed result cannot carry a decision')
            rows[[n]][[k]] <- list(unit=unit,port=a$port,role=role,status=status,
                decision=value,statistic_bits=stat,critical_bits=crit,
                scope='represented_observation_procedure',
                custody='source_full_roster_sampler_reconstructed',ideal_law_exactness=FALSE)
        }
    }
    out$methods <- m;out$rows <- rows
    out$status <- if(all(vapply(rows,function(a)all(vapply(a,function(r)identical(r$status,'RegisteredAdmitted'),logical(1))),logical(1))))'RegisteredAdmitted'else'PartiallyWithheld'
    out
}
# Fixed source cohort. NA means no admitted decision, not FALSE.
# Pure reduction receives only locally constructed contracts and aligned slots.
sl_w2b3_reduce_local <- function(evs,values,ports,B,recorded) {
    need <- sl_w1b_need
    need(is.matrix(values)&&is.numeric(values)&&nrow(values)==B&&ncol(values)==length(ports)&&
         all(is.na(values)|values %in% 0:1)&&is.integer(B)&&B>=1L&&
         recorded>=0L&&recorded<=B,'TEST_REDUCTION','bounded aligned binary matrix required')
    result <- list();vectors <- list()
    for(n in names(evs)) {
        e <- evs[[n]]
        need(identical(e$declared_eligible,if(e$eligible)B else 0L),
             'TEST_ELIGIBILITY','exact source-declared eligible count required')
        v <- NULL;joint <- NULL;value <- NULL;den <- NULL;available <- 0L
        status <- 'EmptyEligibleCohort';reason <- 'no_eligible_units'
        if(e$eligible) {
            status <- 'Withheld';reason <- 'incomplete_admitted_operands'
            if(e$operation %in% c('rejection_rate','size','power')) {
                j <- which(vapply(ports,function(x)identical(x,e$ports[[1L]]),logical(1)))
                need(length(j)==1L,'TEST_REDUCTION_PORT','unique source decision port required')
                v <- values[,j];available <- sum(!is.na(v))
                z<-sl_c4_inferential_binary(v,B,as.integer(recorded),'rejection_rate')
                if(z$status=='Available'){value<-z$value;den<-z$denominator;status<-z$status;reason<-z$reason}
                vectors[[n]] <- v
            } else {
                need(identical(e$operation,'paired_difference')&&length(e$dependencies)==2L,
                     'TEST_REDUCTION_OPERATION','registered paired rejection difference required')
                ids <- vapply(e$dependencies,function(k){
                    j <- which(vapply(evs,function(x)identical(x$key,k),logical(1)))
                    need(length(j)==1L&&names(evs)[j] %in% names(vectors),
                         'TEST_REDUCTION_DEPENDENCY','prior aligned marginal required')
                    names(evs)[j]
                },character(1),USE.NAMES=FALSE)
                a <- vectors[[ids[1L]]];b <- vectors[[ids[2L]]]
                available <- sum(!is.na(a)&!is.na(b));reason <- 'incomplete_paired_operands'
                if(available==B) {
                    j <- sl_w1g4_joint(a,b);joint <- j$joint_counts
                    value <- j$difference;den <- B;status <- 'Available';reason <- NULL
                }
            }
        }
        result[[n]] <- list(contract=e,declared_eligible=e$declared_eligible,
            recorded_eligible=if(e$eligible)as.integer(recorded)else 0L,
            available=available,denominator=den,status=status,value=value,reason=reason,
            joint_counts=joint,scope='pointwise_registered_scenario',mcse=NULL)
    }
    result
}
# Bounded batch snapshot, reconstructed and reduced within the same trusted
# call. Original prospective plan may be larger; missing slots never disappear.
sl_w2b3_run <- function(plan,source,profile,namespace,revision,metadata,slots) {
    need <- sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&
         !anyNA(slots)&&!anyDuplicated(slots),'TEST_BATCH','one to 24 distinct integer slots required')
    need(identical(plan,sl_w2b3_plan(source,profile,namespace,revision,metadata)),
         'TEST_PLAN_REPLAY','source-bound hypothesis plan required')
    sl_w1g1_locations(plan,slots)
    p <- sl_w2b1_contracts(source,profile,namespace,revision,metadata)
    h <- plan$identity;B <- h$replication$replicates
    receipts <- lapply(sort(slots),function(slot)sl_w1g2_core_local(plan,p,source,profile,slot))
    rows <- list()
    for(sid in h$scenario_order) {
        sc <- p$scenarios[[sid]];block <- h$blocks[[sid]]
        ports <- list();roles <- list()
        for(m in sc$roles)for(r in m){
            ports[[length(ports)+1L]] <- r$qualifiers$port
            roles[[length(roles)+1L]] <- r
        }
        values <- matrix(NA_real_,B,length(ports));recorded <- 0L
        for(q in receipts)if(identical(q$selector$scenario,sid)) {
            recorded <- recorded+1L
            k <- q$slot-block$first_slot+1L
            r <- q$receipt
            need(k>=1L&&k<=B&&identical(q$selector$replicate,k)&&
                 identical(r$hypothesis_truth,sc$hypothesis_truth$value),
                 'TEST_REDUCTION_UNIT','exact unit and source truth required')
            if(r$status=='GeneratorUnavailable')next
            flat <- unlist(lapply(r$rows,unname),recursive=FALSE,use.names=FALSE)
            need(length(flat)==length(ports),'TEST_REDUCTION_INVENTORY','complete decision inventory required')
            for(j in seq_along(flat)){
                a <- flat[[j]]
                need(identical(a$port,ports[[j]])&&identical(a$role,roles[[j]])&&
                     identical(a$unit,r$unit),'TEST_REDUCTION_ROLE','aligned scientific unit and role required')
                if(a$status=='RegisteredAdmitted'){
                    need(is.logical(a$decision)&&length(a$decision)==1L&&!is.na(a$decision),
                         'TEST_REDUCTION_VALUE','admitted Boolean required')
                    values[k,j] <- as.double(a$decision)
                }
            }
        }
        rows[[sid]] <- sl_w2b3_reduce_local(sc$evaluations,values,ports,B,recorded)
    }
    flat <- unlist(rows,recursive=FALSE,use.names=FALSE)
    complete <- length(receipts)==h$declared_units&&all(vapply(flat,function(r)r$status %in%
        c('Available','EmptyEligibleCohort'),logical(1)))
    identity <- list(plan_id=plan$plan_id,slots=sort(slots),
        receipt_hashes=lapply(receipts,function(r)r$receipt_sha256),rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W2B3-bounded-snapshot-v0.1',snapshot_id=sl_w1e4_hash(identity),
         identity=identity,status=if(complete)'PerformanceAvailable'else'PerformanceIncomplete',
         declared=h$declared_units,recorded=length(receipts),receipts=receipts,rows=rows,
         scope='bounded_in_call_registered_represented_hypothesis_performance',
         identity_encoding='local_R_serialization_v3_not_portable',
         ideal_law_exactness=FALSE,calibration='not_established',dispatch_authorized=FALSE)
}
sl_w2b3_check <- function(candidate,plan,source,profile,namespace,revision,metadata,slots) {
    sl_w1b_need(identical(candidate,sl_w2b3_run(plan,source,profile,namespace,revision,metadata,slots)),
                'TEST_SNAPSHOT_REPLAY','snapshot differs from source and logical-stream replay')
    invisible(TRUE)
}
