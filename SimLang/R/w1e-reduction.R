# W1E2: bounded, replay-verified complete-cohort RMSE and coverage.
# Error factors preserve the squared-error contribution without forming overflow-prone squares.
sl_w1e2_reduce <- function(plan,source,profile,namespace,revision,metadata,selectors,receipts) {
    need <- sl_w1b_need
    c0 <- sl_w1e1_contracts(plan,source,profile,namespace,revision,metadata,selectors)
    need(is.list(receipts)&&is.null(attributes(receipts)), 'RECEIPT_LIST','plain receipt list required')
    # Compile once per reduction; never import or persist a caller-supplied context.
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    verified <- vector('list',length(plan$selectors))
    for(r in receipts) {
        s <- sl_5e_selector(r$unit$scenario,r$unit$replicate)
        i <- which(vapply(plan$selectors,function(x)identical(x,s),logical(1)))
        need(length(i)==1L,'RECEIPT_UNIT','registered unit required')
        need(is.null(verified[[i]]),'RECEIPT_DUPLICATE','duplicate or disputed unit receipt')
        # Plan already reconstructed by W1E1. Replay each submitted receipt once.
        need(identical(r,sl_w1d4_core_validated(plan,p,source,profile,s)), 'RECEIPT_REPLAY','receipt differs from registered replay')
        verified[i] <- list(r)
    }
    operand <- function(r,e,s) {
        missing <- function(reason)list(selector=s,status='Withheld',value=NULL,reason=reason)
        if(is.null(r))return(missing('missing_receipt'))
        if(is.null(r$rows))return(missing('generator_unavailable'))
        found <- list()
        for(m in names(r$rows))for(n in names(r$rows[[m]])) {
            a <- r$rows[[m]][[n]]
            if(identical(a$port,e$ports[[1L]]))found[[length(found)+1L]] <- list(row=a,m=m,n=n)
        }
        need(length(found)==1L,'PERFORMANCE_PORT','unique receipt port required')
        f <- found[[1L]]; a <- f$row
        need(identical(a$role,e$roles[[1L]])&&identical(a$unit,r$unit),'PERFORMANCE_ALIGNMENT','role or unit mismatch')
        if(a$status!='RegisteredAdmitted')return(missing(a$status))
        if(e$operation=='coverage') {
            v <- a$membership
            need(is.integer(v)&&length(v)==1L&&v %in% 0:1,'COVERAGE_OPERAND','binary membership required')
        } else {
            t <- r$fixture$reference
            need(identical(t$role$identity,e$identity)&&t$status=='FixtureExactReference','PERFORMANCE_TRUTH','aligned exact represented truth required')
            x <- r$methods$methods[[f$m]]$outputs[[f$n]]$result$outcome
            v <- sl_a4_unhex(x$payload$items[[1L]]$bits)-sl_a4_unhex(t$outcome$payload$items[[1L]]$bits)
            if(!is.finite(v))return(missing('nonfinite_represented_error'))
        }
        list(selector=s,status='Available',value=v,reason=NULL)
    }
    results <- list()
    for(sid in names(c0$contracts)) {
        co <- c0$cohorts[[sid]]; evs <- c0$contracts[[sid]]
        ix <- which(vapply(plan$selectors,function(s)identical(s$scenario,sid),logical(1)))
        res <- list()
        for(n in names(evs)) {
            e <- evs[[n]]
            if(!e$operation %in% c('rmse','coverage')) {
                res[[n]] <- list(contract=e,status=if(e$operation=='mcse')'UncertaintyPending'else'PairingPending',value=NULL,denominator=NULL)
                next
            }
            rows <- lapply(ix,function(i)operand(verified[[i]],e,plan$selectors[[i]]))
            available <- vapply(rows,function(a)a$status=='Available',logical(1))
            complete <- sl_c4_population_complete(co$declared,length(rows),sum(available),co$roster_complete)
            z <- list(status='Withheld',value=NULL,reason=if(!co$roster_complete)'incomplete_declared_roster'else'incomplete_admitted_operands')
            if(complete) {
                v <- vapply(rows,function(a)as.double(a$value),numeric(1))
                z <- if(e$operation=='rmse')sl_6b_reduce(v,list(metric='rmse',contribution='squared_error',transform='sqrt'))else list(status='Available',value=sl_c4_scalar_functional(v,'binary_mean')$value,reason=NULL)
            }
            res[[n]] <- list(contract=e,contributions=rows,encoding=if(e$operation=='rmse')'represented_error_factor_square_implicit'else'closed_interval_membership',declared=co$declared,registered=co$registered,available=sum(available),denominator=if(complete)co$declared else NULL,status=z$status,value=z$value,reason=z$reason,representation='binary64_plugin_not_certified_exact')
        }
        results[[sid]] <- res
    }
    list(schema='SimLang-W1E2-performance-v0.1',contracts=c0,results=results,scope='bounded_registered_complete_cohort_rmse_coverage',uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w1e2_check <- function(candidate,plan,source,profile,namespace,revision,metadata,selectors,receipts) {
    sl_w1b_need(identical(candidate,sl_w1e2_reduce(plan,source,profile,namespace,revision,metadata,selectors,receipts)), 'PERFORMANCE_REPLAY','performance candidate differs from reconstruction')
    invisible(TRUE)
}
