# W1E3: paired coverage reduction on a reconstructed W1E2 view.
# Internal helpers below do NOT admit external contribution records. Only the
# source/roster/receipt-bound reduce and replay entry points establish evidence.
sl_w1e3_pair_rows <- function(e,left,right) {
    need <- sl_w1b_need
    co <- e$cohort
    need(identical(e$operation,'paired_difference')&&length(e$dependencies)==2L&&
         identical(left$contract$key,e$dependencies[[1L]])&&
         identical(right$contract$key,e$dependencies[[2L]])&&
         identical(left$contract$operation,'coverage')&&identical(right$contract$operation,'coverage')&&
         identical(left$contract$cohort,co)&&identical(right$contract$cohort,co)&&
         identical(left$contract$identity,e$identity)&&identical(right$contract$identity,e$identity)&&
         identical(c(left$contract$ports,right$contract$ports),e$ports)&&
         identical(c(left$contract$roles,right$contract$roles),e$roles),
         'PAIR_ALIGNMENT','ordered coverage contracts, target and cohort must agree')
    units <- co$registered_units
    align <- function(a) {
        need(length(a$contributions)==length(units),'PAIR_ROSTER','coverage row count must match registered cohort')
        lapply(units,function(s) {
            ix <- which(vapply(a$contributions,function(r)identical(r$selector,s),logical(1)))
            need(length(ix)==1L,'PAIR_UNIT','unique contribution for each registered unit required')
            row <- a$contributions[[ix]]
            need(isTRUE(row$status %in% c('Available','Withheld'))&&
                 (if(identical(row$status,'Available'))is.integer(row$value)&&length(row$value)==1L&&row$value %in% 0:1 else is.null(row$value)),
                 'PAIR_OPERAND','available binary membership or explicit withholding required')
            row
        })
    }
    a <- align(left); b <- align(right)
    rows <- lapply(seq_along(units),function(i) {
        ok <- identical(a[[i]]$status,'Available')&&identical(b[[i]]$status,'Available')
        list(selector=units[[i]],left=a[[i]],right=b[[i]],status=if(ok)'Available'else'Withheld',
             value=if(ok)a[[i]]$value-b[[i]]$value else NULL,
             reason=if(ok)NULL else 'incomplete_paired_operands')
    })
    available <- vapply(rows,function(r)identical(r$status,'Available'),logical(1))
    complete <- isTRUE(co$roster_complete)&&length(rows)==co$declared&&co$declared>0L&&all(available)
    joint <- NULL; value <- NULL
    reason <- if(!co$roster_complete)'incomplete_declared_roster'else'incomplete_paired_operands'
    if(complete) {
        need(identical(left$status,'Available')&&identical(right$status,'Available')&&
             identical(left$denominator,co$declared)&&identical(right$denominator,co$declared),
             'PAIR_DENOMINATOR','both coverage operands must use the complete declared cohort')
        av <- vapply(rows,function(r)r$left$value,integer(1))
        bv <- vapply(rows,function(r)r$right$value,integer(1))
        joint <- list(n00=sum(av==0L & bv==0L),n01=sum(av==0L & bv==1L),
                      n10=sum(av==1L & bv==0L),n11=sum(av==1L & bv==1L))
        need(sum(unlist(joint,use.names=FALSE))==co$declared,'PAIR_ACCOUNTING','joint count mismatch')
        value <- (joint$n10-joint$n01)/co$declared
        reason <- NULL
    }
    list(contract=e,contributions=rows,encoding='ordered_paired_closed_interval_membership',
         declared=co$declared,registered=co$registered,available=sum(available),
         denominator=if(complete)co$declared else NULL,status=if(complete)'Available'else'Withheld',
         value=value,reason=reason,joint_counts=joint,representation='binary64_plugin_not_certified_exact')
}
sl_w1e3_reduce <- function(plan,source,profile,namespace,revision,metadata,selectors,receipts) {
    # Every unit is replayed by W1E2 once per pass. Pairing consumes only its
    # internally reconstructed rows; no externally supplied marginal view.
    z <- sl_w1e2_reduce(plan,source,profile,namespace,revision,metadata,selectors,receipts)
    need <- sl_w1b_need
    for(sid in names(z$results)) {
        res <- z$results[[sid]]; evs <- z$contracts$contracts[[sid]]
        for(n in names(evs)) {
            e <- evs[[n]]
            if(!identical(e$operation,'paired_difference'))next
            deps <- lapply(e$dependencies,function(k) {
                ix <- which(vapply(evs,function(a)identical(a$key,k),logical(1)))
                need(length(ix)==1L,'PAIR_DEPENDENCY','unique declared evaluation dependency required')
                res[[ix]]
            })
            need(length(deps)==2L,'PAIR_DEPENDENCY','two ordered coverage dependencies required')
            res[[n]] <- sl_w1e3_pair_rows(e,deps[[1L]],deps[[2L]])
        }
        z$results[[sid]] <- res
    }
    z$schema <- 'SimLang-W1E3-performance-v0.1'
    z$scope <- 'bounded_registered_complete_cohort_rmse_coverage_paired_difference'
    z
}
sl_w1e3_check <- function(candidate,plan,source,profile,namespace,revision,metadata,selectors,receipts) {
    sl_w1b_need(identical(candidate,sl_w1e3_reduce(plan,source,profile,namespace,revision,metadata,selectors,receipts)),
                'PAIRED_PERFORMANCE_REPLAY','paired performance candidate differs from reconstruction')
    invisible(TRUE)
}
