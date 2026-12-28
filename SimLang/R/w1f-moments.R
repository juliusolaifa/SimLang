# W1F2: bounded paired binary moments, no numerical MCSE or admission.
# This pure internal arithmetic kernel does not establish scientific custody.
sl_w1f2_binary_moments <- function(counts) {
    need <- sl_w1b_need
    labels <- c('n00','n01','n10','n11')
    need(is.list(counts)&&identical(names(counts),labels)&&
         all(vapply(counts,function(x)is.numeric(x)&&is.null(attributes(x))&&length(x)==1L&&
             is.finite(x)&&x>=0&&x==floor(x)&&x<=24,logical(1))),
         'MOMENT_COUNTS','four bounded nonnegative integer joint counts required')
    n <- as.double(unlist(counts,use.names=FALSE)); B <- sum(n)
    need(B>=2&&B<=24,'MOMENT_SCOPE','complete bounded roster of two to 24 units required')
    a <- n[3]+n[4]; b <- n[2]+n[4]
    den <- B*(B-1)
    cross <- n[1]*n[4]-n[2]*n[3]
    # All products and differences of counts are exact within this bounded scope.
    # Floating point division is a represented numerical result, not exact rational arithmetic.
    S <- matrix(c(a*(B-a),cross,cross,b*(B-b)),2L,2L)/den
    dimnames(S) <- list(c('left','right'),c('left','right'))
    list(n=as.integer(B),joint_counts=as.list(setNames(as.integer(n),labels)),
         mean=setNames(c(a/B,b/B),c('left','right')),
         sample_covariance=S,covariance_denominator='B-1',
         observed_zero_variation=setNames(c(a==0||a==B,b==0||b==B),c('left','right')),
         representation='bounded_exact_count_numerators_binary64_division',
         population_zero_variance_established=FALSE)
}
sl_w1f2_moments <- function(plan,source,profile,namespace,revision,metadata,selectors,receipts,
                            procedure='fixed_iid_paired_coverage_v1') {
    need <- sl_w1b_need
    # Source-bound contract reconstruction, not admission of caller-provided moments.
    z <- sl_w1f1_contracts(plan,source,profile,namespace,revision,metadata,selectors,receipts,procedure)
    groups <- list()
    for(sid in names(z$groups)) {
        res <- z$snapshot$performance$results[[sid]]
        group <- list()
        for(n in names(z$groups[[sid]])) {
            u <- z$groups[[sid]][[n]]
            ix <- which(vapply(res,function(x)identical(x$contract$key,u$point_evaluation),logical(1)))
            need(length(ix)==1L,'MOMENT_IDENTITY','unique paired point evaluation required')
            pair <- res[[ix]]
            need(identical(u$snapshot_id,z$snapshot$snapshot_id)&&
                 identical(u$contribution_sha256,sl_w1e4_hash(pair$contributions))&&
                 identical(u$ordered_operands,pair$contract$dependencies)&&
                 identical(u$cohort,pair$contract$cohort),
                 'MOMENT_ALIGNMENT','snapshot, ordered operands and cohort must agree')
            m <- NULL
            if(isTRUE(u$moments_ready)) {
                rows <- pair$contributions
                need(identical(lapply(rows,function(x)x$selector),u$cohort$registered_units)&&
                     length(rows)==u$denominator&&
                     all(vapply(rows,function(x)identical(x$status,'Available')&&
                         identical(x$left$status,'Available')&&identical(x$right$status,'Available')&&
                         identical(x$selector,x$left$selector)&&identical(x$selector,x$right$selector)&&
                         is.integer(x$left$value)&&length(x$left$value)==1L&&x$left$value %in% 0:1&&
                         is.integer(x$right$value)&&length(x$right$value)==1L&&x$right$value %in% 0:1&&
                         identical(x$value,x$left$value-x$right$value),logical(1))),
                     'MOMENT_PAIR','complete ordered binary paired rows required')
                a <- vapply(rows,function(x)x$left$value,integer(1))
                b <- vapply(rows,function(x)x$right$value,integer(1))
                counts <- list(n00=sum(a==0L&b==0L),n01=sum(a==0L&b==1L),
                               n10=sum(a==1L&b==0L),n11=sum(a==1L&b==1L))
                need(identical(counts,pair$joint_counts),'MOMENT_COUNTS','joint counts differ from verified rows')
                m <- sl_w1f2_binary_moments(counts)
                need(identical(m$n,u$denominator),'MOMENT_DENOMINATOR','complete cohort count required')
            }
            group[[n]] <- list(contract=u,status=if(is.null(m))u$status else'MomentsAvailable',
                moments=m,mcse=NULL,uncertainty_admitted=FALSE)
        }
        groups[[sid]] <- group
    }
    list(schema='SimLang-W1F2-joint-moments-v0.1',contracts=z,groups=groups,
         numerical_mcse_realized=FALSE,uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w1f2_check <- function(candidate,plan,source,profile,namespace,revision,metadata,selectors,receipts,
                           procedure='fixed_iid_paired_coverage_v1') {
    sl_w1b_need(identical(candidate,sl_w1f2_moments(plan,source,profile,namespace,revision,metadata,selectors,receipts,procedure)),
                'MOMENT_REPLAY','joint moments differ from separately supplied evidence reconstruction')
    invisible(TRUE)
}
