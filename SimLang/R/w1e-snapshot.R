# W1E4: deterministic local scientific snapshot of the replayed W1E3 view.
# Not a new reduction, persistent snapshot catalog or portable interchange.
sl_w1e4_hash <- function(x) {
    digest::digest(serialize(x,NULL,version=3),algo='sha256',serialize=FALSE)
}
sl_w1e4_snapshot <- function(plan,source,profile,namespace,revision,metadata,selectors,receipts) {
    need <- sl_w1b_need
    # Reconstruct contracts and replay every supplied receipt through W1E2/3.
    z <- sl_w1e3_reduce(plan,source,profile,namespace,revision,metadata,selectors,receipts)
    need(identical(z$schema,'SimLang-W1E3-performance-v0.1')&&
         identical(z$uncertainty_authorized,FALSE)&&identical(z$dispatch_authorized,FALSE),
         'SNAPSHOT_SCOPE','bounded point performance view required')
    # Receipt ordering is operational metadata; registered selector order is scientific.
    versions <- lapply(plan$selectors,function(s) {
        ix <- which(vapply(receipts,function(r)identical(sl_5e_selector(r$unit$scenario,r$unit$replicate),s),logical(1)))
        need(length(ix)<=1L,'SNAPSHOT_RECEIPT','unique replayed receipt required')
        list(selector=s,status=if(length(ix))'VerifiedReceipt'else'MissingReceipt',
             sha256=if(length(ix))sl_w1e4_hash(receipts[[ix]])else NULL)
    })
    rows <- list()
    need(identical(names(z$results),names(z$contracts$contracts)), 'SNAPSHOT_SCENARIO','scenario order mismatch')
    for(sid in names(z$results)) {
        evs <- z$contracts$contracts[[sid]]; res <- z$results[[sid]]
        co <- z$contracts$cohorts[[sid]]
        need(identical(names(evs),names(res)),'SNAPSHOT_EVALUATIONS','evaluation dependency order mismatch')
        rows[[sid]] <- lapply(names(evs),function(n) {
            e <- evs[[n]]; a <- res[[n]]
            need(identical(a$contract,e)&&identical(e$cohort,co),'SNAPSHOT_CONTRACT','evaluation contract mismatch')
            pending <- identical(e$operation,'mcse')
            if(pending) {
                need(identical(a$status,'UncertaintyPending')&&is.null(a$value)&&is.null(a$denominator),
                     'SNAPSHOT_UNCERTAINTY','MCSE must remain pending')
            } else {
                need(identical(a$declared,co$declared)&&identical(a$registered,co$registered)&&
                     identical(lapply(a$contributions,function(r)r$selector),co$registered_units)&&
                     a$available==sum(vapply(a$contributions,function(r)identical(r$status,'Available'),logical(1))),
                     'SNAPSHOT_COHORT','inconsistent contribution accounting')
                if(identical(a$status,'Available')) {
                    need(isTRUE(co$roster_complete)&&a$available==co$declared&&
                         identical(a$denominator,co$declared)&&is.numeric(a$value)&&length(a$value)==1L&&is.finite(a$value),
                         'SNAPSHOT_POINT','available point requires complete declared cohort')
                } else {
                    need(a$status %in% c('Withheld','NumericalUnavailable')&&is.null(a$value),
                         'SNAPSHOT_POINT','unresolved point must have no value')
                }
            }
            # Projection only: do not recompute or impute any metric.
            list(evaluation=n,key=e$key,operation=e$operation,dependencies=e$dependencies,
                 target=e$identity,population=co$population,declared=co$declared,registered=co$registered,
                 available=if(pending)NULL else a$available,denominator=a$denominator,status=a$status,
                 value=a$value,reason=if(pending)'uncertainty_not_realized'else a$reason)
        })
        names(rows[[sid]]) <- names(evs)
    }
    points <- Filter(function(a)a$operation!='mcse',unlist(rows,recursive=FALSE,use.names=FALSE))
    status <- if(length(points)&&all(vapply(points,function(a)identical(a$status,'Available'),logical(1))))'PointPerformanceAvailable'else'PointPerformanceIncomplete'
    identity <- list(study=z$contracts$study,source_sha256=z$contracts$source_sha256,
                     namespace=namespace,revision=revision,plan_sha256=sl_w1e4_hash(plan),
                     metadata_sha256=sl_w1e4_hash(metadata),
                     software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
                     receipt_versions=versions,performance_sha256=sl_w1e4_hash(z))
    list(schema='SimLang-W1E4-snapshot-v0.1',snapshot_id=sl_w1e4_hash(identity),identity=identity,
         identity_encoding='local_R_serialization_v3_not_portable',status=status,rows=rows,performance=z,
         scope='bounded_registered_point_performance_snapshot',uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w1e4_check <- function(candidate,plan,source,profile,namespace,revision,metadata,selectors,receipts) {
    sl_w1b_need(identical(candidate,sl_w1e4_snapshot(plan,source,profile,namespace,revision,metadata,selectors,receipts)),
                'PERFORMANCE_SNAPSHOT_REPLAY','snapshot differs from separately supplied evidence reconstruction')
    invisible(TRUE)
}
