# W1D3: replay-bound fixture admission only; no generator custody or aggregation.
sl_w1d3_membership <- function(lower_bits,upper_bits,truth_bits) {
    decode <- function(h) {
        x <- sl_a4_unhex(h)
        sl_w1b_need(is.finite(x)&&identical(sl_a4_hex(x),h),'MEMBERSHIP_BITS','finite canonical binary64 required')
        x
    }
    a <- decode(lower_bits); b <- decode(upper_bits); t <- decode(truth_bits)
    sl_w1b_need(a<=b,'MEMBERSHIP_ORDER','reversed represented interval')
    as.integer(a<=t && t<=b)
}
sl_w1d3_admit <- function(candidate,source,profile,namespace,revision,metadata,scenario,replicate,sample) {
    sl_w1d2_check(candidate,source,profile,namespace,revision,metadata,scenario,replicate,sample)
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    sl_w1d3_admit_validated(candidate,p,scenario)
}
# Internal only: candidate is a fresh local realization or has passed external replay.
sl_w1d3_admit_validated <- function(candidate,p,scenario) {
    need <- sl_w1b_need
    r <- p$static$ir$rho
    ix <- which(vapply(p$scenarios,function(s)identical(s$id,scenario),logical(1)))
    need(length(ix)==1L,'FIXTURE_SCENARIO','unique scenario required')
    sc <- p$static$semantic$scenarios[[ix]]
    identity <- p$static$scenarios[[ix]]$target
    tc <- sl_d_instance_check(r,identity)
    factor <- names(tc$context_schema)
    need(length(factor)==1L,'FIXTURE_REFERENCE','single source factor required')
    v <- sc$design[[factor]]
    need(identical(identity$context[[factor]],sl_i3_canonical(list(kind='decimal',exact=v$exact))),'FIXTURE_REFERENCE','target context mismatch')
    truth <- sl_d_role(r,'Truth',identity,tc$carrier)
    ref <- sl_d_reference(r,identity,'Exact','source_factor','source_design')
    o <- sl_a4_realize(tc$carrier,list(v$literal),'literal','source_factor')
    exact <- identical(o$status,'Available')&&length(o$payload$items)==1L&&identical(o$payload$items[[1L]]$relation,'exact')
    reference <- list(role=truth,descriptor=ref,source_factor=factor,exact_decimal=v$exact,status=if(exact)'FixtureExactReference'else'ReferenceUnavailable',outcome=o)
    rows <- list()
    for(m in names(candidate$methods)) {
        rows[[m]] <- list()
        for(n in names(candidate$methods[[m]]$outputs)) {
            a <- candidate$methods[[m]]$outputs[[n]]; role <- p$scenarios[[ix]]$roles[[m]][[n]]
            sl_d_role_check(r,role)
            need(identical(a$role,role)&&identical(a$port,role$qualifiers$port)&&identical(a$unit,candidate$unit)&&identical(role$identity,identity),'FIXTURE_ALIGNMENT','port, unit or target mismatch')
            relation <- sl_d_relation(r,if(role$role=='Estimate')'error'else'covers',role,truth,ref)
            row <- list(unit=a$unit,port=a$port,role=role,relation=relation,status=a$status,evidence=a, membership=NULL,representation=NULL)
            if(a$status=='Available') {
                z <- a$result$outcome
                need(identical(z$type,role$carrier)||identical(sl_i3_canonical(z$type),role$carrier),'FIXTURE_CARRIER','output carrier mismatch')
                if(role$role=='Estimate') {
                    need(length(z$payload$items)==1L&&identical(z$payload$items[[1L]]$kind,'binary64')&&sl_a4_native_domain(z$type$domain,sl_a4_unhex(z$payload$items[[1L]]$bits)),'FIXTURE_ESTIMATE','finite scalar required')
                    row$representation <- 'represented_binary64_estimate'
                } else {
                    need(identical(z$schema,'SimLang-W1C4-interval-preview-v0.1')&&identical(z$payload$kind,'closed_interval')&&identical(role$qualifiers$representation,'closed_interval'),'FIXTURE_INTERVAL','represented closed interval required')
                    row$representation <- z$payload$order_scope
                    if(exact) row$membership <- sl_w1d3_membership(z$payload$lower_bits,z$payload$upper_bits,o$payload$items[[1L]]$bits)
                }
                row$status <- if(exact)'FixtureAdmitted'else'ReferenceUnavailable'
            }
            rows[[m]][[n]] <- row
        }
    }
    list(schema='SimLang-W1D3-fixture-admission-v0.1',scope='caller_supplied_fixture_only',unit=candidate$unit,source_sha256=candidate$source_sha256,observation=candidate$observation,reference=reference,rows=rows,registered_stochastic_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w1d3_check <- function(view,candidate,source,profile,namespace,revision,metadata,scenario,replicate,sample) {
    sl_w1b_need(identical(view,sl_w1d3_admit(candidate,source,profile,namespace,revision,metadata,scenario,replicate,sample)),'FIXTURE_REPLAY','fixture view differs from reconstruction')
    invisible(TRUE)
}
