# Ordered product descriptors use scalar kernel contracts and a single cursor.
sl_row_law_names <- c("IndependentNormal", "IndependentPoisson", "IndependentRows")

sl_row_family <- function(model) {
    sl_w1b_need(length(model)==1L && is.finite(model) && model %in% c(1,2),
        "ROW_FAMILY", "registered family code 1 (Normal identity) or 2 (Poisson log) required")
    c("Normal","Poisson")[[as.integer(model)]]
}

sl_row_parameter_local <- function(s, rs) {
    id <- s$id
    family <- switch(id, IndependentNormal="Normal", IndependentPoisson="Poisson", {
        if(!sl_d4_exact(rs$model))return(sl_rc2_withheld("EXACT_PARAMETER_REQUIRED"))
        sl_row_family(sl_c4_values(rs$model$outcome))
    })
    raw <- if(id=="IndependentPoisson")rs$rate else rs$mean
    values <- sl_c4_values(raw$outcome)
    if(!length(values))return(sl_rc2_invalid("ROW_EMPTY"))
    if(id=="IndependentRows"&&family=="Poisson"){
        if(!sl_d4_exact(rs$variance)||sl_c4_values(rs$variance$outcome)!=1)
            return(sl_rc2_invalid("ROW_CONFIGURATION"))
    }
    scalar <- function(r, i) {
        z <- r$outcome
        z$type <- sl_c_type(z$type$domain)
        z$payload <- list(kind="scalar", items=list(z$payload$items[[i]]))
        sl_e4_record(z,exact=r$element_exactness[i])
    }
    descriptor <- sl_c2_lookup("call",family,"r1","I3C")
    rows <- lapply(seq_along(values),function(i){
        x <- scalar(raw,i)
        if(family=="Normal")return(sl_rc2_parameter_evidence_local(descriptor,
            list(mean=x,variance=rs$variance)))
        if(id=="IndependentRows"){
            q <- exp(values[[i]])
            if(!is.finite(q)||q<=0)return(sl_rc2_withheld("PARAMETER_BOUNDARY_UNRESOLVED"))
            z <- sl_a4_realize(sl_c_type("PositiveReal"),list(q),"native","row-log-link")
            x <- sl_e4_record(z,exact=FALSE)
        }
        sl_rc2_parameter_evidence_local(descriptor,list(rate=x))
    })
    bad <- which(!vapply(rows,function(r)identical(r$status,"Available"),logical(1)))
    if(length(bad))return(rows[[bad[[1L]]]])
    counts <- vapply(rows,function(r)r$steps,integer(1))
    list(status="Available", family=family, rows=rows, row_steps=as.list(counts),
        steps=as.integer(sum(counts)), profile=sl_rc2_sampler_profiles(rows=TRUE)[[id]])
}

sl_row_transform_local <- function(D,u,numerators) {
    d <- D$payload$rc2
    steps <- unlist(d$row_steps,use.names=FALSE)
    sl_w1b_need(length(d$rows)==length(steps)&&sum(steps)==length(u)&&length(u)==length(numerators),
        "ROW_SAMPLER_CUSTODY","complete ordered row descriptor and primitive operand block required")
    offsets <- c(0L,cumsum(steps))
    out <- lapply(seq_along(steps),function(i){
        ix <- offsets[[i]]+seq_len(steps[[i]])
        row <- list(type=list(law=d$family),payload=list(rc2=d$rows[[i]]))
        sl_rc2_transform_local(row,u[ix],numerators[ix])
    })
    bad <- which(!vapply(out,function(r)identical(r$status,"Available"),logical(1)))
    if(length(bad))return(out[[bad[[1L]]]])
    sl_rc2_value(vapply(out,`[[`,numeric(1),"value"),d$profile$algorithm)
}
