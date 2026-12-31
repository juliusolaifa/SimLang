# One mathematical scalar shared by every row. Evaluate closed endpoints
# and the open cells between consecutive endpoints without rounding a midpoint.
sl_finite_completion_local <- function(intervals,lower_bits,upper_bits) {
    need <- sl_w1b_need
    x <- function(b)sl_c3_represented_scalar(b,"REFERENCE_COMPLETION","finite canonical endpoint required")
    lo <- x(lower_bits); hi <- x(upper_bits)
    need(lo<=hi&&length(intervals)>0L,"REFERENCE_COMPLETION","nonempty enclosure and cohort required")
    if(any(vapply(intervals,is.null,logical(1))))
        return(list(status="Withheld",reason="incomplete_interval_cohort",denominator=NULL))
    ranges <- vapply(intervals,function(i){
        need(is.character(i)&&length(i)==2L,"REFERENCE_COMPLETION","two closed endpoints required")
        z <- vapply(i,x,numeric(1))
        need(z[[1L]]<=z[[2L]],"REFERENCE_COMPLETION","ordered closed interval required")
        z
    },numeric(2))
    marks <- c(ranges)
    cuts <- sort(unique(c(lo,marks[marks>=lo&marks<=hi],hi)),method="radix")
    points <- vapply(cuts,function(i)as.integer(sum(ranges[1L,]<=i&ranges[2L,]>=i)),1L)
    segments <- vapply(seq_len(length(cuts)-1L),function(i)
        as.integer(sum(ranges[1L,]<cuts[[i+1L]]&ranges[2L,]>cuts[[i]])),1L)
    count <- range(c(points,segments))
    n <- as.integer(length(intervals))
    membership <- lapply(intervals,function(i)
        sl_c7_bounded_membership_local(i[[1L]],i[[2L]],lower_bits,upper_bits))
    list(status="Available",reason=NULL,denominator=n,lower_count=count[[1L]],
        upper_count=count[[2L]],lower=count[[1L]]/n,upper=count[[2L]]/n,
        membership=membership,endpoint_counts=points,open_cell_counts=segments,
        cuts=vapply(cuts,sl_a4_hex,""),method="joint_shared_closed_scalar_completion")
}

sl_finite_bounded_reference <- function(source,namespace,revision,study,path,scenario,evaluation,
        lower,upper) {
    l <- sl_m1_lifecycle_local(source,namespace,revision,study)
    ctx <- l$context
    plan <- ctx$plan
    ir <- ctx$verified$ir
    need <- sl_w1b_need
    need(length(scenario)==1L&&!is.na(scenario)&&scenario %in% plan$identity$scenario_order,
        "REFERENCE_COMPLETION_SCENARIO","exact registered scenario required")
    index <- match(evaluation,l$header$request$columns)
    need(length(index)==1L&&!is.na(index),"REFERENCE_COMPLETION_EVALUATION","exact evaluation required")
    key <- l$header$request$keys[[index]]
    q <- sl_reg_get(ir$rho,key,"evaluation")$payload
    need(identical(q$template$operation,"coverage"),"REFERENCE_COMPLETION_EVALUATION",
        "registered closed scalar coverage evaluation required")
    sl_m1_access_local(ctx,key,"reference_request")
    expected <- ctx$verified$scenarios[[scenario]]$evaluations[[sl_key_token(key)]]
    target <- sl_d_instance_check(ir$rho,expected$truth$identity)
    factor <- names(target$context_schema)
    design <- sl_reg_get(ir$rho,ir$B$D[[1L]],"design")$payload
    exact <- design$assignments[[scenario]][[factor]]$exact
    endpoint <- function(v){
        need(is.character(v)&&length(v)==1L&&!is.na(v),"REFERENCE_COMPLETION_RANGE",
            "exactly represented decimal endpoint required")
        o <- sl_m1_exact_scalar_local(target$carrier,sl_b_scalar(v),"enclosure")
        o$payload$items[[1L]]$bits
    }
    low <- endpoint(lower); high <- endpoint(upper)
    need(sl_c7_signed_decimal_cmp_local(sl_b_scalar(lower)$exact,exact)<=0L&&
        sl_c7_signed_decimal_cmp_local(exact,sl_b_scalar(upper)$exact)<=0L,
        "REFERENCE_COMPLETION_RANGE","source premise is outside the certified enclosure")
    reference <- list(form="Bounded",target=expected$truth$identity,lower_bits=low,upper_bits=high,
        source_sha256=plan$identity$source_sha256,proof="exact_source_decimal_containment",
        scope="one_shared_fixed_scenario_reference",use=key)
    snap <- sl_c5_event_scan_local(path,plan,l$header,l$validator)
    block <- plan$identity$blocks[[scenario]]
    indices <- seq.int(block$first_slot,block$last_slot)+1L
    evidence <- lapply(indices,function(i){
        unit <- sl_m1_task_local(plan,as.integer(i-1L))$unit
        if(snap$status[[i]]!="Recorded")return(list(unit=unit,status=snap$status[[i]],bits=NULL))
        m <- snap$terminal[[i]]$record$methods[[sl_key_token(q$producer)]]
        a <- m$admission[[q$output]]
        o <- m$outputs[[q$output]]
        if(is.null(a))return(list(unit=unit,status="GeneratorUnavailable",bits=NULL))
        need(identical(a$unit,unit)&&identical(a$role,expected$estimate)&&
            identical(a$output_sha256,o$sha256),"REFERENCE_COMPLETION_PORT","exact admitted interval port required")
        if(a$status!="Admitted")return(list(unit=unit,status=a$status,bits=NULL))
        z <- o$record$result$outcome$payload
        list(unit=unit,status=a$status,bits=c(z$lower_bits,z$upper_bits),receipt=o$sha256)
    })
    completion <- sl_finite_completion_local(lapply(evidence,function(e)e$bits),low,high)
    identity <- list(schema="SimLang-shared-bounded-reference-v1",plan_id=plan$plan_id,
        prefix_tip=snap$tip,snapshot_sequence=snap$sequence,reference=reference,port=expected$estimate$qualifiers$port,
        cohort="complete_declared_eligible",uncertainty="DeterministicCompletionBounds",
        evidence_sha256=sl_w1e4_hash(evidence))
    list(identity=identity,report_id=sl_w1e4_hash(identity),declared=as.integer(length(indices)),
        evidence=evidence,result=completion)
}
