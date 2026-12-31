# One registered native design-binding expression over two finite tags.
# The weights encode a scientific measure, independent of execution counts.
sl_finite_weighted_measure_local <- function(ctx,source,name) {
    h <- ctx$plan$identity
    need <- sl_w1b_need
    candidates <- Filter(function(d)d$tag=="design_declaration_reference"&&d$name==name,ctx$ast)
    need(length(candidates)==1L,"FINITE_WEIGHT_DECLARATION","one named registered weighted design required")
    call <- sl_b_ungroup(candidates[[1L]]$expression)
    need(identical(call$tag,"call")&&identical(call$callee$tag,"name")&&
        identical(call$callee$name,"weighted_design")&&length(call$arguments)==5L,
        "FINITE_WEIGHT_DECLARATION","registered weighted_design call required")
    fields <- c("first","second","first_weight","second_weight","purpose")
    args <- call$arguments
    need(identical(vapply(args,function(a)if(is.null(a$name))""else a$name,""),fields),
        "FINITE_WEIGHT_DECLARATION","explicit ordered design, weights and purpose required")
    a <- lapply(args,function(x)sl_b_ungroup(x$expression))
    tag <- function(i){
        need(identical(a[[i]]$tag,"name"),"FINITE_WEIGHT_DECLARATION","named registered tag design required")
        list(design=a[[i]]$name,meaning=fields[[i]])
    }
    need(identical(a[[5L]]$tag,"string"),"FINITE_WEIGHT_DECLARATION","explicit scientific objective required")
    branches <- list(first=tag(1L),second=tag(2L))
    tagged <- sl_c7_tagged_design_local(source,ctx$profile,h$namespace,h$revision,branches)
    rows <- tagged$identity$assignments
    need(length(rows)==2L&&setequal(vapply(rows,function(r)r$tag,""),names(branches)),
        "FINITE_WEIGHT_ROSTER","exactly one distinct qualified scenario per finite tag")
    ir <- ctx$verified$ir
    design <- sl_reg_get(ir$rho,ir$B$D[[1L]],"design")$payload
    for(schema in tagged$identity$schemas)need(identical(schema$types,design$types),
        "FINITE_WEIGHT_SCHEMA","each tag must preserve the exact effective scenario types")
    aligned <- vapply(rows,function(r){
        match <- names(Filter(function(x)identical(sl_i3_canonical(x),
            sl_i3_canonical(r$assignment)),design$assignments))
        need(length(match)==1L,"FINITE_WEIGHT_ROSTER","tag must match one exact effective assignment")
        match
    },"")
    need(!anyDuplicated(aligned)&&setequal(aligned,h$scenario_order),
        "FINITE_WEIGHT_ROSTER","bijective complete correspondence with registered scenario roster required")
    weight <- list(first=sl_f_literal(a[[3L]])$literal,second=sl_f_literal(a[[4L]])$literal)
    weights <- lapply(rows,function(r)weight[[r$tag]])
    measure <- sl_c7_design_measure_local(source,ctx$profile,h$namespace,h$revision,NULL,weights,
        a[[5L]]$value,branches=branches)
    list(measure=measure,scenario_map=aligned)
}

sl_finite_weighted_report <- function(source,namespace,revision,study,path,measure,evaluation) {
    lifecycle <- sl_m1_lifecycle_local(source,namespace,revision,study)
    ctx <- lifecycle$context
    w <- sl_finite_weighted_measure_local(ctx,source,measure)
    need <- sl_w1b_need
    i <- match(evaluation,lifecycle$header$request$columns)
    need(length(i)==1L&&!is.na(i),"FINITE_WEIGHT_METRIC","exact named registered signed bias metric required")
    key <- lifecycle$header$request$keys[[i]]
    e <- sl_reg_get(ctx$verified$ir$rho,key,"evaluation")$payload
    need(identical(e$template$operation,"bias"),"FINITE_WEIGHT_METRIC","registered signed bias metric required")
    s <- sl_c5_event_scan_local(path,ctx$plan,lifecycle$header,lifecycle$validator)
    p <- sl_m1_report_local(lifecycle,s)
    cells <- lapply(w$scenario_map,function(sid)p$rows[[sid]]$cells[[evaluation]])
    eligible <- all(vapply(cells,function(row)identical(row$evaluation,key)&&
        identical(row$status,"Available")&&row$denominator==row$declared,logical(1)))
    exact_weights <- w$measure$identity$weights
    weight <- vapply(exact_weights,function(r)r[[1L]]/r[[2L]],numeric(1))
    v <- vapply(cells,function(cell)if(is.null(cell$value))NA_real_ else cell$value,numeric(1))
    result <- if(eligible)sum(weight*v)else NULL
    finite <- !is.null(result)&&is.finite(result)
    id <- list(schema="SimLang-finite-weighted-evaluation-v1",plan_id=ctx$plan$plan_id,
        measure_id=w$measure$measure_id,evaluation=key,scenario_map=w$scenario_map,
        snapshot=p$snapshot_id,scientific_weights=exact_weights)
    list(identity=id,result_id=sl_w1e4_hash(id),value=if(finite)result else NULL,
        status=if(finite)"Available"else"Withheld",reason=if(finite)NULL else if(eligible)
            "numerical_unavailable"else"incomplete_eligible_scenario_evaluation",
        contributions=cells,uncertainty="NotRequested")
}
