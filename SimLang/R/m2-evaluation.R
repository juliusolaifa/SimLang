# Common vectors have one ordered coordinate per resolved extent. Legacy
# structured targets retain their explicitly registered aliases and axes.
sl_rc1_target_axes_local <- function(target, carrier) {
    if(!is.null(target$m2_axes))return(target$m2_axes)
    if(!identical(target$coordinates,"vector_coordinates")||!identical(carrier$kind,"array"))
        return(NULL)
    shape <- sl_c4_shape(carrier)
    if(length(shape)!=1L||shape[[1L]]<1L)return(NULL)
    order <- as.list(as.character(seq_len(shape[[1L]])))
    list(order=order,se_order=order,aliases=list())
}

# L02/C04: reconstruct the exact reference by target and authorized evaluator.
sl_m2_reference_local <- function(context,key,expected) {
    sl_m1_access_local(context,key,"reference_request")
    reg <- context$verified$ir$rho
    identity <- expected$truth$identity
    target <- sl_d_instance_check(reg,identity)
    if(isTRUE(context$rc1)){
        outcome<-sl_rc1_reference_outcome_local(context$verified,context$profile,identity)
    }else{
        v <- sl_c7_structured_target_value_local(target,sl_d_context_values(identity))
        outcome <- sl_c4_realize(v$carrier,lapply(v$value$items,function(x)x$literal),"literal",
            "m2-source-reference",sl_c4_shape(v$carrier))
    }
    sl_w1b_need(identical(outcome$status,"Available")&&
        all(vapply(outcome$payload$items,function(x) identical(x$relation,"exact"),logical(1))),
        "M2_REFERENCE","exact source constructor and carrier membership required")
    sl_c3_reference_check(reg,expected$reference,identity)
    reference <- list(target=identity,form="Exact",role=expected$truth,use=key,
        axes=sl_rc1_target_axes_local(target,expected$truth$carrier),law_parameter=target$m2_axes$law_slot,
        source_sha256=context$plan$identity$source_sha256,generator=context$plan$identity$generator,
        evidence=expected$reference,outcome=outcome,admission="Admitted")
    list(record=reference,sha256=sl_w1e4_hash(reference))
}

sl_m2_structured_error_local <- function(context,expected,receipt,admission,reference,exact) {
    reg <- context$verified$ir$rho
    relation <- sl_d_relation(reg,"error",expected$estimate,expected$truth,expected$reference)
    target <- sl_d_instance_check(reg,relation$identity)
    sl_w1b_need(identical(relation,expected$relation)&&identical(reference,exact)&&
        identical(reference$record$admission,"Admitted")&&identical(reference$record$role,expected$truth)&&
        identical(reference$sha256,sl_w1e4_hash(reference$record))&&
        identical(admission$role,expected$estimate)&&identical(admission$axes,sl_rc1_target_axes_local(target,expected$truth$carrier))&&
        identical(admission$status,"Admitted")&&identical(admission$output_sha256,receipt$sha256)&&
        identical(receipt$record$role,expected$estimate)&&identical(receipt$record$unit,admission$unit)&&
        identical(receipt$sha256,sl_w1e4_hash(receipt$record)),
        "M2_ERROR_CUSTODY","exact admitted estimate, aligned reference and signed error relation required")
    t <- relation$result_carrier
    shape <- sl_c4_shape(t)
    estimate <- sl_m2_structured_bits_local(receipt$record$result,shape)
    truth <- sl_c4_values(reference$record$outcome)
    env <- list(A=sl_c4_binding(t,TRUE),B=sl_c4_binding(t,TRUE))
    store <- list(A=sl_a4_realize(t,as.list(estimate),"native","m2-admitted-estimate",shape),
        B=sl_a4_realize(t,as.list(truth),"native","m2-exact-reference",shape))
    checked <- lapply(store,sl_e4_input,t=t)
    result <- sl_e4_core("A - B",context$profile,env,checked,"structured-error")
    list(role=relation$result_role,target=relation$identity,axes=reference$record$axes,
        unit=admission$unit,producer=admission$port,estimate_sha256=receipt$sha256,
        reference_sha256=reference$sha256,signed=result)
}

# L03: a complete joint cohort of signed first moments. No second moments
# or uncertainty procedure are requested by this metric.
sl_m2_evaluation_cell_local <- function(context,s,sid,indices,key) {
    ir <- context$verified$ir
    expected <- context$verified$scenarios[[sid]]$evaluations[[sl_key_token(key)]]
    evaluation <- sl_reg_get(ir$rho,key,"evaluation")$payload
    reference <- sl_m2_reference_local(context,key,expected)
    axes <- reference$record$axes
    error_columns <- unlist(axes$se_order,use.names=FALSE)
    offsets <- match(error_columns,unlist(axes$order,use.names=FALSE))
    metric <- evaluation$template$operation
    if(is.null(metric))metric <- "structured_error_first_moment"
    # A two-coordinate target can inherit the M2 point layout. A verified
    # fixed-design Gaussian regression also needs the common vector-bias
    # contribution layout for its individual and joint MCSE requests.
    proof <- context$report_models[[sl_rc3_port_token_local(expected$estimate$qualifiers$port)]]
    if(identical(metric,"structured_error_first_moment")&&
        identical(proof$basis$kind,"independent_fixed_design_gaussian"))metric <- "vector_bias"
    layout <- sl_rc3_vector_metric_layout_local(metric,error_columns)
    columns <- layout$columns
    uses <- lapply(indices,function(i){
        slot <- as.integer(i-1L)
        task <- sl_m1_task_local(context$plan,slot)
        r <- s$terminal[[i]]$record
        if(s$status[[i]]!="Recorded")
            return(list(unit=task$unit,status=s$status[[i]],value=NULL))
        m <- r$methods[[sl_key_token(evaluation$producer)]]
        if(is.null(m)) return(list(unit=task$unit,status="GeneratorUnavailable",value=NULL))
        out <- m$outputs[[evaluation$output]]
        admission <- m$admission[[evaluation$output]]
        sl_m1_port_check_local(context,task,evaluation$producer,evaluation$output,out,
            if(isTRUE(context$rc2))r$observation$sha256 else r$observation$receipt_sha256)
        sl_w1b_need(identical(admission$role,expected$estimate)&&identical(admission$unit,task$unit)&&
            identical(admission$output_sha256,out$sha256),
            "M2_EVALUATION_CUSTODY","exact effective estimate and admission required")
        fields <- list(unit=task$unit,status=admission$status,reason=admission$reason,
            output_sha256=out$sha256,reference_sha256=reference$sha256)
        if(admission$status!="Admitted")return(c(fields,list(value=NULL)))
        error <- sl_m2_structured_error_local(context,expected,out,admission,reference,reference)
        if(error$signed$status!="Available"){
            fields$status <- "Withheld"
            fields$reason <- "STRUCTURED_ERROR_UNAVAILABLE"
            return(c(fields,list(error=error,value=NULL)))
        }
        values <- sl_m2_structured_bits_local(error$signed,sl_c4_shape(expected$truth$carrier))
        if(length(axes$aliases))sl_w1b_need(identical(values[[2L]],values[[3L]]),
            "M2_ERROR_ALIAS","mirrored signed covariance error entries must agree")
        contribution <- sl_rc3_vector_contribution_local(layout,values[offsets])
        if(is.null(contribution)){
            fields$status <- "Withheld"
            fields$reason <- "UNREPRESENTABLE_STRUCTURED_CONTRIBUTION"
        }
        c(fields,list(error=error,value=contribution,
            contribution_sha256=sl_w1e4_hash(list(error=error,coordinates=columns))))
    })
    values <- lapply(columns,function(column)vapply(uses,function(u){
        if(is.null(u$value))NA_real_ else u$value[[column]]
    },numeric(1)))
    units <- vapply(uses,function(u) sl_w1e4_hash(u$unit),character(1))
    declared <- length(indices)
    expected_units <- vapply(indices,function(i)
        sl_w1e4_hash(sl_m1_task_local(context$plan,as.integer(i-1L))$unit),character(1))
    recorded <- as.integer(sum(s$status[indices]=="Recorded"))
    block <- sl_c4_contribution_block(values,units,expected_units,columns,columns,recorded)
    mean <- if(block$complete)setNames(vapply(values,base::mean,numeric(1)),columns)else NULL
    method <- context$verified$scenarios[[sid]]$methods[[sl_key_token(evaluation$producer)]]
    fit <- if(!is.null(method$ports[[evaluation$output]]$projection))
        method$locals[[method$ports[[evaluation$output]]$projection$fit]]$adapter
    streams <- context$plan$identity$blocks[[sid]]$streams
    response <- if(isTRUE(fit$regression))streams[[method$inputs$y$actual$source$name]]
    incomplete_population <- isTRUE(fit$regression)&&startsWith(fit$key,"poisson_")&&
        (identical(response$row_family,"Poisson")||identical(response$law,"IndependentPoisson"))
    available <- !incomplete_population&&!is.null(mean)&&all(is.finite(mean))
    cell <- list(evaluation=key,target=expected$truth$identity,port=expected$estimate$qualifiers$port,
        reference=reference,procedure=sl_reg_get(ir$rho,evaluation$producer,"method")$payload$procedure,
        population="complete_declared_eligible_scenario",coordinates=columns,
        declared=declared,eligible=declared,ineligible=0L,unknown=0L,recorded=recorded,
        pending=sum(s$status[indices]!="Recorded"),
        valid_port=sum(vapply(uses,function(u)identical(u$status,"Admitted")||!is.null(u$error),logical(1))),
        terminal_scientific_failure=sum(vapply(uses,function(u)identical(u$status,"TerminalScientificFailure"),logical(1))),
        evaluable=block$joint_available,denominator=if(available)declared else NULL,
        status=if(available)"Available"else"Withheld",
        reason=if(available)NULL else if(incomplete_population)"unconditional_finite_estimator_not_defined"else if(block$complete)"NONFINITE_FIRST_MOMENT"else"incomplete_joint_cohort",
        value=if(available)mean else NULL,contributions=uses,
        scope="represented_procedure_not_ideal_calibration",uncertainty="NotRequested")
    if(metric %in% c("vector_bias","vector_mse","vector_rmse")){
        cell$metric_layout <- layout
        if(available&&metric=="vector_mse"){
            q <- length(error_columns)
            out <- matrix(0,q,q,dimnames=list(error_columns,error_columns))
            out[layout$positions] <- mean
            out[layout$positions[,2:1,drop=FALSE]] <- mean
            cell$value <- out
        }
        if(available&&metric=="vector_rmse"){
            cell$quadratic_risk <- unname(mean[[1L]])
            cell$value <- sqrt(cell$quadratic_risk)
        }
    }
    cell
}
