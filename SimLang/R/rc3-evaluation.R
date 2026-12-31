# Evaluation uses the verified report prefix. These helpers never run a
# generator, a method, or a reference-estimation procedure.
sl_rc3_unit_keys_local <- function(ctx,indices) {
    if(!is.null(ctx$report_roster))return(vapply(ctx$report_roster,sl_w1e4_hash,character(1)))
    vapply(indices,function(i)sl_w1e4_hash(sl_m1_task_local(ctx$plan,as.integer(i-1L))$unit),character(1))
}

sl_rc3_port_token_local <- function(port)sl_i3_path(sl_key_token(port$producer),port$output)

sl_rc3_column_local <- function(ctx,sid,indices,cell) {
    roster <- sl_rc3_unit_keys_local(ctx,indices)
    units <- vapply(cell$contributions,function(a)sl_w1e4_hash(a$unit),character(1))
    source <- cell$reference
    seal <- source$sha256
    source$sha256 <- NULL
    expected <- ctx$verified$scenarios[[sid]]$evaluations[[sl_key_token(cell$evaluation)]]
    sl_w1b_need(identical(units,roster)&&identical(source$target,cell$target)&&
        identical(source$target,expected$truth$identity)&&identical(source$use,cell$evaluation)&&
        identical(cell$port,expected$estimate$qualifiers$port)&&identical(source$form,"Exact")&&
        identical(source$source_sha256,ctx$plan$identity$source_sha256)&&
        identical(seal,sl_w1e4_hash(source)),
        "RC3_CONTRIBUTION_CUSTODY","exact source, target, port, reference and ordered cohort required")
    sl_w1b_need(all(vapply(cell$contributions,function(a)
        is.null(a$reference_sha256)||identical(a$reference_sha256,seal),logical(1))),
        "RC3_CONTRIBUTION_CUSTODY","contribution reference differs from effective evaluation")
    estimates <- vapply(cell$contributions,function(a)as.double(a$value),numeric(1),USE.NAMES=FALSE)
    errors <- estimates-sl_a4_unhex(source$bits)
    status <- vapply(cell$contributions,function(a)a$status,character(1))
    list(units=units,roster=roster,errors=errors,recorded=cell$recorded,
        pending=as.integer(sum(status=="Pending")),interrupted=as.integer(sum(status=="Interrupted")),
        terminal_scientific_failure=as.integer(sum(status=="TerminalScientificFailure")),
        generator_unavailable=as.integer(sum(status=="GeneratorUnavailable")),
        scientific_admission_sha256=sl_w1e4_hash(cell$contributions))
}

# The declaration, generator stream and port expression establish the
# registered model comparison. Stream IDs alone prove no independence.
sl_rc3_normal_model_local <- function(ctx,sid,cell) {
    h <- ctx$plan$identity
    reg <- ctx$verified$ir$rho
    ev <- sl_reg_get(reg,cell$evaluation,"evaluation")$payload
    m <- ctx$verified$scenarios[[sid]]$methods[[sl_key_token(ev$producer)]]
    expr <- sl_b_ungroup(m$ports[[ev$output]]$syntax$expression)
    if(!isTRUE(ctx$rc2)||!identical(h$replication$policy,"fixed")||
        !identical(h$replication$scope,"per_scenario")||
        !isTRUE(expr$tag=="call"&&identical(expr$callee$tag,"name")&&
            identical(expr$callee$name,"mean")&&length(expr$arguments)==1L))
        return(FALSE)
    z <- sl_b_ungroup(expr$arguments[[1L]]$expression)
    arg <- expr$arguments[[1L]]$name
    if(!identical(z$tag,"name")||(!is.null(arg)&&!identical(arg,"x")))return(FALSE)
    actual <- m$inputs[[z$name]]$actual$source
    if(!identical(actual$form,"observed")||!identical(actual$owner,h$generator))return(FALSE)
    stream <- h$blocks[[sid]]$streams[[actual$name]]
    generator <- sl_reg_get(reg,h$generator,"generator")$payload
    draw <- generator$draws[[actual$name]]
    isTRUE(identical(stream$law,"Normal")&&identical(stream$visibility,"observed")&&
        !length(draw$parents)&&length(sl_c4_shape(stream$type))==1L&&stream$count>=1L)
}

sl_rc3_same_reference_local <- function(a,b) {
    identical(a$target,b$target)&&identical(a$reference$bits,b$reference$bits)&&
        identical(a$reference$source_sha256,b$reference$source_sha256)
}

sl_rc3_pair_local <- function(ctx,sid,indices,a,b,with_uncertainty=FALSE) {
    left <- sl_rc3_column_local(ctx,sid,indices,a)
    right <- sl_rc3_column_local(ctx,sid,indices,b)
    sl_w1b_need(sl_rc3_same_reference_local(a,b)&&identical(left$units,right$units)&&
        identical(left$recorded,right$recorded),
        "RC3_PAIR_CUSTODY","paired evaluation requires the same target, reference and effective roster")
    if(a$status!="Available"||b$status!="Available")
        return(list(status="Withheld",reason="incomplete_paired_contributions",point=NULL,
            denominator=NULL,uncertainty_status="Withheld",uncertainty_reason="point_unavailable",
            mcse=NULL,covariance=NULL))
    affine <- !is.null(ctx$plan$identity$resources)
    qualified <- with_uncertainty&&!affine&&sl_rc3_normal_model_local(ctx,sid,a)&&sl_rc3_normal_model_local(ctx,sid,b)
    keys <- vapply(list(a,b),function(r)sl_key_token(r$evaluation),character(1))
    contrast <- matrix(c(1,-1),1L,2L,dimnames=list("left_minus_right",keys))
    complete <- rep(TRUE,length(left$units))
    premises <- setNames(rep(qualified,6L),c("fixed_iid_outer","finite_second_moment","population_regular",
        "reference_compatible","joint_dependence_compatible","conditional_population_model"))
    out <- sl_c4_comparison(list(left$errors,right$errors),left$units,left$roster,keys,keys,left$recorded,
        list(complete,complete),"complete_eligible",contrast,"identity",premises,sid,sid)
    if(!affine||!with_uncertainty||out$status!="Available"||out$denominator<2L)return(out)
    models <- list(sl_rc3_affine_witness_local(ctx,sid,a,"bias"),sl_rc3_affine_witness_local(ctx,sid,b,"bias"))
    if(is.null(models[[1L]])||is.null(models[[2L]])||!identical(models[[1L]]$basis,models[[2L]]$basis)){
        out$uncertainty_reason <- "registered_affine_joint_model_unestablished"
        return(out)
    }
    r <- sl_rc3_affine_pair_preview_local(left,right)
    out$uncertainty_status <- r$status
    out$uncertainty_reason <- r$reason
    out$mcse <- r$mcse
    out$moments <- r$moments
    out$covariance <- r$covariance
    out$assumptions <- lapply(models,sl_rc3_affine_contract_local,metric="bias")
    out$ideal_model_zero_contrast_variance <- identical(models[[1L]]$slope,models[[2L]]$slope)
    out
}

sl_rc3_scalar_mcse_local <- function(ctx,sid,indices,cell,metric) {
    d <- sl_rc3_column_local(ctx,sid,indices,cell)
    unavailable <- function(status,reason)
        list(status=status,reason=reason,mcse=NULL,denominator=NULL,moments=NULL,
            population_zero_variance_established=FALSE)
    if(cell$status!="Available")return(unavailable("Withheld","complete_admitted_cohort_required"))
    affine <- NULL
    if(!is.null(ctx$plan$identity$resources)){
        affine <- sl_rc3_affine_witness_local(ctx,sid,cell,metric)
        if(is.null(affine))return(unavailable("Withheld","registered_affine_model_unestablished"))
    }else if(!sl_rc3_normal_model_local(ctx,sid,cell))
        return(unavailable("Withheld","registered_fixed_iid_normal_mean_model_unestablished"))
    r <- sl_rc3_scalar_preview_local(d,cell,metric)
    if(identical(r$status,"ConditionalNumericalPreviewAvailable"))r$status <- "ModelBasedMCSEAvailable"
    if(!is.null(affine))r$assumptions <- sl_rc3_affine_contract_local(affine,metric)
    r
}

# Numerical calculations only; the caller is responsible for model evidence.
sl_rc3_scalar_preview_local <- function(d,cell,metric) {
    if(metric %in% c("bias","rmse")){
        r <- sl_6c_moments(d$errors)
        status <- unname(r$status[[metric]])
        return(list(status=if(status=="Available")"ConditionalNumericalPreviewAvailable"else status,
            reason=if(status=="Available")NULL else status,
            mcse=if(status=="Available")unname(r$mcse[[metric]])else NULL,
            denominator=if(status=="Available")as.integer(r$n)else NULL,
            moments=r$moments,joint=r$covariance,observed_zero_variation=r$zero_sample_variation,
            population_zero_variance_established=FALSE))
    }
    if(metric=="staged_rmse"){
        r <- sl_c4_root_expectation_delta(cell$metric_contributions,cell$declared,cell$recorded)
        if(identical(r$status,"ModelBasedMCSEAvailable"))r$status <- "ConditionalNumericalPreviewAvailable"
        return(r)
    }
    values <- if(metric=="mae")abs(d$errors)else d$errors^2
    if(any(!is.finite(values))||any(values==0&d$errors!=0))
        return(list(status="NumericalUnavailable",reason="unrepresentable_moment_contribution",
            mcse=NULL,denominator=NULL,moments=NULL,population_zero_variance_established=FALSE))
    premises <- setNames(rep(TRUE,4L),
        c("fixed_iid_outer","finite_second_moment","population_regular","reference_compatible"))
    key <- sl_key_token(cell$evaluation)
    sl_c4_regular_delta(list(values),d$units,d$roster,key,key,d$recorded,"identity",premises)
}

# Use the registered roster, including slots without a usable method result.
sl_rc3_failure_cell_local <- function(ctx,s,sid,indices,e) {
    port <- ctx$verified$scenarios[[sid]]$methods[[sl_key_token(e$producer)]]$ports[[e$output]]$role
    uses <- lapply(indices,function(i){
        task <- sl_rc2_task_local(ctx$plan,as.integer(i-1L))
        state <- s$status[[i]]
        if(state!="Recorded")return(list(unit=task$unit,status="Pending",source_status=state))
        receipt <- s$terminal[[i]]$record
        a <- receipt$methods[[sl_key_token(e$producer)]]$admission[[e$output]]
        if(is.null(a))return(list(unit=task$unit,status="Unresolved",source_status=receipt$status))
        sl_w1b_need(identical(a$role,port)&&identical(a$unit,task$unit),
            "FAILURE_RATE_CUSTODY","exact registered estimate disposition required")
        list(unit=task$unit,status=if(a$status=="Admitted")"Successful"else
            if(a$status=="TerminalScientificFailure")a$status else "Unresolved",
            reason=a$reason,output_sha256=a$output_sha256)
    })
    counts <- table(factor(vapply(uses, `[[`, character(1), "status"),
        levels=c("Pending","Unresolved","TerminalScientificFailure","Successful")))
    result <- sl_fixed_terminal_failure_local(length(indices),as.integer(counts[[1L]]),
        as.integer(counts[[2L]]),as.integer(counts[[3L]]))
    c(list(evaluation=e$key,target=port$identity,port=port$qualifiers$port,population=e$population,
        declared=length(indices),counts=counts,contributions=uses,uncertainty="NotRequested"),result)
}

sl_rc3_dependent_cell_local <- function(ctx,sid,indices,key,e,cells,requested) {
    reg <- ctx$verified$ir$rho
    get_cell <- function(k){
        v <- cells[[sl_key_token(k)]]
        sl_w1b_need(!is.null(v)&&identical(sl_key_token(v$evaluation),sl_key_token(k)),
            "RC3_EVALUATION_CUSTODY","exact preceding evaluation required")
        v
    }
    pair <- function(ev,ask){
        a <- get_cell(ev$operands[[1L]])
        b <- get_cell(ev$operands[[2L]])
        if(!is.null(a$coordinates)){
            if(is.null(a$metric_layout)){
                a$metric_layout<-sl_rc3_vector_metric_layout_local("vector_bias",a$coordinates)
                b$metric_layout<-sl_rc3_vector_metric_layout_local("vector_bias",b$coordinates)
            }
            return(sl_rc3_vector_pair_local(ctx,sid,indices,a,b,ask))
        }
        sl_rc3_pair_local(ctx,sid,indices,a,b,ask)
    }
    if(e$form=="comparison"){
        r <- pair(e,FALSE)
        return(list(evaluation=key,operands=e$operands,target=e$target,population=e$population,
            status=r$status,reason=r$reason,value=if(isTRUE(r$structured))r$point else if(is.null(r$point))NULL else unname(r$point[[1L]]),
            denominator=r$denominator,uncertainty="NotRequested",
            contribution_sha256=lapply(e$operands,function(k)sl_w1e4_hash(get_cell(k)$contributions))))
    }
    point <- get_cell(e$operand)
    ev <- sl_reg_get(reg,e$operand,"evaluation")$payload
    joint <- NULL
    if(ev$form=="comparison"){
        q <- pair(ev,TRUE)
        available <- identical(q$uncertainty_status,"ConditionalNumericalPreviewAvailable")
        r <- list(status=if(available)"ModelBasedMCSEAvailable"else q$uncertainty_status,
            reason=q$uncertainty_reason,mcse=if(!available)NULL else if(isTRUE(q$structured))q$mcse else unname(q$mcse[[1L]]),
            denominator=if(available)q$denominator else NULL,moments=q$moments,
            covariance=q$covariance,population_zero_variance_established=FALSE)
        if(!is.null(q$assumptions)){
            r$assumptions<-q$assumptions
            r$ideal_model_zero_contrast_variance<-q$ideal_model_zero_contrast_variance
        }
    }else{
        metric <- ev$template$operation
        if(!is.null(point$metric_layout)){
            r <- sl_rc3_vector_mcse_local(ctx,sid,indices,point)
            if(identical(r$status,"ModelBasedMCSEAvailable"))
                joint <- sl_rc3_vector_joint_local(ctx,sid,indices,point,e,cells,requested)
        }else if(!is.null(point$coordinates)){
            axes <- point$reference$record$axes
            columns <- unlist(axes$se_order,use.names=FALSE)
            sl_w1b_need(identical(point$coordinates,columns)&&
                all(vapply(point$contributions,function(u)
                    is.null(u$value)||identical(names(u$value),columns),logical(1))),
                "RC3_MOMENT_COORDINATES","ordered registered coordinates required")
            values <- lapply(columns,function(n)vapply(point$contributions,function(u)
                if(is.null(u$value))NA_real_ else u$value[[n]],numeric(1)))
            units <- vapply(point$contributions,function(u)sl_w1e4_hash(u$unit),character(1))
            moments <- sl_c4_joint_moments(values,units,sl_rc3_unit_keys_local(ctx,indices),
                columns,columns,point$recorded)
            r <- list(status=if(moments$status=="MomentsAvailable")"Withheld"else moments$status,
                reason=if(moments$status=="MomentsAvailable")"no_registered_structured_uncertainty_model"else moments$reason,
                mcse=NULL,denominator=NULL,moments=moments,population_zero_variance_established=FALSE)
        }else r <- sl_rc3_scalar_mcse_local(ctx,sid,indices,point,metric)
        if(!is.null(r$joint)&&metric %in% c("bias","rmse")){
            selected <- lapply(requested,function(k)sl_reg_get(reg,k,"evaluation")$payload)
            candidates <- Filter(function(v)v$form=="uncertainty"&&!identical(v$operand,e$operand),selected)
            for(candidate in candidates){
                other <- cells[[sl_key_token(candidate$operand)]]
                oe <- sl_reg_get(reg,candidate$operand,"evaluation")$payload
                if(is.null(other)||oe$form!="metric"||!identical(other$status,"Available")||
                    !identical(other$port,point$port)||!sl_rc3_same_reference_local(point,other)||
                    !setequal(c(metric,oe$template$operation),c("bias","rmse")))next
                a <- sl_rc3_column_local(ctx,sid,indices,point)
                b <- sl_rc3_column_local(ctx,sid,indices,other)
                sl_w1b_need(identical(a$errors,b$errors)&&identical(a$units,b$units),
                    "RC3_JOINT_CUSTODY","joint requests must use the same effective contributions")
                labels <- c(metric,oe$template$operation)
                if(all(is.finite(r$joint$normalized[labels,labels]))){
                    joint <- list(evaluations=list(e$operand,candidate$operand),
                        rows=labels,scale=r$joint$scale,normalized=r$joint$normalized[labels,labels],
                        physical=r$joint$physical[labels,labels],
                        physical_unrepresentable=r$joint$physical_unrepresentable[labels,labels])
                }
                break
            }
        }
    }
    admitted <- identical(r$status,"ModelBasedMCSEAvailable")
    list(evaluation=key,operand=e$operand,target=point$target,status=r$status,reason=r$reason,
        value=r$mcse,denominator=r$denominator,point_status=point$status,
        point_sha256=sl_w1e4_hash(point),joint=joint,numerical=r,
        procedure=if(admitted)list(assumptions=if(is.null(r$assumptions))
            sl_6c_contract("fixed_iid_normal_mean_delta_v1")else r$assumptions,
            functional=if(ev$form=="comparison")"paired_difference"else ev$template$operation,
            uncertainty="empirical_model_conditional_plugin")else NULL,
        scope=if(!admitted)"withheld"else if(is.null(r$assumptions))
            "registered_fixed_iid_normal_model_conditional"else"registered_affine_normal_model_conditional",
        ideal_law_exactness=FALSE,population_zero_variance_established=FALSE)
}

# The qualified weighted report supplies its verified measure. A supplied
# factor can support the existing numerical covariance preview only.
sl_rc3_weighted_local <- function(weights,values,keys,factor=NULL,premises=NULL) {
    sl_w1b_need(length(keys)>0L&&!anyDuplicated(keys)&&identical(names(weights),keys)&&
        is.double(values)&&identical(names(values),keys)&&!any(is.nan(values)),
        "RC3_WEIGHT_ALIGNMENT","exact ordered scenario weights and point values required")
    sl_w1b_need(all(vapply(weights,function(w)length(w)==2L&&all(is.finite(w))&&
        w[[1L]]>=0&&w[[2L]]>0,logical(1))),"RC3_WEIGHT_MEASURE","valid scientific measure required")
    total <- Reduce(function(a,b)sl_c7_design_rat_op_local(a,b,"+"),weights,init=c(0,1))
    sl_w1b_need(total[[1L]]==total[[2L]],"RC3_WEIGHT_MEASURE","scientific weights must sum exactly to one")
    x <- vapply(weights,function(w)w[[1L]]/w[[2L]],numeric(1))
    if(anyNA(values))return(list(status="Withheld",value=NULL,
        reason="incomplete_eligible_scenario_evaluation",uncertainty=NULL))
    point <- sum(x*values)
    if(!is.finite(point))return(list(status="Withheld",value=NULL,reason="numerical_unavailable",uncertainty=NULL))
    preview <- if(is.null(factor))NULL else sl_c4_linear_covariance_preview(factor,
        matrix(x,1L,dimnames=list("weighted",keys)),keys,keys,premises)
    list(status="Available",value=point,reason=NULL,uncertainty=preview)
}

sl_rc3_vector_columns_local <- function(ctx,sid,indices,cell) {
    r <- cell$reference
    expected <- ctx$verified$scenarios[[sid]]$evaluations[[sl_key_token(cell$evaluation)]]
    columns <- cell$metric_layout$columns
    units <- vapply(cell$contributions,function(u)sl_w1e4_hash(u$unit),character(1))
    roster <- sl_rc3_unit_keys_local(ctx,indices)
    sl_w1b_need(identical(units,roster)&&identical(columns,cell$coordinates)&&
        identical(expected$estimate$qualifiers$port,cell$port)&&
        identical(r$record$target,expected$truth$identity)&&identical(r$record$target,cell$target)&&
        identical(r$record$use,cell$evaluation)&&identical(r$record$form,"Exact")&&
        identical(r$record$source_sha256,ctx$plan$identity$source_sha256)&&
        identical(r$sha256,sl_w1e4_hash(r$record))&&
        all(vapply(cell$contributions,function(u)
            is.null(u$value)||(identical(names(u$value),columns)&&identical(u$reference_sha256,r$sha256)),
            logical(1))),"RC3_VECTOR_CUSTODY","exact reference, ordered cohort and coordinates required")
    values <- lapply(columns,function(n)vapply(cell$contributions,function(u)
        if(is.null(u$value))NA_real_ else u$value[[n]],numeric(1)))
    list(values=values,units=units,roster=roster,columns=columns,recorded=cell$recorded)
}

sl_rc3_vector_delta_local <- function(data,transform,proved) {
    premises <- setNames(rep(proved,4L),
        c("fixed_iid_outer","finite_second_moment","population_regular","reference_compatible"))
    r <- sl_c4_regular_delta(data$values,data$units,data$roster,data$columns,data$columns,
        data$recorded,transform,premises)
    if(!is.null(r$mcse))names(r$mcse) <- data$columns
    r
}

sl_rc3_vector_mcse_local <- function(ctx,sid,indices,cell) {
    data <- sl_rc3_vector_columns_local(ctx,sid,indices,cell)
    layout <- cell$metric_layout
    model <- sl_rc3_affine_witness_local(ctx,sid,cell,layout$metric)
    if(is.null(model))return(list(status="Withheld",reason=if(cell$status=="Available")
        "registered_affine_vector_model_unestablished"else"complete_admitted_cohort_required",
        mcse=NULL,denominator=NULL,population_zero_variance_established=FALSE))
    r <- sl_rc3_vector_delta_local(data,layout$transform,TRUE)
    if(identical(r$status,"ConditionalNumericalPreviewAvailable")){
        r$status <- "ModelBasedMCSEAvailable"
        r$assumptions <- sl_rc3_affine_contract_local(model,layout$metric)
    }
    r
}

sl_rc3_vector_same_reference_local <- function(a,b) {
    ra <- a$reference$record
    rb <- b$reference$record
    ra$use <- NULL
    rb$use <- NULL
    identical(ra,rb)
}

sl_rc3_vector_pair_local <- function(ctx,sid,indices,a,b,with_uncertainty) {
    left <- sl_rc3_vector_columns_local(ctx,sid,indices,a)
    right <- sl_rc3_vector_columns_local(ctx,sid,indices,b)
    sl_w1b_need(identical(a$metric_layout,b$metric_layout)&&
        identical(a$metric_layout$metric,"vector_bias")&&sl_rc3_vector_same_reference_local(a,b)&&
        identical(left$units,right$units)&&identical(left$recorded,right$recorded),
        "RC3_PAIR_CUSTODY","same vector target, reference, axes and complete roster required")
    out <- list(structured=TRUE,status="Withheld",reason="incomplete_paired_contributions",
        point=NULL,denominator=NULL,uncertainty_status="Withheld",uncertainty_reason="point_unavailable",
        mcse=NULL,covariance=NULL)
    if(!identical(a$status,"Available")||!identical(b$status,"Available"))return(out)
    left$values <- unname(Map(`-`,left$values,right$values))
    if(any(!is.finite(unlist(left$values)))){
        out$reason <- "unrepresentable_paired_error"
        return(out)
    }
    out$point <- setNames(vapply(left$values,base::mean,numeric(1)),left$columns)
    out$status <- "Available"
    out$reason <- NULL
    out$denominator <- a$denominator
    if(!with_uncertainty)return(out)
    models <- lapply(list(a,b),function(c)sl_rc3_affine_witness_local(ctx,sid,c,"vector_bias"))
    qualified <- all(!vapply(models,is.null,logical(1)))&&identical(models[[1L]]$basis,models[[2L]]$basis)
    if(!qualified){
        out$uncertainty_reason <- "registered_affine_vector_joint_model_unestablished"
        return(out)
    }
    r <- sl_rc3_vector_delta_local(left,"identity",TRUE)
    out$uncertainty_status <- r$status
    out$uncertainty_reason <- r$reason
    out$mcse <- r$mcse
    out$moments <- r$moments
    out$covariance <- r$covariance
    out$assumptions <- lapply(models,sl_rc3_affine_contract_local,metric="vector_bias")
    out$ideal_model_zero_contrast_variance <- identical(models[[1L]]$slope,models[[2L]]$slope)
    out
}

# A joint result uses one ordered complete contribution block. Diagonal
# derivatives apply to the factored covariance on its normalized scale.
sl_rc3_vector_joint_local <- function(ctx,sid,indices,point,request,cells,requested) {
    reg <- ctx$verified$ir$rho
    siblings <- list(point)
    for(k in requested){
        e <- sl_reg_get(reg,k,"evaluation")$payload
        if(!identical(e$form,"uncertainty")||identical(e$operand,request$operand))next
        other <- cells[[sl_key_token(e$operand)]]
        if(is.null(other$metric_layout)||!identical(other$port,point$port)||
            !sl_rc3_vector_same_reference_local(point,other)||
            is.null(sl_rc3_affine_witness_local(ctx,sid,other,other$metric_layout$metric)))next
        siblings <- c(siblings,list(other))
    }
    if(length(siblings)<2L)return(NULL)
    parts <- lapply(siblings,function(z)sl_rc3_vector_columns_local(ctx,sid,indices,z))
    columns <- unlist(Map(function(z,p)paste(z$metric_layout$metric,p$columns,sep=":"),
        siblings,parts),use.names=FALSE)
    if(anyDuplicated(columns))return(NULL)
    values <- unlist(lapply(parts,function(p)p$values),recursive=FALSE,use.names=FALSE)
    data <- parts[[1L]]
    q <- sl_c4_joint_moments(values,data$units,data$roster,columns,columns,data$recorded)
    if(q$status!="MomentsAvailable")return(NULL)
    root <- startsWith(columns,"vector_rmse:")
    if(any(q$mean[root]<=0))return(NULL)
    scale <- q$scale
    scale[root] <- scale[root]/(2*sqrt(q$mean[root]))
    if(any(!is.finite(scale))||any(scale==0&q$scale!=0))return(NULL)
    normalized <- sl_c4_delta_covariance(diag(length(columns)),q$normalized_covariance,q$denominator)
    if(any(!is.finite(normalized)))return(NULL)
    dimnames(normalized) <- list(columns,columns)
    list(evaluations=lapply(siblings,function(z)z$evaluation),rows=columns,scale=scale,
        normalized=normalized,representation="factored_binary64_delta_covariance")
}
