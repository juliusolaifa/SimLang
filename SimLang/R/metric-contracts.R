# Shared scoped scientific metric definition validation. No realization.
sl_metric_rmse_template <- function(mt,need) {
    b <- mt$body
    need(length(b)==5L&&identical(vapply(b,function(a)a$tag,character(1)),c('target_slot','input_slot','input_slot','binding','binding')),'METRIC_TEMPLATE','target, two inputs and two staged bindings required')
    tn <- b[[1L]]$name;en <- b[[2L]]$name;tr <- b[[3L]]$name;cn <- b[[4L]]$name;vn <- b[[5L]]$name
    need(!anyDuplicated(c(tn,en,tr,cn,vn))&&identical(sl_b_type(b[[1L]]$type),sl_c_type('Real'))&&is.null(b[[4L]]$type)&&is.null(b[[5L]]$type),'METRIC_TYPES','distinct slots and scalar Real target required')
    name_is <- function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    for(i in 2:3)need(sl_f_call(b[[i]]$type,c('Estimate','Truth')[[i-1L]],1L)&&name_is(sl_b_ungroup(b[[i]]$type)$arguments[[1L]]$expression,tn),'METRIC_ROLE','inputs must share template target')
    co <- sl_b_ungroup(b[[4L]]$expression)
    need(identical(co$tag,'superscript_power')&&identical(co$exponent,'2')&&sl_f_call(co$base,'error',2L),'METRIC_CONTRIBUTION','squared scientific error required')
    ea <- sl_b_ungroup(co$base)$arguments
    need(name_is(ea[[1L]]$expression,en)&&name_is(ea[[2L]]$expression,tr),'METRIC_ERROR','ordered aligned estimate and truth required')
    va <- sl_b_ungroup(b[[5L]]$expression)
    need(sl_f_call(va,'sqrt',1L),'METRIC_FUNCTIONAL','root expectation required')
    ex <- sl_b_ungroup(va$arguments[[1L]]$expression)
    need(identical(ex$tag,'call')&&identical(ex$callee$tag,'math_callable')&&identical(ex$callee$name,'expectation')&&length(ex$arguments)==1L&&is.null(ex$arguments[[1L]]$name)&&name_is(ex$arguments[[1L]]$expression,cn),'METRIC_STAGE','expectation must bind declared contribution')
    template<-list(target_slot=tn,estimate_slot=en,truth_slot=tr,contribution_slot=cn,value_slot=vn,syntax=sl_ast_payload(mt),contribution_type=sl_c_type('NonnegativeReal'),value_type=sl_c_type('NonnegativeReal'),contribution_stage='replicate',functional_stage='population',contribution='squared_error',functional='sqrt_expectation')
    template
}

# Scoped Chapter 11 bindings. Dependent evaluations refer only to preceding
# verified evaluation contracts and do not create a new reference request.
sl_rc3_request_local <- function(reg,aliases,scope,mod,inventory,targets,requests,key,call,evaluation_profile=NULL) {
    need <- sl_c12a_need
    name <- call$callee$name
    args <- call$arguments
    if(!is.null(evaluation_profile)){
        request<-sl_sr_request_local(reg,aliases,scope,mod,inventory,targets,requests,key,call)
        if(!is.null(request))return(request)
    }
    if(name %in% c("mcse","paired_difference")){
        arity <- if(name=="mcse")1L else 2L
        need(sl_f_call(call,name,arity),"RC3_EVALUATION_ARGUMENT","preceding named evaluations required")
        operands <- lapply(args,function(arg){
            a <- sl_b_ungroup(arg$expression)
            need(a$tag=="name","RC3_EVALUATION_ARGUMENT","explicit evaluation name required")
            k <- sl_resolve(reg,aliases,scope,"evaluation",a$name)
            r <- requests[[sl_key_token(k)]]
            need(!is.null(r),"RC3_EVALUATION_ORDER","preceding evaluation required")
            r
        })
        if(name=="mcse"){
            r <- operands[[1L]]
            need(r$form %in% c("metric","comparison","inferential_metric")&&
                !identical(r$template$uncertainty,"none"),
                "RC3_UNCERTAINTY_REQUEST","explicitly enabled point or comparison evaluation required")
            method<-if(r$form=="inferential_metric"||identical(r$method,"paired_inference"))
                "registered_inferential_mcse"else"registered_rc3_delta"
            return(list(form="uncertainty",key=key,operand=r$key,method=method,
                conditions=list("complete_ordered_cohort","exact_fixed_reference","finite_moments",
                    "regular_transform","registered_fixed_iid_outer_model"),
                status="UncertaintyPending",value=NULL))
        }
        a <- operands[[1L]];b <- operands[[2L]]
        if(identical(a$form,"inferential_metric")&&identical(b$form,"inferential_metric")){
            need(!identical(a$key,b$key)&&identical(a$operation,b$operation)&&
                a$operation%in%c("coverage","mean_interval_length","rejection_rate")&&
                identical(a$target,b$target)&&identical(a$nominal,b$nominal),
                "INFERENCE_PAIR_ALIGNMENT","paired requests must share outcome, target and nominal level")
            return(list(form="comparison",key=key,operands=list(a$key,b$key),target=a$target,
                population="eligible",method="paired_inference",conditions=list("complete_aligned_eligible_cohort")))
        }
        need(a$form=="metric"&&b$form=="metric"&&!identical(a$key,b$key)&&
            a$template$operation%in%c("bias","vector_bias","structured_error_first_moment")&&
            identical(a$template$operation,b$template$operation)&&
            (!identical(a$template$operation,"structured_error_first_moment")||
                identical(a$template$coordinates,"m2_bivariate_features_r1"))&&
            identical(a$target,b$target)&&identical(a$reference_target,b$reference_target)&&
            identical(a$population,"eligible")&&identical(b$population,"eligible"),
            "RC3_PAIR_ALIGNMENT","distinct compatible bias evaluations on one eligible population required")
        return(list(form="comparison",key=key,operands=list(a$key,b$key),target=a$target,
            population="eligible",method="paired_difference",conditions=list("same_target_and_reference",
                "complete_aligned_eligible_cohort"),status="ContractCandidate",value=NULL))
    }
    target_key <- function(a){
        need(a$tag=="target_identity","METRIC_TARGET_BINDING","explicit target identity required")
        k <- sl_resolve(reg,aliases,scope,"target",a$name)
        need(sl_key_token(k) %in% names(targets),"METRIC_TARGET_BINDING","selected target required")
        k
    }
    field <- function(a){
        need(a$tag=="field"&&a$object$tag=="name","METRIC_PORT","explicit method port required")
        k <- sl_resolve(reg,aliases,scope,"method",a$object$name)
        p <- inventory[[sl_key_token(k)]]$ports[[a$name]]
        need(!is.null(p)&&is.null(p$confidence)&&is.null(p$standard_error),"METRIC_PORT","estimate port required")
        list(key=k,output=a$name,target=p$target)
    }
    if(name%in%c("coverage","mean_interval_length","rejection_rate","size","power","failure_rate")&&
       length(args)==1L){
        a<-sl_b_ungroup(args[[1L]]$expression)
        if(identical(a$tag,"field")&&identical(a$object$tag,"name")){
            method<-sl_resolve(reg,aliases,scope,"method",a$object$name)
            p<-inventory[[sl_key_token(method)]]$ports[[a$name]]
            if(!is.null(p$inference)){
                expect<-switch(name,coverage="ConfidenceSet",mean_interval_length="ConfidenceSet",
                    rejection_rate="TestDecision",size="TestDecision",power="TestDecision",
                    failure_rate=c("ConfidenceSet","TestDecision"))
                need(p$role$role%in%expect&&is.null(args[[1L]]$name),
                    "INFERENCE_EVALUATION_ROLE","compatible inferential output port required")
                nominal<-if(p$role$role=="ConfidenceSet")p$inference$level else p$inference$alpha
                return(list(form="inferential_metric",key=key,operation=name,producer=method,
                    output=a$name,target=p$target,nominal=nominal,population="complete_declared_eligible_cohort",
                    reference_target=if(name%in%c("coverage","size","power"))p$target else NULL,
                    conditions=list("qualified_inferential_operand","complete_declared_eligible_cohort")))
            }
        }
    }
    if(name=="failure_rate"){
        need(sl_f_call(call,name,1L)&&is.null(args[[1L]]$name),
            "FAILURE_RATE_PORT","one explicit Estimate port required")
        p <- field(sl_b_ungroup(args[[1L]]$expression))
        need(identical(inventory[[sl_key_token(p$key)]]$ports[[p$output]]$projection$kind,"coefficients"),
            "FAILURE_RATE_PORT","registered scientific failure dispositions required")
        return(list(form="failure_rate",key=key,producer=p$key,output=p$output,target=p$target,
            population="all_registered_outer_units_in_scenario",
            denominator_policy="complete_declared_eligible_cohort",
            conditions=list("registered_failure_disposition","complete_eligible_cohort"),
            status="ContractCandidate",value=NULL))
    }
    if(name %in% c("bias","mse","rmse","mae")){
        need(length(args) %in% 1:2&&is.null(args[[1L]]$name),"RC3_METRIC_ARGUMENTS",
            "one positional estimate port and optional uncertainty = none required")
        if(length(args)==2L){
            u <- sl_b_ungroup(args[[2L]]$expression)
            need(identical(args[[2L]]$name,"uncertainty")&&u$tag=="name"&&identical(u$name,"none"),
                "RC3_METRIC_ARGUMENTS","use a separate registered mcse request")
        }
        p <- field(sl_b_ungroup(args[[1L]]$expression))
        tk <- p$target
        mk <- sl_key("metric",sl_i3_path("RC3",name),"r1")
        template <- list(operation=name,uncertainty=if(length(args)==2L)"none"else"explicit_request_only")
    }else{
        mk <- sl_resolve(reg,aliases,mod,"metric",name)
        template <- sl_metric_rmse_template(sl_reg_get(reg,mk,"metric")$payload,need)
        slots <- c(template$target_slot,template$estimate_slot,template$truth_slot)
        an <- vapply(args,function(a)if(is.null(a$name))""else a$name,character(1))
        need(length(an)==3L&&!anyDuplicated(an)&&setequal(an,slots),
            "METRIC_ARGUMENTS","exact named target, estimate and truth slots required")
        a <- setNames(lapply(args,function(b)sl_b_ungroup(b$expression)),an)
        tk <- target_key(a[[slots[[1L]]]])
        p <- field(a[[slots[[2L]]]])
        ref <- a[[slots[[3L]]]]
        need(sl_f_call(ref,"reference",1L),"METRIC_REFERENCE","explicit exact reference request required")
        need(identical(target_key(sl_b_ungroup(ref$arguments[[1L]]$expression)),tk)&&identical(p$target,tk),
            "METRIC_TARGET_ALIGNMENT","estimate and reference must bind the same target")
        template$operation <- "staged_rmse"
        template$uncertainty <- "explicit_request_only"
    }
    target <- sl_d_target_get(reg,tk)
    vector <- target$coordinates%in%c("vector_coordinates","m2_bivariate_features_r1")&&
        identical(target$carrier$domain,"Real")&&length(target$carrier$dimensions)==1L
    if(vector && name %in% c("bias","mse","rmse") &&
        (is.null(target$m2_axes)||name!="bias")){
        template$operation <- paste0("vector_",name)
        template$coordinates <- target$coordinates
    }else if(identical(target$carrier$kind,"array")&&identical(name,"bias")){
        mk <- sl_key("metric",sl_i3_path("RC3","structured_bias",target$coordinates),"r1")
        template$operation <- "structured_error_first_moment"
        template$coordinates <- target$coordinates
    }else need(sl_d_numeric_scalar(target$carrier),"RC3_METRIC_CARRIER","registered scalar target required")
    list(form="metric",key=key,template_key=mk,template=template,target=tk,producer=p$key,
        output=p$output,reference_target=tk,population="eligible",
        eligibility="all_registered_outer_units_in_scenario",
        denominator_policy="complete_declared_eligible_cohort",missing_operands="withhold_point_estimate",
        replication_obligation="pending_replication_contract",status="ContractCandidate",value=NULL)
}

# Common scalar reductions retain the two distinct squared-error
# representations used by the built-in and the source-staged metrics.
sl_rc3_scalar_reduce_local <- function(template,values,truth,declared,recorded) {
    if(!identical(template$operation,"staged_rmse"))
        return(sl_c4_point_functional(values,truth,template$operation,declared,recorded))
    squares <- vapply(values,function(x){
        if(is.na(x))return(NA_real_)
        z <- sl_c4_metric_square(sl_a4_hex(x),sl_a4_hex(truth))
        if(is.null(z$squared_error_bits))return(NA_real_)
        sl_a4_unhex(z$squared_error_bits)
    },numeric(1),USE.NAMES=FALSE)
    result <- sl_c4_metric_template_reduce(template,squares,declared,recorded)
    if(any(!is.na(values)&is.na(squares))){
        result$status <- "NumericalUnavailable"
        result$reason <- "unrepresentable_squared_error_contribution"
    }
    result$contribution_values <- squares
    result
}

# Every structured quantity is an ordered block of scalar contributions.
# MSE exposes unique symmetric entries; root-risk has one loss contribution.
sl_rc3_vector_metric_layout_local <- function(metric, axes) {
    if(metric=="vector_mse"){
        q <- length(axes)
        positions <- do.call(rbind,lapply(seq_len(q),function(i)cbind(i,seq.int(i,q))))
        return(list(metric=metric,axes=axes,positions=positions,
            columns=paste(axes[positions[,1L]],axes[positions[,2L]],sep=","),transform="identity"))
    }
    list(metric=metric,axes=axes,columns=if(metric=="vector_rmse")"quadratic_risk"else axes,
        transform=if(metric=="vector_rmse")"sqrt_expectation"else"identity")
}

sl_rc3_vector_contribution_local <- function(layout, error) {
    if(!length(error)||any(!is.finite(error)))return(NULL)
    if(layout$metric %in% c("vector_mse","vector_rmse")){
        left <- if(layout$metric=="vector_mse")error[layout$positions[,1L]]else error
        right <- if(layout$metric=="vector_mse")error[layout$positions[,2L]]else error
        value <- left*right
        if(any(!is.finite(value))||any(value==0&left!=0&right!=0))return(NULL)
        if(layout$metric=="vector_rmse")value <- sum(value)
    }else value <- error
    if(all(is.finite(value)))setNames(value,layout$columns)else NULL
}
