# A versioned, opt-in reference-aware evaluator. The exact legacy relation
# and its reference representation are unchanged.
sl_sr_profile_local <- function(profile,capability) {
    if(is.null(profile))return(NULL)
    sl_w1b_need(identical(capability,"common_probability")&&
        identical(profile,"certified_scalar_r1"),"REFERENCE_EVALUATION_PROFILE",
        "registered common-probability evaluation profile required")
    profile
}

sl_sr_unary_local <- function(expr,operation) {
    expr<-sl_b_ungroup(expr)
    if(!sl_f_call(expr,operation,1L)||!is.null(expr$arguments[[1L]]$name))return(NULL)
    sl_b_ungroup(expr$arguments[[1L]]$expression)
}

sl_sr_request_local <- function(reg,aliases,scope,mod,inventory,targets,requests,key,call) {
    name<-call$callee$name
    args<-call$arguments
    option<-function(n) {
        sl_w1b_need(length(args)==n+1L&&identical(args[[n+1L]]$name,"cohort")&&
            identical(sl_b_ungroup(args[[n+1L]]$expression)$tag,"name")&&
            identical(sl_b_ungroup(args[[n+1L]]$expression)$name,"successful"),
            "SCIENTIFIC_COHORT","one explicit successful-cohort selector required")
        "successful"
    }
    preceding<-function(arg) {
        x<-sl_b_ungroup(arg$expression)
        sl_w1b_need(is.null(arg$name)&&identical(x$tag,"name"),
            "RC3_EVALUATION_ARGUMENT","preceding named evaluation required")
        k<-sl_resolve(reg,aliases,scope,"evaluation",x$name)
        r<-requests[[sl_key_token(k)]]
        sl_w1b_need(!is.null(r),"RC3_EVALUATION_ORDER","preceding evaluation required")
        r
    }
    if(name=="mcse"&&length(args)==1L) {
        r<-preceding(args[[1L]])
        if(is.null(r$reference_contract)&&!isTRUE(r$scientific_scalar))return(NULL)
        sl_w1b_need(!identical(r$template$uncertainty,"none"),"RC3_UNCERTAINTY_REQUEST",
            "the preceding evaluation enables uncertainty requests")
        return(list(form="uncertainty",key=key,operand=r$key,method="certified_scalar_mcse",
            scientific_scalar=TRUE,status="UncertaintyPending",value=NULL))
    }
    if(name=="paired_difference"&&length(args)%in%2:3) {
        left<-preceding(args[[1L]])
        right<-preceding(args[[2L]])
        if(length(args)==2L&&is.null(left$reference_contract)&&is.null(right$reference_contract))
            return(NULL)
        population<-if(length(args)==3L)option(2L)else"eligible"
        call$arguments<-args[1:2]
        r<-sl_rc3_request_local(reg,aliases,scope,mod,inventory,targets,requests,key,call)
        sl_w1b_need(identical(left$reference_contract,"certified_scalar")&&
            identical(right$reference_contract,"certified_scalar")&&
            identical(left$template$operation,"bias")&&identical(right$template$operation,"bias"),
            "SCIENTIFIC_PAIR","compatible base eligible scalar bias operands required")
        r$population<-population
        r$scientific_scalar<-TRUE
        return(r)
    }
    if(name=="failure_rate"&&length(args)==1L) {
        a<-sl_b_ungroup(args[[1L]]$expression)
        if(a$tag!="field"||a$object$tag!="name"||!is.null(args[[1L]]$name))return(NULL)
        k<-sl_resolve(reg,aliases,scope,"method",a$object$name)
        p<-inventory[[sl_key_token(k)]]$ports[[a$name]]
        if(is.null(p)||!identical(p$role$role,"Estimate")||!is.null(p$projection)||
            !sl_d_numeric_scalar(sl_d_target_get(reg,p$target)$carrier))return(NULL)
        return(list(form="failure_rate",key=key,producer=k,output=a$name,target=p$target,
            population="eligible",eligibility="all_registered_outer_units_in_scenario",
            denominator_policy="complete_declared_eligible_cohort",scientific_scalar=TRUE,
            status="ContractCandidate",value=NULL))
    }
    if(!name%in%c("bias","mse","rmse")||!length(args))return(NULL)
    explicit_uncertainty<-length(args)==2L&&identical(args[[2L]]$name,"uncertainty")
    population<-if(length(args)==1L||explicit_uncertainty)"eligible"else option(1L)
    if(!explicit_uncertainty)call$arguments<-args[1L]
    r<-sl_rc3_request_local(reg,aliases,scope,mod,inventory,targets,requests,key,call)
    sl_w1b_need(identical(r$template$operation,name),"REFERENCE_EVALUATION_CARRIER",
        "registered scalar error functional required")
    r$population<-population
    r$denominator_policy<-if(population=="successful")"complete_registered_successful_cohort"else
        "complete_declared_eligible_cohort"
    r$reference_contract<-"certified_scalar"
    r
}

sl_sr_exp_bounds_local <- function(q) {
    sl_w1b_need(length(q)==1L&&is.finite(q)&&q>=-2&&q<=0,
        "REFERENCE_NUMERICAL_SCOPE","certified exponential requires an exact argument in [-2, 0]")
    a<-sl_inf_arithmetic_local
    term<-total<-1
    r<--q
    for(j in seq_len(24L)){
        term<-a(a(term,r,"*"),j,"/")
        total<-a(total,term,"+")
    }
    omitted<-a(a(term,r,"*"),25,"/")
    divisor<-a(1,a(r,26,"/"),"-")
    sl_w1b_need(divisor[[1L]]>0&&total[[1L]]>0,"REFERENCE_NUMERICAL_SCOPE",
        "positive finite series divisors required")
    tail<-a(omitted,divisor,"/")
    a(1,c(total[[1L]],a(total[[2L]],tail[[2L]],"+")[[2L]]),"/")
}

sl_sr_reference_local <- function(verified,profile,identity,source_hash,policy) {
    reg<-verified$ir$rho
    target<-sl_d_instance_check(reg,identity)
    sl_w1b_need(sl_d_numeric_scalar(target$carrier),
        "REFERENCE_EVALUATION_CARRIER","verified scalar parameter required")
    types<-target$context_schema
    inputs<-sl_d_context_values(identity)
    values<-setNames(lapply(names(types),function(n)sl_m1_exact_scalar_local(types[[n]],inputs[[n]],n)),
        names(types))
    env<-lapply(types,sl_c_binding,authorized=TRUE)
    state<-sl_e4_replay(sl_e4_start(env,values,profile),profile)
    eval_reference<-function(ast)sl_e4_core("scenario-reference",profile,state$env,state$store,
        "certified-scenario-reference",ast,rc2=TRUE)
    result<-eval_reference(target$definition)
    sl_w1b_need(identical(result$status,"Available"),"REFERENCE_NUMERICAL_SCOPE",
        "available mathematical reference required")
    value<-sl_m1_numeric_bits_local(result,"REFERENCE_NUMERICAL_SCOPE")
    argument<-NULL
    if(sl_d4_exact(result)){
        bounds<-rep(value,2L)
        form<-"Exact"
        rule<-"existing_exact_on_inputs"
    }else{
        ast<-sl_sr_unary_local(target$definition,"exp")
        sl_w1b_need(!is.null(ast),"REFERENCE_NUMERICAL_SCOPE","registered exponential enclosure required")
        argument<-eval_reference(ast)
        sl_w1b_need(sl_d4_exact(argument),"REFERENCE_NUMERICAL_SCOPE",
            "the mathematical exponential argument must have verified exactness")
        bounds<-sl_sr_exp_bounds_local(sl_m1_numeric_bits_local(argument,"REFERENCE_NUMERICAL_SCOPE"))
        form<-"Bounded"
        rule<-"positive_taylor_24_geometric_tail_binary64_r1"
    }
    sl_w1b_need(all(is.finite(bounds))&&bounds[[1L]]<=bounds[[2L]]&&
        (form=="Exact"||bounds[[1L]]>0),"REFERENCE_NUMERICAL_SCOPE","ordered finite reference enclosure required")
    # Keep the represented point inside the proof, even if the host exp
    # differs by more than the interval implementation allows.
    if(value<bounds[[1L]]||value>bounds[[2L]])value<-bounds[[1L]]+diff(bounds)/2
    sl_w1b_need(identical(sl_a4_realize(target$carrier,list(value),"native","scenario-reference")$status,
        "Available"),"RC1_TARGET_MEMBERSHIP","represented reference violates declared carrier")
    record<-list(target=identity,form=form,rule=rule,source_sha256=source_hash,policy=policy,
        expression_sha256=sl_w1e4_hash(target$definition),argument_sha256=if(is.null(argument))NULL else
            sl_w1e4_hash(argument),representative_bits=sl_a4_hex(value),
        enclosure_bits=as.list(vapply(bounds,sl_a4_hex,character(1))))
    list(record=record,sha256=sl_w1e4_hash(record))
}

sl_sr_references_local <- function(verified,profile,source_hash,policy) {
    lapply(verified$scenarios,function(scenario){
        references<-list()
        for(e in scenario$evaluations){
            if(is.null(e$truth))next
            if(is.null(e$contract$reference_contract)){
                sl_rc1_reference_outcome_local(verified,profile,e$truth$identity)
                next
            }
            sl_m1_access_local(list(verified=verified),e$contract$key,"reference_request")
            target<-e$truth$identity
            key<-sl_key_token(target$key)
            if(is.null(references[[key]]))references[[key]]<-
                sl_sr_reference_local(verified,profile,target,source_hash,policy)
        }
        references
    })
}

sl_sr_reference_read_local <- function(ctx,sid,e) {
    sl_m1_access_local(ctx,e$key,"reference_request")
    h<-ctx$plan$identity
    target<-ctx$verified$scenarios[[sid]]$evaluations[[sl_key_token(e$key)]]$truth$identity
    certificate<-h$references[[sid]][[sl_key_token(e$reference_target)]]
    r<-certificate$record
    sl_w1b_need(!is.null(r)&&identical(r$target,target)&&identical(r$policy,h$evaluation_profile)&&
        identical(r$source_sha256,h$source_sha256)&&identical(certificate$sha256,sl_w1e4_hash(r)),
        "REFERENCE_CERTIFICATE_CUSTODY","exact source-bound target certificate required")
    b<-vapply(r$enclosure_bits,sl_a4_unhex,numeric(1))
    p<-sl_a4_unhex(r$representative_bits)
    sl_w1b_need(length(b)==2L&&all(is.finite(c(b,p)))&&b[[1L]]<=p&&p<=b[[2L]]&&
        (r$form=="Bounded"&&b[[1L]]>0||r$form=="Exact"&&identical(b,rep(p,2L))),
        "REFERENCE_CERTIFICATE_CUSTODY","compatible certified reference representation required")
    list(target=target$key,sha256=certificate$sha256,form=r$form,point=p,bounds=b)
}

sl_sr_root_bounds_local <- function(bounds) {
    if(length(bounds)!=2L||any(!is.finite(bounds))||bounds[[2L]]<0)return(NULL)
    r<-sl_inf_widen_local(sqrt(pmax(bounds,0)))
    r[[1L]]<-max(0,r[[1L]])
    # Cross-check both directed endpoints by enclosing their squares.
    a<-sl_inf_arithmetic_local
    if(any(!is.finite(r))||r[[1L]]>0&&a(r[[1L]],r[[1L]],"*")[[2L]]>bounds[[1L]]||
        a(r[[2L]],r[[2L]],"*")[[1L]]<bounds[[2L]])return(NULL)
    r
}

sl_sr_loss_bounds_local <- function(values,bounds,operation) {
    a<-sl_inf_arithmetic_local
    divided_sum<-function(r) a(Reduce(function(x,y)a(x,y,"+"),r,init=c(0,0)),length(r),"/")
    squared<-function(x) {
        lo<-if(x[[1L]]<=0&&x[[2L]]>=0)0 else min(abs(x))
        hi<-max(abs(x))
        c(max(0,a(lo,lo,"*")[[1L]]),a(hi,hi,"*")[[2L]])
    }
    errors<-lapply(values,function(x)a(x,bounds,"-"))
    if(operation=="bias")return(divided_sum(errors))
    # The same fixed target belongs to all terms. Interval evaluation is
    # conservative over this shared argument, including if it straddles an estimate.
    risk<-divided_sum(lapply(errors,squared))
    risk[[1L]]<-max(0,risk[[1L]])
    if(operation=="rmse")sl_sr_root_bounds_local(risk)else risk
}
