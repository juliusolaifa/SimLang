# Bounded source-bound inference over registered regression fits. Procedure
# contracts are reconstructed at scenario binding and committed to the plan.
sl_inf_target_local <- function(x,types) {
    a <- sl_b_ungroup(x$expression)
    pair <- sl_inf_binary_local(a,"==")
    n <- pair[[1L]]$name
    sl_c12a_need(identical(pair[[1L]]$tag,"name")&&sl_d_numeric_scalar(types[[n]])&&
        !is.null(sl_f_literal(pair[[2L]])$exact),"INFERENCE_HYPOTHESIS",
        "exact equality of a numeric scenario parameter to a literal required")
    sl_d_target_contract("hypothesis",sl_c_type("Boolean"),sl_ast_payload(x$expression),
        types[n],"scenario","original","scalar")
}

sl_inf_binary_local <- function(a,op) {
    a <- sl_b_ungroup(a)
    sl_c12a_need(identical(a$tag,"binary")&&identical(a$operator,op),
        "INFERENCE_EXPRESSION",paste("expected registered",op,"expression"))
    lapply(list(a$left,a$right),sl_b_ungroup)
}

sl_inf_args_local <- function(a,fun,n) {
    a <- sl_b_ungroup(a)
    sl_c12a_need(sl_f_call(a,fun,n)&&all(vapply(a$arguments,function(x)is.null(x$name),logical(1))),
        "INFERENCE_EXPRESSION",paste("expected registered positional",fun,"call"))
    lapply(a$arguments,function(x)sl_b_ungroup(x$expression))
}

sl_inf_name_local <- function(a) {
    a <- sl_b_ungroup(a)
    sl_c12a_need(identical(a$tag,"name"),"INFERENCE_EXPRESSION","declared local name required")
    a$name
}

sl_inf_literal_local <- function(a,x) identical(sl_f_literal(a)$exact,sl_b_scalar(x)$exact)

sl_inf_branch_local <- function(a,inputs) {
    a <- sl_b_ungroup(a)
    if(!sl_f_call(a,"if",3L)||
       !sl_f_call(sl_b_ungroup(a$arguments[[3L]]$expression),"not_applicable",0L))
        return(list(expression=a,active=TRUE,guard=NULL))
    args <- sl_inf_args_local(a,"if",3L)
    g <- sl_inf_binary_local(args[[1L]],"==")
    n <- sl_inf_name_local(g[[1L]])
    b <- inputs[[n]]
    value <- sl_f_literal(g[[2L]])
    sl_c12a_need(!is.null(b)&&b$status=="satisfied"&&
        b$actual$source$form%in%c("context","literal")&&!is.null(b$actual$value$exact)&&
        !is.null(value$exact),"INFERENCE_GUARD","exact authorized scenario selector required")
    list(expression=args[[2L]],active=identical(b$actual$value$exact,value$exact),
        guard=list(formal=n,operator="==",literal=value$exact,actual=b$actual$value$exact))
}

sl_inf_role_name_local <- function(x) {
    a <- sl_b_ungroup(x$type)
    if(identical(x$tag,"output")&&identical(a$tag,"call")&&identical(a$callee$tag,"name"))
        a$callee$name else ""
}

sl_inf_method_local <- function(d) any(vapply(d$body,function(x)
    sl_inf_role_name_local(x)%in%c("ConfidenceSet","PValue","TestDecision"),logical(1)))

sl_inf_procedure_key_local <- function(owner,port)
    sl_key("operation",sl_i3_path(sl_key_token(owner),"inference",port),owner$revision)

sl_inf_registry_local <- function(reg,methods) {
    for(m in methods){
        d <- sl_reg_get(reg,m$definition,"method")$payload
        for(x in d$body)if(sl_inf_role_name_local(x)=="PValue"){
            k <- sl_inf_procedure_key_local(m$owner,x$name)
            reg <- sl_reg_add(reg,sl_record(k,list(scope="registered_inference_procedure",
                owner=m$owner,probability_port=x$name,definition=m$definition)))
        }
    }
    reg
}

sl_inf_projection_bind_local <- function(a,fits,refs) {
    name <- a$callee$name
    kinds <- c(coefficient_coordinate="coordinate",standard_error_coordinate="coordinate_se",
        residual_degrees_of_freedom="residual_df",likelihood_ratio_statistic="likelihood_ratio")
    if(!identical(a$tag,"call")||!identical(a$callee$tag,"name")||!name%in%names(kinds))return(NULL)
    kind <- kinds[[name]]
    args <- sl_inf_args_local(a,name,if(kind=="residual_df")1L else 2L)
    fit <- sl_inf_name_local(args[[1L]])
    sl_c12a_need(isTRUE(fits[[fit]]$regression),"REGRESSION_PROJECTION","registered fit local required")
    projection <- list(kind=kind,fit=fit)
    read <- args[1L]
    if(kind%in%c("coordinate","coordinate_se")){
        name <- args[[2L]]
        sl_c12a_need(identical(name$tag,"string")&&name$value%in%c("intercept","slope"),
            "REGRESSION_COORDINATE","declared regression coordinate required")
        projection$coordinate <- name$value
    }
    if(kind=="likelihood_ratio"){
        restricted <- sl_inf_name_local(args[[2L]])
        sl_c12a_need(isTRUE(fits[[restricted]]$regression)&&!identical(fit,restricted),
            "INFERENCE_NESTING","distinct registered full and restricted fits required")
        projection$restricted <- restricted
        read <- args
    }
    type <- sl_c_type(switch(kind,coordinate="Real",coordinate_se="NonnegativeReal",
        residual_df="PositiveInteger",likelihood_ratio="NonnegativeReal"))
    projection$type <- type
    list(projection=projection,expression=sl_rc2_static_adapter_expression_local(a,read,refs,type))
}

# The source supplies the algebra. These recognizers bind its statistical
# premises and reject arithmetically plausible but scientifically wrong ports.
sl_inf_procedures_local <- function(reg,owner,locals,ports) {
    need <- sl_c12a_need
    definitions <- lapply(locals,function(x)x$realize)
    node <- function(a) {
        n <- sl_inf_name_local(a)
        need(!is.null(definitions[[n]]),"INFERENCE_BINDING","declared prior computation required")
        definitions[[n]]
    }
    literal_level <- function(a) {
        x <- node(a)
        sl_d_level(sl_f_literal(x)$literal)
    }
    estimates <- Filter(function(p)identical(p$projection$kind,"coefficients"),ports)
    errors <- Filter(function(p)identical(p$projection$kind,"model_standard_errors"),ports)
    procedure_ports <- Filter(function(p)isTRUE(p$kind%in%c("PValue","TestDecision","ConfidenceSet")),ports)
    ps <- Filter(function(p)p$kind=="PValue",procedure_ports)
    ds <- Filter(function(p)p$kind=="TestDecision",procedure_ports)
    cs <- Filter(function(p)p$kind=="ConfidenceSet",procedure_ports)
    used <- character()
    procedures <- list()
    for(pname in names(ps)){
        p <- ps[[pname]]
        tail <- sl_inf_binary_local(node(p$realize),"*")
        need(sl_inf_literal_local(tail[[1L]],"2"),"INFERENCE_TAIL","two-sided tail multiplier required")
        cdf <- sl_inf_args_local(tail[[2L]],"cdf",2L)
        law <- cdf[[1L]]
        negative <- cdf[[2L]]
        need(identical(negative$tag,"unary")&&identical(negative$operator,"-"),
            "INFERENCE_TAIL","negative lower-tail argument required")
        x <- sl_b_ungroup(negative$operand)
        student <- sl_f_call(law,"StudentT",1L)
        if(!student){
            args <- sl_inf_args_local(law,"Normal",2L)
            need(sl_inf_literal_local(args[[1L]],"0")&&sl_inf_literal_local(args[[2L]],"1"),
                "INFERENCE_REFERENCE","standard Normal required")
        }
        lr <- sl_f_call(x,"sqrt",1L)
        statistic <- sl_inf_name_local(sl_inf_args_local(x,if(lr)"sqrt"else"abs",1L)[[1L]])
        hyp <- sl_d_target_get(reg,p$target)
        predicate <- sl_inf_binary_local(hyp$definition,"==")
        need(hyp$class=="hypothesis"&&sl_inf_literal_local(predicate[[2L]],"0"),
            "INFERENCE_HYPOTHESIS","zero null compatible with source statistic required")
        ds_hit <- names(Filter(function(d){
            a <- d$realize
            identical(a$tag,"binary")&&identical(a$operator,"<")&&
                identical(sl_ast_payload(sl_b_ungroup(a$left)),sl_ast_payload(p$realize))
        },ds))
        need(length(ds_hit)==1L,"INFERENCE_DECISION","unique strict decision from matching probability local required")
        d <- ds[[ds_hit]]
        need(identical(d$identity,p$identity)&&identical(d$active,p$active),
            "INFERENCE_HYPOTHESIS","decision and probability must share hypothesis and applicability")
        alpha <- literal_level(d$realize$right)
        if(lr){
            proj <- locals[[statistic]]$projection
            need(!student&&identical(proj$kind,"likelihood_ratio"),"INFERENCE_REFERENCE",
                "nested likelihood statistic with one-coordinate Normal-square reference required")
            fit <- proj$fit
            coordinate <- "slope"
            se <- NULL
            df <- NULL
            interval <- NULL
        }else{
            ratio <- sl_inf_binary_local(definitions[[statistic]],"/")
            center <- sl_inf_name_local(ratio[[1L]])
            se <- sl_inf_name_local(ratio[[2L]])
            q <- locals[[center]]$projection
            sq <- locals[[se]]$projection
            need(identical(q$kind,"coordinate")&&identical(sq$kind,"coordinate_se")&&
                identical(q$fit,sq$fit)&&identical(q$coordinate,sq$coordinate),
                "INFERENCE_SE_ASSOCIATION","statistic requires associated same-fit coordinate and SE")
            fit <- q$fit
            coordinate <- q$coordinate
            df <- if(student)sl_inf_name_local(sl_inf_args_local(law,"StudentT",1L)[[1L]])else NULL
            if(student)need(identical(locals[[df]]$projection$kind,"residual_df")&&
                identical(locals[[df]]$projection$fit,fit),"INFERENCE_DF","Student reference requires same-fit residual degrees of freedom")
            interval <- names(Filter(function(v){
                a <- v$realize
                args <- sl_inf_args_local(a,"interval",2L)
                left <- sl_inf_binary_local(args[[1L]],"-")
                right <- sl_inf_binary_local(args[[2L]],"+")
                w <- sl_inf_binary_local(left[[2L]],"*")
                crit <- node(w[[1L]])
                k <- sl_inf_args_local(crit,"quantile",2L)
                same <- function(a,b)identical(sl_ast_payload(a),sl_ast_payload(b))
                identical(left[[1L]]$name,center)&&same(left[[1L]],right[[1L]])&&same(left[[2L]],right[[2L]])&&
                    identical(w[[2L]]$name,se)&&same(k[[1L]],law)
            },cs))
            need(length(interval)==1L,"INFERENCE_INTERVAL","unique symmetric interval with matching reference and statistical SE required")
            ci <- cs[[interval]]
            need(identical(ci$active,p$active),"INFERENCE_APPLICABILITY","interval and test must share applicability")
            left <- sl_inf_binary_local(sl_inf_args_local(ci$realize,"interval",2L)[[1L]],"-")
            critical <- node(sl_inf_binary_local(left[[2L]],"*")[[1L]])
            prob <- sl_inf_binary_local(sl_inf_args_local(critical,"quantile",2L)[[2L]],"/")
            level_expr <- sl_inf_binary_local(prob[[1L]],"+")
            need(sl_inf_literal_local(prob[[2L]],"2")&&sl_inf_literal_local(level_expr[[1L]],"1"),
                "INFERENCE_LEVEL","two-sided quantile at (1 + level) / 2 required")
            level <- literal_level(level_expr[[2L]])
            # An exact canonical complement, rather than a rounded tolerance.
            aa <- sl_c_rat(sl_b_scalar(sl_d_level_literal(alpha)))
            cc <- sl_c_rat(sl_b_scalar(sl_d_level_literal(level)))
            need(!is.null(aa)&&!is.null(cc)&&all(abs(c(aa,cc))<=2^25)&&
                aa[[1L]]*cc[[2L]]+cc[[1L]]*aa[[2L]]==aa[[2L]]*cc[[2L]],
                "INFERENCE_LEVEL","exact complementary nominal levels required")
        }
        est <- Filter(function(z)identical(z$projection$fit,fit),estimates)
        err <- Filter(function(z)identical(z$projection$fit,fit),errors)
        need(length(est)==1L&&length(err)==1L&&identical(est[[1L]]$target,err[[1L]]$target),
            "INFERENCE_FIT","one authenticated vector estimate and associated SE declaration required")
        point <- sl_d_target_get(reg,est[[1L]]$target)
        coords <- sl_inf_args_local(point$definition,"vector",1L)[[1L]]$items
        j <- match(coordinate,c("intercept","slope"))
        subject <- sl_ast_payload(predicate[[1L]])
        need(length(coords)==2L&&identical(sl_ast_payload(sl_b_ungroup(coords[[j]])),subject),
            "INFERENCE_COORDINATE","hypothesis must address the exact fitted parameter coordinate")
        if(!lr)need(identical(sl_d_target_get(reg,ci$target)$definition,subject),
            "INFERENCE_COORDINATE","interval and hypothesis must address the same parameter coordinate")
        entry <- locals[[fit]]$adapter$key
        need(!p$active||(!student||entry=="normal_full_inference")&&(!lr||
            entry=="poisson_full_inference"&&identical(locals[[proj$restricted]]$adapter$key,"poisson_intercept_inference")),
            "INFERENCE_REFERENCE","active procedure requires compatible registered model")
        key <- sl_inf_procedure_key_local(owner,pname)
        descriptor <- list(key=key,statistic=statistic,fit=fit,restricted=if(lr)proj$restricted else NULL,
            coordinate=coordinate,df=df,alpha=alpha,level=if(lr)NULL else level,
            hypothesis=p$identity,alternative="two_sided_complement",active=p$active,
            reference=if(lr)"chi_square_1_asymptotic"else if(student)"gaussian_student_t_exact_model"
                    else if(entry=="normal_full_inference")"gaussian_normal_wald_approximation"else"poisson_normal_wald_asymptotic",
            probability=pname,decision=ds_hit,interval=interval)
        for(n in c(pname,ds_hit,interval)){
            need(!n%in%used,"INFERENCE_PROCEDURE","ambiguous output procedure")
            q <- ports[[n]]
            role <- switch(q$kind,
                PValue=sl_d_role(reg,q$kind,q$identity,sl_c_type("Probability"),
                    list(port=q$port,test=key,convention="two_sided")),
                TestDecision=sl_d_role(reg,q$kind,q$identity,sl_c_type("Boolean"),
                    list(port=q$port,test=key,level=sl_d_level_literal(alpha),
                         rule="p_lt_alpha",boundary="retain_on_equality")),
                ConfidenceSet=sl_d_role(reg,q$kind,q$identity,sl_d_set_type(sl_c_type("Real")),
                    list(port=q$port,procedure=key,level=sl_d_level_literal(level),
                         representation="closed_interval",scale="original",coordinates="scalar")))
            ports[[n]]$role <- role
            ports[[n]]$inference <- descriptor
            used <- c(used,n)
        }
        sl_d_test_relation(reg,ports[[pname]]$role,ports[[ds_hit]]$role)
        procedures[[pname]] <- descriptor
    }
    need(setequal(used,names(procedure_ports))&&length(ps)>0L,
        "INFERENCE_PROCEDURE","each inferential port must bind a registered procedure")
    inactive <- names(Filter(function(l)identical(l$active,FALSE),locals))
    inactive_ids <- vapply(inactive,function(n)sl_i3_path(sl_key_token(owner),"local",n),character(1))
    for(z in c(locals,ports))if(!identical(z$active,FALSE)){
        refs <- vapply(z$expression$references$references,function(x)x$producer,character(1))
        need(!any(refs%in%inactive_ids),"INFERENCE_APPLICABILITY",
            "active computation depends on an inactive local")
    }
    active <- sum(vapply(ports,function(p)!identical(p$active,FALSE),logical(1)))
    need(active<=8L,"RC1_ESTIMATE_PORTS","at most eight active scientific ports required")
    list(ports=ports,procedures=procedures)
}

sl_inf_available_local <- function(type,value,id,proof=NULL) {
    o <- sl_a4_realize(type,list(value),"native",id)
    sl_e4_record(o,exact=FALSE,proof=proof,backend="R-common-inference-r1")
}

sl_inf_unavailable_local <- function(type,reason,id,proof=NULL) {
    o <- sl_a4_unavailable(type,reason,sl_a4_provenance(id,"common_inference"),reason)
    sl_e4_record(o,proof=proof,backend="R-common-inference-r1")
}

# Fit evidence supplements the versioned trusted result. The observed
# operating model and represented rate calculation are recoverable from it.
sl_inf_fit_evidence_local <- function(entry,result,x,y,rank,df) {
    if(!identical(result$status,"Available"))return(NULL)
    full <- identical(entry$formula,"y ~ x")
    valid <- identical(sl_regression_validity_local(entry,x,y)$status,"Available")&&
        identical(rank,if(full)2L else 1L)&&length(y)==length(x)&&
        length(df)==1L&&is.finite(df)&&df==length(y)-rank&&df>0L
    sl_w1b_need(valid,"REGRESSION_DF_CUSTODY","trusted residual degrees of freedom must equal observed rows minus fitted rank")
    model <- entry[c("revision","key","family","link","formula","axes","estimated")]
    a <- list(model=model,rows=length(y),rank=rank,residual_df=as.integer(df),
        design_sha256=sl_w1e4_hash(if(full)cbind(1,x)else matrix(1,length(y),1L)),
        likelihood=NULL)
    if(entry$family=="poisson"){
        b <- vapply(result$coefficient_bits,sl_a4_unhex,numeric(1))
        means <- exp(b[[1L]]+b[[2L]]*x)
        if(length(means)==length(y)&&all(is.finite(means)&means>0)){
            terms <- stats::dpois(y,means,log=TRUE)
            v <- sum(terms)
            if(is.finite(v))a$likelihood<-list(convention="unweighted_independent_poisson_log_mass_r1",
                bits=sl_a4_hex(v),basis="represented_fitted_rates",rates_sha256=sl_w1e4_hash(means))
        }
    }
    a
}

sl_inf_coordinate_local <- function(fit,projection,id) {
    r <- fit$record$fit
    type <- projection$type
    proof <- list(fit_sha256=fit$sha256,coordinate=projection$coordinate,kind=projection$kind)
    reason <- function(code)sl_inf_unavailable_local(type,code,id,proof)
    if(!identical(r$status,"Available"))return(reason(r$reason))
    if(projection$kind=="residual_df"){
        df <- r$inference$residual_df
        if(is.null(df)||df<1L)return(reason("regression_df_unavailable"))
        return(sl_inf_available_local(type,df,id,proof))
    }
    se <- projection$kind=="coordinate_se"
    bits <- if(se)r$se_bits[[projection$coordinate]]else r$coefficient_bits[[projection$coordinate]]
    if(se&&!projection$coordinate%in%unlist(r$estimated))return(reason("fixed_coordinate_has_no_se"))
    if(is.null(bits))return(reason("regression_information_unavailable"))
    value <- sl_a4_unhex(bits)
    if(!is.finite(value)||(se&&value<=0))return(reason("invalid_statistical_se"))
    sl_inf_available_local(type,value,id,proof)
}

# The bounded likelihood comparison uses enclosures over represented rates,
# with a conservative outward pad on each binary64 arithmetic operation.
sl_inf_widen_local <- function(x) {
    pad <- 4*.Machine$double.eps*pmax(abs(x),.Machine$double.xmin)+4*.Machine$double.xmin
    c(min(x-pad),max(x+pad))
}

sl_inf_arithmetic_local <- function(a,b,op)
    sl_inf_widen_local(outer(a,b,op))

sl_inf_log_local <- function(x) {
    sl_w1b_need(is.double(x)&&length(x)==1L&&is.finite(x)&&x>0&&
        x>=2^-32&&x<=2^32,"INFERENCE_LOG_DOMAIN","registered bounded positive fitted rate required")
    series <- function(x) {
        calc <- sl_inf_arithmetic_local
        u <- calc(calc(x,1,"-"),calc(x,1,"+"),"/")
        sq <- calc(u,u,"*")
        term <- u
        res <- u
        for(j in seq_len(31L)){
            term <- calc(term,sq,"*")
            res <- calc(res,calc(term,2*j+1,"/"),"+")
        }
        # The atanh series tail on [1,2] is less than 2^-99.
        calc(calc(res,2,"*"),c(-2^-99,2^-99),"+")
    }
    k <- floor(log2(x))
    normalized <- x/2^k
    if(normalized<1){normalized<-normalized*2;k<-k-1}
    if(normalized>2){normalized<-normalized/2;k<-k+1}
    sl_inf_arithmetic_local(series(normalized),sl_inf_arithmetic_local(k,series(2),"*"),"+")
}

sl_inf_poisson_objective_local <- function(totals,rows,means) {
    a <- sl_inf_arithmetic_local
    Reduce(function(z,i)a(z,a(a(totals[[i]],sl_inf_log_local(means[[i]]),"*"),
        a(rows[[i]],means[[i]],"*"),"-"),"+"),seq_along(totals),init=c(0,0))
}

sl_inf_lr_local <- function(full,restricted,x,y,id) {
    t <- sl_c_type("NonnegativeReal")
    a <- full$record;b <- restricted$record
    proof <- list(full=full$sha256,restricted=restricted$sha256,df=1L,basis="authenticated_poisson_nested")
    refuse <- function(reason)sl_inf_unavailable_local(t,reason,id,proof)
    same <- c("plan_id","unit","observation_sha256","operands_sha256","invocation")
    if(!identical(full$sha256,sl_w1e4_hash(a))||!identical(restricted$sha256,sl_w1e4_hash(b))||
       identical(full$sha256,restricted$sha256)||!identical(a[same],b[same])||
       !identical(a$operands_sha256,sl_w1e4_hash(list(x,y))))
        return(refuse("incompatible_likelihood_operands"))
    for(r in list(a$fit,b$fit))if(!identical(r$status,"Available"))return(refuse(r$reason))
    af <- a$fit$inference;bf <- b$fit$inference
    if(!identical(af$model$key,"poisson_full_inference")||
       !identical(bf$model$key,"poisson_intercept_inference")||
       !identical(af$model$family,"poisson")||!identical(af$model$link,"log")||
       !identical(af$model$formula,"y ~ x")||!identical(bf$model$formula,"y ~ 1")||
       !identical(af$model$estimated,list("intercept","slope"))||
       !identical(bf$model$estimated,list("intercept"))||
       !identical(af$model[c("family","link","revision","axes")],bf$model[c("family","link","revision","axes")])||
       !identical(af$likelihood$convention,"unweighted_independent_poisson_log_mass_r1")||
       !identical(af$likelihood$convention,bf$likelihood$convention)||
       af$rank!=2L||bf$rank!=1L||af$rows!=bf$rows||af$rows!=length(y)||
       length(y)%%2L!=0L||!identical(x,rep(c(-1,1),each=length(y)/2L))||
       any(!is.finite(y)|y<0|y!=floor(y)|y>4096))
        return(refuse("unsupported_likelihood_nesting"))
    if(!identical(af$design_sha256,sl_w1e4_hash(cbind(1,x)))||
       !identical(bf$design_sha256,sl_w1e4_hash(matrix(1,length(y),1L))))
        return(refuse("incompatible_likelihood_design"))
    ab<-vapply(a$fit$coefficient_bits,sl_a4_unhex,numeric(1))
    bb<-vapply(b$fit$coefficient_bits,sl_a4_unhex,numeric(1))
    mf<-exp(ab[[1L]]+ab[[2L]]*c(-1,1))
    mr<-rep(exp(bb[[1L]]),2L)
    counts<-rep(length(y)/2L,2L)
    totals<-c(sum(y[x<0]),sum(y[x>0]))
    if(any(totals<=0))return(refuse("poisson_finite_mle_nonexistent"))
    means<-c(mf,mr)
    if(any(!is.finite(means)|means<2^-32|means>2^32))return(refuse("likelihood_rate_outside_backend"))
    likelihood_matches<-function(rate,evidence){
        rate<-rep(rate,each=counts[[1L]])
        identical(evidence$rates_sha256,sl_w1e4_hash(rate))&&
            identical(evidence$bits,sl_a4_hex(sum(stats::dpois(y,rate,log=TRUE))))
    }
    if(!likelihood_matches(mf,af$likelihood)||!likelihood_matches(mr,bf$likelihood))
        return(refuse("incompatible_likelihood_value"))
    calc<-sl_inf_arithmetic_local
    objective<-function(rate)sl_inf_poisson_objective_local(totals,counts,rate)
    l1<-objective(mf);l0<-objective(mr)
    bound<-calc(calc(l1,l0,"-"),2,"*")
    represented<-2*(sl_a4_unhex(af$likelihood$bits)-sl_a4_unhex(bf$likelihood$bits))
    proof$ordering_bits<-as.list(vapply(bound,sl_a4_hex,character(1)))
    proof$reported_difference_bits<-if(is.finite(represented))sl_a4_hex(represented)else NULL
    # The represented optimizer objectives must be close to the analytic
    # optima in this profile. This check is separate from the sign enclosure.
    if(bound[[2L]]<0)return(refuse("negative_fitted_likelihood_order"))
    targets<-c(totals/counts,rep(sum(totals)/sum(counts),2L))
    if(any(abs(means-targets)>2e-8*pmax(1,targets)))
        return(refuse("likelihood_optimum_unresolved"))
    if(totals[[1L]]==totals[[2L]]&&identical(mf,mr)&&represented==0){
        proof$basis<-"structurally_equal_fitted_likelihood"
        return(sl_inf_available_local(t,0,id,proof))
    }
    if(bound[[1L]]<=0||!is.finite(represented)||represented<=0)
        return(refuse("likelihood_order_unresolved"))
    # Compute a stable contrast from grouped objectives with the identical
    # factorial term removed. The certified sign is carried with the value.
    value<-mean(bound)
    sl_inf_available_local(t,value,id,proof)
}

sl_inf_realize_port_local <- function(port,state,outputs,context,id,expr) {
    t <- port$role$carrier
    p <- port$inference
    if(!port$active)return(sl_inf_unavailable_local(t,"inapplicable_scenario",id,list(procedure=p$key)))
    get_result <- function(name)state$store[[name]]
    statistic <- get_result(p$statistic)
    proof <- list(procedure=p$key,statistic=statistic,reference=p$reference,
        hypothesis=p$hypothesis,alpha=p$alpha,level=p$level)
    absent <- function(reason)sl_inf_unavailable_local(t,reason,id,proof)
    if(!identical(statistic$status,"Available"))return(absent("inferential_statistic_unavailable"))
    if(p$reference=="gaussian_student_t_exact_model"){
        df <- get_result(p$df)
        if(!identical(df$status,"Available"))return(absent("regression_df_unavailable"))
        proof$residual_df<-as.integer(sl_m1_numeric_bits_local(df,"INFERENCE_DF"))
    }
    if(port$kind=="PValue"){
        v <- get_result(port$realize$name)
        if(!identical(v$status,"Available"))return(absent("probability_unavailable"))
        proof$tail <- v
        return(sl_inf_available_local(t,sl_m1_numeric_bits_local(v,"INFERENCE_PROBABILITY"),id,proof))
    }
    if(port$kind=="ConfidenceSet"){
        v <- sl_w1c4_core(NULL,state,expr,context$profile,id)
        if(!identical(v$status,"Available"))return(absent("interval_endpoint_unavailable"))
        v$proof<-c(v$proof,list(inference=proof))
        return(sl_i3_canonical(v))
    }
    pvalue<-outputs[[p$probability]]
    if(!identical(pvalue$record$status,"Available"))return(absent("probability_unavailable"))
    value<-sl_m1_numeric_bits_local(pvalue$record$result,"INFERENCE_PROBABILITY")
    alpha<-p$alpha
    proof$probability_sha256<-pvalue$sha256
    proof$boundary<-"strict_p_lt_alpha_on_represented_probability"
    if(p$reference=="chi_square_1_asymptotic"){
        bounds <- vapply(statistic$proof$ordering_bits,sl_a4_unhex,numeric(1))
        if(length(bounds)==2L&&!identical(statistic$proof$basis,"structurally_equal_fitted_likelihood")){
            sl_w1b_need(all(bounds>0),"INFERENCE_LIKELIHOOD_ORDER","positive certified likelihood interval required")
            lo <- 2*stats::pnorm(-sqrt(bounds[[2L]]))
            hi <- 2*stats::pnorm(-sqrt(bounds[[1L]]))
            cmp <- function(v)sl_d4_signed_cmp(sl_a4_dyadic_decimal(v),alpha)
            if(cmp(lo)<0L&&cmp(hi)>=0L)return(absent("decision_boundary_unresolved"))
        }
    }
    reject<-sl_d4_signed_cmp(sl_a4_dyadic_decimal(value),alpha)<0L
    sl_inf_available_local(t,reject,id,proof)
}

sl_inf_admission_local <- function(reg,method,outputs,fits) {
    admitted<-sl_regression_admit_local(reg,method,outputs,fits)
    for(n in names(outputs)){
        p<-method$ports[[n]]
        if(is.null(p$inference))next
        x<-outputs[[n]]
        contract<-p$inference
        relevant<-c(contract$fit,contract$restricted)
        status<-if(!p$active)"NotApplicable"else if(x$record$status=="Available")"Admitted"else{
            failures<-vapply(fits[relevant],function(f)identical(f$record$fit$status,"TerminalScientificFailure"),logical(1))
            if(any(failures))"TerminalScientificFailure"else"Withheld"
        }
        reason<-if(status=="Admitted")NULL else if(status=="TerminalScientificFailure"){
            selected<-Filter(function(f)identical(f$record$fit$status,"TerminalScientificFailure"),fits[relevant])
            selected[[1L]]$record$fit$reason
        }else x$record$result$outcome$reasons[[1L]]$code
        admitted[[n]]<-list(role=p$role,port=p$port,unit=x$record$unit,status=status,reason=reason,
            output_sha256=x$sha256,procedure=contract$key,reference=contract$reference,
            fit_sha256=lapply(fits[intersect(relevant,names(fits))],function(f)f$sha256))
    }
    admitted[names(outputs)]
}

sl_inf_reference_local <- function(ctx,e,identity) {
    id<-sl_i3_path(sl_key_token(e$key),"reference_request")
    a<-ctx$verified$access[[id]]
    reg<-ctx$verified$ir$rho
    sl_w1b_need(identical(a$status,"authorized")&&!is.null(a$information)&&
        identical(a$access,sl_d_access(ctx$verified$policy,e$key,a$information)),
        "INFERENCE_REFERENCE_ACCESS","exact evaluator-only reference authorization required")
    if(e$operation=="coverage")return(sl_rc1_reference_outcome_local(ctx$verified,ctx$profile,identity))
    t<-sl_d_target_get(reg,identity$key)
    values<-sl_d_context_values(identity)
    sl_c3_hypothesis_truth(reg,identity,t$definition,values[[1L]],t$carrier)
}

sl_inf_model_local <- function(ctx,sid,m,p,rows) {
    # The same fixed-design Gaussian witness already verifies the registered
    # case, sampler, variance law, ranks and ordered design of each receipt.
    if(!identical(ctx$plan$identity$replication$policy,"fixed")||
        !identical(ctx$plan$identity$replication$scope,"per_scenario")||
        !all(vapply(rows,function(u)identical(u$status,"Recorded"),logical(1))))return(NULL)
    point<-Filter(function(z)identical(z$projection$kind,"coefficients")&&
        identical(z$projection$fit,p$inference$fit),m$ports)
    if(length(point)!=1L)return(NULL)
    point<-point[[1L]]
    model<-sl_regression_mcse_model_local(ctx,sid,point$port,m,point)
    if(is.null(model))return(NULL)
    usable<-vapply(rows,function(u){
        m0<-u$methods[[sl_key_token(m$owner)]]
        sample<-u$observation$record$records[[model$basis$component]]
        sl_regression_mcse_record_local(ctx,u,m0,sample,model)
    },logical(1))
    if(!all(usable))return(NULL)
    list(basis=model$basis,procedure=p$inference$key,contract="fixed_iid_qualified_gaussian_inference")
}

# The source descriptor owns shared report metadata. Reducers may attest to
# the same fields, and their values must agree before adding result fields.
sl_inf_report_cell_local <- function(metadata,result) {
    for(part in list(metadata,result)){
        fields<-names(part)
        sl_w1b_need(is.list(part)&&length(fields)==length(part)&&!anyNA(fields)&&
            all(nzchar(fields))&&!anyDuplicated(fields),
            "INFERENCE_REPORT_FIELDS","inferential report components require unique named fields")
    }
    for(n in intersect(names(metadata),names(result)))
        sl_w1b_need(identical(metadata[[n]],result[[n]]),"INFERENCE_REPORT_CONFLICT",
            paste("inferential report metadata disagrees for",n))
    c(metadata,result[setdiff(names(result),names(metadata))])
}

sl_inf_metric_local <- function(ctx,s,sid,indices,e) {
    m<-ctx$verified$scenarios[[sid]]$methods[[sl_key_token(e$producer)]]
    p<-m$ports[[e$output]]
    B<-length(indices)
    operation<-e$operation
    bits<-NULL
    truth<-NA
    if(p$active&&!is.null(e$reference_target)){
        ref<-sl_inf_reference_local(ctx,e,p$identity)
        if(operation=="coverage")bits<-ref$payload$items[[1L]]$bits else truth<-ref$value
    }
    eligible<-if(!p$active)FALSE else sl_c4_hypothesis_eligibility(
        switch(operation,size="null",power="alternative","eligible"),truth)
    rows<-lapply(indices,function(i)s$terminal[[i]]$record)
    uses<-lapply(seq_along(indices),function(j){
        unit<-sl_rc2_unit_key_local(ctx$plan,as.integer(indices[[j]]-1L))
        row<-rows[[j]]
        u<-list(unit=unit,value=NA_real_,status="Pending",observation_sha256=row$observation$sha256)
        if(is.na(eligible)){u$status<-"UnknownEligibility";return(u)}
        if(!eligible){u$status<-"Ineligible";return(u)}
        if(is.null(row))return(u)
        method<-row$methods[[sl_key_token(e$producer)]]
        a<-method$admission[[e$output]]
        out<-method$outputs[[e$output]]
        if(is.null(a)){u$status<-"Unresolved";return(u)}
        sl_w1b_need(identical(unit,a$unit)&&identical(p$role,a$role)&&identical(out$sha256,a$output_sha256),
            "INFERENCE_CONTRIBUTION_CUSTODY","exact scientific unit and admitted inference result required")
        u$status<-a$status
        u$output_sha256<-a$output_sha256
        if(operation=="failure_rate"){
            if(a$status%in%c("Admitted","TerminalScientificFailure"))
                u$value<-as.double(a$status=="TerminalScientificFailure")
        }else if(a$status=="Admitted"){
            v<-out$record$result$outcome$payload
            u$value<-switch(operation,
                coverage=as.double(sl_w1d3_membership(v$lower_bits,v$upper_bits,bits)),
                mean_interval_length={q<-sl_c4_interval_length(v$lower_bits,v$upper_bits);if(is.null(q$value))NA_real_ else q$value},
                as.double(v$items[[1L]]$value))
        }
        u
    })
    v<-vapply(uses,function(u)u$value,numeric(1))
    recorded<-as.integer(sum(s$status[indices]=="Recorded"))
    result<-if(is.na(eligible))list(status="Withheld",value=NULL,denominator=NULL,reason="unknown_eligibility")
        else if(!eligible)list(status="EmptyEligibleCohort",value=NULL,denominator=NULL,reason="no_eligible_units")
        else if(operation=="failure_rate"){
            states<-vapply(uses,function(u)u$status,character(1))
            sl_fixed_terminal_failure_local(B,B-recorded,as.integer(sum(states=="Unresolved"|states=="Withheld")),
                as.integer(sum(states=="TerminalScientificFailure")))
        }else if(operation=="mean_interval_length")sl_c4_interval_length_reduce(v,B,recorded)
        else sl_c4_inferential_binary(v,B,recorded,operation,truth)
    poisson_partial<-identical(ctx$plan$identity$blocks[[sid]]$streams[[m$inputs$y$actual$source$name]]$row_family,"Poisson")&&
        operation!="failure_rate"
    if(poisson_partial&&identical(result$status,"Available")&&operation%in%c("size","power")){
        result$descriptive_complete_cohort_rate<-result$value
        result$descriptive_denominator<-result$denominator
        result$status<-"Withheld"
        result$value<-NULL
        result$denominator<-NULL
        result$reason<-"unconditional_inference_not_total"
    }
    model<-if(identical(result$status,"Available")&&!poisson_partial)
        sl_inf_model_local(ctx,sid,m,p,rows)else NULL
    sl_inf_report_cell_local(list(evaluation=e$key,operation=operation,target=p$identity,port=p$port,
           population=e$population,declared=B,eligible=if(isTRUE(eligible))B else 0L,
           ineligible=if(identical(eligible,FALSE))B else 0L,
           unknown_eligibility=if(is.na(eligible))B else 0L,recorded=recorded,
           hypothesis_truth=truth,contributions=uses,model=model,
           population_status=if(poisson_partial)"unconditional_inference_not_total"else"scoped",
           uncertainty="NotRequested"),result)
}

sl_inf_dependent_local <- function(e,cells) {
    cell<-function(k)cells[[sl_key_token(k)]]
    if(e$form=="comparison"){
        a<-cell(e$operands[[1L]]);b<-cell(e$operands[[2L]])
        aa<-a$contributions;bb<-b$contributions
        for(n in c("unit","observation_sha256"))
            sl_w1b_need(identical(lapply(aa,"[[",n),lapply(bb,"[[",n)),
                "INFERENCE_PAIR_CUSTODY","exact same-unit and observation ordering required")
        sl_w1b_need(identical(a$target,b$target),"INFERENCE_PAIR_CUSTODY","same target instance required")
        active<-a$status=="Available"&&b$status=="Available"&&identical(a$denominator,b$denominator)
        value<-if(active)vapply(seq_along(aa),function(i)aa[[i]]$value-bb[[i]]$value,numeric(1))else NULL
        return(list(evaluation=e$key,operation="paired_inference",metric=a$operation,operands=e$operands,
            target=a$target,status=if(active)"Available"else if(a$status=="EmptyEligibleCohort"||b$status=="EmptyEligibleCohort")
                "EmptyEligibleCohort"else"Withheld",reason=if(active)NULL else"incomplete_paired_inference_cohort",
            denominator=if(active)a$denominator else NULL,value=if(active)mean(value)else NULL,
            contributions=if(active)Map(function(u,v,b)list(unit=u$unit,value=v,left=u$value,right=b$value),
                aa,value,bb)else list(),
            model=if(!is.null(a$model)&&!is.null(b$model)&&identical(a$model$basis,b$model$basis))
                list(left=a$model,right=b$model)else NULL,uncertainty="NotRequested"))
    }
    p<-cell(e$operand)
    z<-list(evaluation=e$key,operand=e$operand,point_status=p$status,status="Withheld",
        reason="point_unavailable",denominator=NULL,value=NULL,observed_zero_variation=NULL,
        population_zero_variance_established=FALSE,variance_convention="sample_variance_over_replication_count")
    if(!identical(p$status,"Available"))return(z)
    B<-p$denominator
    if(B<2L){z$status<-"InsufficientReplications";z$reason<-"sample_variance_requires_two_units";return(z)}
    if(is.null(p$model)){z$reason<-"inferential_replication_or_population_unestablished";return(z)}
    values<-vapply(p$contributions,function(x)x$value,numeric(1))
    paired<-p$operation=="paired_inference"
    length_metric<-identical(if(paired)p$metric else p$operation,"mean_interval_length")
    if(length_metric){
        keys<-vapply(p$contributions,function(x)sl_w1e4_hash(x$unit),character(1))
        premises<-setNames(rep(TRUE,4),c("fixed_iid_outer","finite_second_moment","population_regular","reference_compatible"))
        v<-sl_c4_regular_delta(list(values),keys,keys,"contribution","contribution",B,"identity",premises)
        if(v$status!="ConditionalNumericalPreviewAvailable"){z$reason<-v$reason;return(z)}
        z$value<-unname(v$mcse[[1L]])
    }else if(paired&&B<=24L){
        counts<-sl_c4_binary_pair_counts(vapply(p$contributions,function(x)x$left,numeric(1)),
            vapply(p$contributions,function(x)x$right,numeric(1)))
        z$value<-sl_c4_paired_binary_mcse(counts)$mcse
    }else if(paired){
        z$reason<-"paired_binary_count_scope_unqualified";return(z)
    }else z$value<-sl_c4_binary_rate_mcse(sum(values),B)
    z$status<-"ModelBasedMCSEAvailable";z$reason<-NULL;z$denominator<-B
    z$observed_zero_variation<-all(values==values[[1L]])
    z$model<-p$model
    z
}
