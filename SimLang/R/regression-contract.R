# Closed regression configurations. The source selects a registry entry; it
# cannot supply an R formula, function, environment, weights or optimizer.
sl_regression_registry_local <- function(inference=FALSE) {
    fp <- function(f) sl_w1e4_hash(list(formals=paste(deparse(formals(f)),collapse="\n"),
        body=paste(deparse(body(f)),collapse="\n")))
    entries <- lapply(c("normal_full","normal_intercept","poisson_full","poisson_intercept"),function(key){
        full <- endsWith(key,"_full")
        gaussian <- startsWith(key,"normal_")
        list(key=if(inference)paste0(key,"_inference")else key,
            revision=if(inference)"regression-inference-r1"else"regression-r2",id=if(gaussian)"stats::lm"else"stats::glm",
            version=as.character(utils::packageVersion("stats")),family=if(gaussian)"gaussian"else"poisson",
            link=if(gaussian)"identity"else"log",formula=if(full)"y ~ x"else"y ~ 1",
            columns=list("x","y"),axes=list("intercept","slope"),
            estimated=if(full)list("intercept","slope")else list("intercept"),
            implementation=if(gaussian)list(lm=fp(stats::lm),kernel=fp(stats::lm.fit),
                summary=fp(get("summary.lm",asNamespace("stats"))))else
                list(glm=fp(stats::glm),kernel=fp(stats::glm.fit),family=fp(stats::poisson),
                    link=fp(stats::make.link),qr=fp(get("qr.default",baseenv())),
                    qr_R=fp(base::qr.R),inverse_information=fp(base::chol2inv)),
            options=list(na_action="na.fail",singular_ok=FALSE,maxit=50L,epsilon="1e-10"))
    })
    setNames(entries,vapply(entries,`[[`,character(1),"key"))
}

sl_regression_bind_local <- function(call,inputs,inference=FALSE) {
    need <- sl_c12a_need
    args <- call$arguments
    need(length(args)==3L && is.null(args[[1L]]$name) &&
        identical(lapply(args[2:3],`[[`,"name"),list("data","model")),
        "REGRESSION_CONTRACT","registered formula, data and model configuration required")
    f <- sl_b_ungroup(args[[1L]]$expression)
    d <- sl_b_ungroup(args[[2L]]$expression)
    selector <- sl_b_ungroup(args[[3L]]$expression)
    need(sl_f_call(f,"RFormula",1L)&&sl_f_call(d,"data",2L)&&
        all(vapply(c(f$arguments,d$arguments),function(a)is.null(a$name),logical(1))),
        "REGRESSION_CONTRACT","literal registered formula and positional observed columns required")
    form <- sl_b_ungroup(f$arguments[[1L]]$expression)
    columns <- lapply(d$arguments,function(a)sl_b_ungroup(a$expression))
    need(identical(form$tag,"string")&&form$value %in% c("y ~ x","y ~ 1")&&
        identical(lapply(columns,`[[`,"tag"),list("name","name"))&&
        identical(lapply(columns,`[[`,"name"),list("x","y")),
        "REGRESSION_CONTRACT","registered full or intercept-only formula on x and y required")
    need(selector$tag=="name"&&!is.null(inputs[[selector$name]])&&
        inputs[[selector$name]]$actual$source$form %in% c("context","literal"),
        "REGRESSION_FAMILY","model configuration must be a verified scalar premise")
    v <- inputs[[selector$name]]$actual$value
    full <- identical(form$value,"y ~ x")
    family <- if(is.null(v))"Normal"else sl_row_family(sl_f_integer(v))
    key <- paste0(if(family=="Normal")"normal"else"poisson",if(full)"_full"else"_intercept")
    if(inference)key<-paste0(key,"_inference")
    entry <- sl_regression_registry_local(inference)[[key]]
    list(key=key,entry_sha256=sl_w1e4_hash(entry),columns=columns,regression=TRUE,
        estimated=entry$estimated,selector=selector$name)
}

sl_regression_validity_local <- function(entry,x,y) {
    result <- function(status,reason=NULL)list(status=status,reason=reason)
    n <- length(x)
    if(!is.double(x)||!is.double(y)||!is.null(attributes(x))||!is.null(attributes(y))||
        n!=length(y)||n<3L||n>50000L||any(!is.finite(x))||any(!is.finite(y)))
        return(result("Invalid","regression_observed_carrier"))
    full <- identical(entry$formula,"y ~ x")
    if(entry$family=="poisson"&&any(y<0|y!=floor(y)))
        return(result("Invalid","poisson_response_domain"))
    if(full&&min(x)==max(x))return(result("TerminalScientificFailure","rank_deficient_design"))
    if(entry$family!="poisson")return(result("Available"))
    if(any(y>4096))return(result("Unresolved","poisson_response_numerical_scope"))
    positive <- y>0
    if(!any(positive)||full&&(!any(positive & x>min(x))||!any(positive & x<max(x))))
        return(result("TerminalScientificFailure","poisson_finite_mle_nonexistent"))
    result("Available")
}

sl_regression_se_local <- function(information,expected) {
    if(!is.matrix(information)||ncol(information)<2L||
        !identical(rownames(information),expected))return(NULL)
    setNames(as.double(information[,2L,drop=FALSE]),expected)
}

# Evaluate information at the final fitted means. The GLM object's stored
# QR reflects the weights used to compute its final iteration.
sl_regression_poisson_se_local <- function(design,means,expected) {
    if(!is.matrix(design)||ncol(design)!=length(expected)||length(means)!=nrow(design)||
        any(!is.finite(means)|means<=0))return(NULL)
    weighted <- design*sqrt(means)
    if(any(!is.finite(weighted)))return(NULL)
    q <- qr(weighted,tol=1e-7)
    if(q$rank!=ncol(design))return(NULL)
    variance <- diag(chol2inv(qr.R(q)))[order(q$pivot)]
    if(any(!is.finite(variance)|variance<=0))return(NULL)
    setNames(sqrt(variance),expected)
}

sl_regression_result_local <- function(entry,fit,warnings,error,design=NULL) {
    fail <- function(reason)list(status="Unresolved",reason=reason)
    if(!is.null(error))return(fail("external_adapter_error"))
    if(entry$family=="poisson"&&!isTRUE(fit$converged))return(fail("glm_iteration_nonconvergence"))
    if(length(warnings))return(fail("external_adapter_warning"))
    full <- identical(entry$formula,"y ~ x")
    expected <- c("(Intercept)",if(full)"x")
    co <- stats::coef(fit)
    if(!identical(names(co),expected)||any(!is.finite(co))||!identical(fit$rank,length(expected)))
        return(fail("regression_numerical_rank_or_coefficient"))
    info_warnings <- character()
    se <- tryCatch(withCallingHandlers(
        if(entry$family=="poisson")sl_regression_poisson_se_local(design,fit$fitted.values,expected)else
            sl_regression_se_local(summary(fit)$coefficients,expected),
        warning=function(w){
            info_warnings<<-c(info_warnings,conditionMessage(w))
            invokeRestart("muffleWarning")
        }),error=function(e)NULL)
    valid_se <- !length(info_warnings)&&length(se)==length(expected)&&
        identical(names(se),expected)&&all(is.finite(se)&se>0)
    list(status="Available",reason=NULL,
        coefficient_bits=as.list(setNames(vapply(c(unname(co),if(!full)0),sl_a4_hex,character(1)),
            unlist(entry$axes))),
        se_bits=if(valid_se)as.list(setNames(vapply(se,sl_a4_hex,character(1)),unlist(entry$estimated)))else NULL,
        se_reason=if(!valid_se)"regression_information_unavailable",
        se_warnings=as.list(info_warnings))
}

sl_regression_host_local <- function(entry,formula,data) {
    if(entry$family=="poisson")return(sl_rc2_glm_call_local(entry,formula,data))
    stats::lm(formula,data=data,method="qr",singular.ok=FALSE,na.action=stats::na.fail)
}

sl_regression_fit_local <- function(entry,x,y) {
    inference<-identical(entry$revision,"regression-inference-r1")
    sl_w1b_need(identical(entry,sl_regression_registry_local(inference)[[entry$key]]),
        "RC2_ADAPTER_REGISTRY","registered regression profile required")
    validity <- sl_regression_validity_local(entry,x,y)
    outcome <- validity
    warnings <- list()
    error <- NULL
    fit <- NULL
    host_attempted <- FALSE
    if(validity$status=="Available"){
        design <- if(entry$formula=="y ~ x")cbind(1,x)else matrix(1,length(x),1)
        if(qr(design,tol=1e-7)$rank!=ncol(design)){
            outcome <- list(status="Unresolved",reason="regression_numerical_rank")
        }else{
            formula <- stats::as.formula(entry$formula,env=baseenv())
            data <- data.frame(x=x,y=y)
            host_attempted <- TRUE
            fit <- tryCatch(withCallingHandlers(
                sl_regression_host_local(entry,formula,data),
                warning=function(w){warnings[[length(warnings)+1L]]<<-conditionMessage(w);invokeRestart("muffleWarning")}),
                error=function(e){error<<-conditionMessage(e);NULL})
            outcome <- sl_regression_result_local(entry,fit,warnings,error,design)
        }
    }
    if(inference)outcome$inference<-sl_inf_fit_evidence_local(entry,outcome,x,y,fit$rank,fit$df.residual)
    c(outcome,list(regression=TRUE,host_attempted=host_attempted,validity=validity,estimated=entry$estimated,
        diagnostics=list(converged=fit$converged,rank=fit$rank,warnings=warnings,error=error)))
}

sl_regression_projection_local <- function(fit,id,projection) {
    result <- fit$record$fit
    t <- projection$type
    values <- if(projection$kind=="coefficients")result$coefficient_bits else result$se_bits
    proof <- list(fit_sha256=fit$sha256,estimated=result$estimated)
    o <- if(identical(result$status,"Available")&&length(values))
        sl_a4_realize(t,unname(as.list(vapply(values,sl_a4_unhex,numeric(1)))),"native",id,sl_c4_shape(t))else
        sl_a4_unavailable(t,if(is.null(result$reason))"regression_information_unavailable"else result$reason,
            sl_a4_provenance(id,"trusted_regression"),"registered regression projection unavailable")
    sl_e4_record(o,exact=rep(FALSE,length(o$payload$items)),proof=proof,backend="R-trusted-regression-r2")
}

sl_regression_admit_local <- function(reg,method,outputs,fits) {
    points <- names(Filter(function(p)identical(p$role$role,"Estimate"),method$ports))
    admitted <- sl_rc1_admit_estimates_local(reg,outputs[points])
    for(n in names(outputs)){
        p <- method$ports[[n]]
        z <- p$projection
        if(is.null(z))next
        out <- outputs[[n]]
        row <- out$record
        f <- fits[[z$fit]]
        a <- method$locals[[z$fit]]$adapter
        fit <- f$record$fit
        id <- paste0("output:",n)
        sl_w1b_need(isTRUE(fit$regression)&&identical(f$sha256,sl_w1e4_hash(f$record))&&
            identical(f$record$entry_sha256,a$entry_sha256)&&identical(f$record$unit,row$unit)&&
            identical(sl_key_token(f$record$invocation),sl_key_token(row$port$producer))&&identical(f$record$plan_id,row$plan_id)&&
            identical(f$record$observation_sha256,row$observation_sha256)&&
            identical(fit$estimated,z$estimated)&&identical(row$result,sl_regression_projection_local(f,id,z)),
            "REGRESSION_FIT_CUSTODY","registered same-unit fit and exact projection required")
        layout <- list(axes=list("intercept","slope"),estimated=z$estimated,
            structurally_fixed=as.list(setdiff(c("intercept","slope"),unlist(z$estimated))))
        if(z$kind=="coefficients"){
            admitted[[n]]$fit_sha256 <- f$sha256
            admitted[[n]]$coefficient_layout <- layout
            admitted[[n]]$fit_status <- fit$status
            if(identical(fit$status,"TerminalScientificFailure"))
                admitted[[n]]$status <- "TerminalScientificFailure"
        }else{
            estimate <- row$role$qualifiers$estimator$output
            associated <- admitted[[estimate]]
            sl_w1b_need(!is.null(associated)&&identical(associated$fit_sha256,f$sha256),
                "REGRESSION_SE_ASSOCIATION","the same effective fit must supply point and SE")
            ok <- identical(associated$status,"Admitted")&&identical(row$status,"Available")
            admitted[[n]] <- list(role=row$role,port=row$port,unit=row$unit,
                status=if(ok)"Admitted"else"Withheld",
                reason=if(!ok)"estimator_or_model_standard_error_unavailable",
                represented_status=row$status,output_sha256=out$sha256,
                estimate_sha256=outputs[[estimate]]$sha256,fit_sha256=f$sha256,
                coefficient_layout=layout,
                association=sl_d_relation(reg,"se_association",associated$role,row$role),
                scope="model_based_statistical_standard_error")
        }
    }
    admitted[intersect(names(outputs),names(admitted))]
}

# Wholly fixed source inputs and one independent Normal response law suffice
# for the registered balanced design. Both fits use the same response basis.
sl_regression_mcse_model_local <- function(ctx,sid,port,m,p) {
    h <- ctx$plan$identity
    b <- h$blocks[[sid]]
    a <- m$locals[[p$projection$fit]]$adapter
    entry <- h$trusted_adapters[[a$key]]
    x_source <- m$inputs$x$actual$source
    y_source <- m$inputs$y$actual$source
    x_name <- x_source$name
    y_name <- y_source$name
    producer <- h$generator
    stream <- b$streams[[y_name]]
    if(!identical(entry$family,"gaussian")||!identical(entry$link,"identity")||
        !identical(sl_w1e4_hash(entry),a$entry_sha256)||length(b$streams)!=1L||
        !identical(stream$row_family,"Normal")||
        !identical(x_source$form,"observed")||!identical(y_source$form,"observed")||
        !identical(x_source$owner,producer)||!identical(y_source$owner,producer)||
        !identical(ctx$entries[[x_name]]$form,"alias"))return(NULL)
    access <- function(owner,kind,name){
        z <- ctx$verified$access[[sl_i3_path(sl_key_token(owner),kind,name)]]
        identical(z$status,"authorized")&&!isTRUE(z$access$oracle)
    }
    if(!all(vapply(c("x","y","model"),function(n)access(m$owner,"input",n),logical(1)))||
        !access(m$owner,"local",p$projection$fit)||!access(m$owner,"port",port$output)||
        !access(producer,"observed",x_name)||!access(producer,"observed",y_name))return(NULL)
    task <- sl_rc2_task_local(ctx$plan,b$first_slot)
    projected <- sl_rc2_generator_walk_local(ctx,task,function(...)list(result=NULL,sample=NULL))
    x <- projected$store[[x_name]]
    law <- projected$records[[y_name]]$law
    n <- stream$response_rows
    if(!sl_d4_exact(x)||!identical(law$status,"Available")||n<4L||n%%2L!=0L)return(NULL)
    design <- sl_c4_values(x$outcome)
    if(!identical(design,rep(c(-1,1),each=n/2L)))return(NULL)
    d <- law$outcome$payload$rc2
    variance <- lapply(d$rows,function(row)row$parameters$variance)
    if(!identical(d$family,"Normal")||length(variance)!=n||is.null(variance[[1L]])||
        !all(vapply(variance,identical,logical(1),variance[[1L]]))||
        !all(vapply(d$rows,function(row)all(unlist(row$evidence$variance$exact))&&
            all(unlist(row$evidence$mean$exact)),logical(1))))return(NULL)
    list(profile="affine_vector",basis=list(kind="independent_fixed_design_gaussian",
        producer=producer,component=y_name,design_component=x_name,scenario=sid,
        count=stream$count,sampler=stream$request_template$contract,law_sha256=sl_w1e4_hash(law$outcome),
        design_sha256=sl_w1e4_hash(x),row_steps=d$row_steps),
        fit=p$projection$fit,fit_entry=a$entry_sha256,shared=list(),
        slope=rbind(rep(1,n),if(entry$formula=="y ~ x")design else numeric(n)),
        offset=c(0,0),denominator=n,port=port,target=p$role$identity,axes=c("1","2"))
}

sl_regression_mcse_record_local <- function(ctx,r,m,sample,model) {
    b <- model$basis
    f <- m$adapter_fits[[model$fit]]
    out <- m$outputs[[model$port$output]]
    admission <- m$admission[[model$port$output]]
    task <- sl_rc2_task_local(ctx$plan,r$slot)
    identical(f$record$entry_sha256,model$fit_entry)&&
        identical(f$sha256,sl_w1e4_hash(f$record))&&
        identical(f$record$fit$status,"Available")&&
        identical(f$record$observation_sha256,r$observation$sha256)&&
        identical(f$record$unit,r$unit)&&
        identical(sl_key_token(f$record$invocation),sl_key_token(model$port$producer))&&
        identical(admission$status,"Admitted")&&identical(admission$fit_sha256,f$sha256)&&
        identical(admission$output_sha256,out$sha256)&&
        identical(sl_w1e4_hash(r$observation$record$observed[[b$design_component]]),b$design_sha256)&&
        identical(sl_w1e4_hash(sample$law$outcome),b$law_sha256)&&
        identical(sample$sample$row_steps,b$row_steps)&&
        identical(sample$sample$start$record,task$streams[[b$component]]$record)
}
