args <- commandArgs(TRUE)
root <- normalizePath(args[[1L]],mustWork=TRUE)
out <- normalizePath(args[[2L]],mustWork=TRUE)
library(SimLang,lib.loc=normalizePath(args[[3L]],mustWork=TRUE))
ns <- asNamespace("SimLang")
f <- function(x)get(x,ns)
profile <- f("sl_installed_profile")()
hash <- f("sl_w1e4_hash")
sha <- function(path)digest::digest(file=path,algo="sha256",serialize=FALSE)
stopifnot(identical(as.character(packageVersion("SimLang")),"0.0.0.9209"),
    identical(sha(f("sl_installed_manifest")()),"fb895da30bfdf01fab3e0f09899f744aafa7952439d8ca4432be04f19ef24894"))
checks <- 0L
check <- function(x){
    checks <<- checks+1L
    if(!isTRUE(x))stop(paste("A3 assertion",checks,paste(deparse(substitute(x)),collapse=" ")),call.=FALSE)
}
near <- function(x,y,tol=2e-8)check(length(x)==length(y)&&all(is.finite(c(x,y)))&&
    all(abs(as.double(x)-as.double(y))<=tol*pmax(1,abs(y))))
code <- function(x)if(is.null(x$code))conditionMessage(x)else x$code
trap <- function(expr)tryCatch(force(expr),error=identity)
val <- function(r)f("sl_c4_values")(r$outcome)
rows <- list()
fits <- list()
gaussian_refs <- list()
method_fits <- 0L
ref_fits <- 0L
record <- function(id,scope,status,detail=""){
    rows[[length(rows)+1L]] <<- data.frame(id,scope,status,detail)
    cat(id,"|",status,"|",detail,"\n")
}
write_tab <- function(x,file)write.table(x,file.path(out,file),sep="\t",row.names=FALSE,quote=FALSE)
on.exit_report <- function(){
    if(length(rows))write_tab(do.call(rbind,rows),"STATIC_AND_SUPPLIED.tsv")
    if(length(fits))write_tab(do.call(rbind,fits),"FIT_CONTROL_ACCOUNTING.tsv")
    write_tab(data.frame(scientific_units=0L,response_observations=0L,rng_transitions=0L,
        scientific_method_evaluations=0L,scientific_fits=0L,supplied_trusted_boundary_calls=method_fits,
        independent_reference_fits=ref_fits),"COMPUTATIONAL_ACCOUNTING.tsv")
}
for(symbol in c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local",
    "sl_5b_step","sl_5b_open","sl_m1_admit_method_local"))
    suppressMessages(trace(symbol,where=ns,print=FALSE,tracer=quote(stop("A3 scientific execution forbidden"))))
suppressMessages(trace("sl_w3d3_fit_local",where=ns,print=FALSE,tracer=quote(method_fits <<- method_fits+1L)))
run_checks <- function(){
    registry <- f("sl_rc2_adapter_registry_local")()
    check(identical(registry$lm$formula,"y ~ x")&&identical(registry$poisson$formula,"y ~ x"))
    check(identical(registry$lm$coefficient,"x")&&identical(registry$poisson$coefficient,"x"))
    saveRDS(registry,file.path(out,"ADAPTER_REGISTRY.rds"))

    limits <- function(n,streams=3){
        list(max_scenarios=1,max_units=4,max_streams=streams*4,max_elements_per_unit=2*n+1,
            max_observations=4*(n+2),max_elements=4*(2*n+1),max_primitives=8*n,
            max_methods=4,max_shared=0,max_fits=4,max_attempts=1,reserve_units=0)
    }
    draft <- sl_read(file.path(root,"qualification/a3/A3_RegressionAndCountModel.siml"))
    parsed <- sl_parse_source(draft)
    check(identical(parsed$tree$tag,"module"))
    check(sum(vapply(parsed$tree$declarations,function(x)identical(x$tag,"study_declaration"),logical(1)))==1L)
    plan_limits <- list(max_scenarios=8,max_units=32,max_streams=32,max_elements_per_unit=80,
        max_observations=960,max_elements=1920,max_primitives=1440,max_methods=64,max_shared=0,
        max_fits=64,max_attempts=1,reserve_units=0)
    full <- trap(sl_compile(draft,"a3-regression-count","r1",capability="common_probability"))
    validation <- sl_validate(draft,"a3-regression-count","r1","common_probability",resources=plan_limits)
    saveRDS(list(compile=full,validate=validation),file.path(out,"WHOLE_STUDY_DIAGNOSTICS.rds"))
    check(!identical(validation$status,"ProspectivePlanValidated")&&!validation$dispatch_authorized)
    record("A3_WHOLE_STUDY","one eight-scenario source","Refused",
        paste(vapply(validation$diagnostics,function(x)paste(x$code,x$message),character(1)),collapse=" | "))

    ast <- function(s)sl_parse_source(charToRaw(s),mode="expression")$tree
    adapter <- function(s)f("sl_rc2_adapter_call_local")(ast(s),registry)
    coefficient <- function(s)f("sl_rc2_coefficient_local")(ast(s),list(fit=TRUE))
    for(id in c("lm","poisson")){
        form <- if(id=="lm")'stats::lm(RFormula("%s"), data = data(x, y))' else
            'stats::glm(RFormula("%s"), data = data(x, y), family = "poisson", link = "log")'
        check(identical(adapter(sprintf(form,"y ~ x"))$key,id))
        q <- trap(adapter(sprintf(form,"y ~ 1")))
        check(inherits(q,"error")&&identical(code(q),"RC2_ADAPTER_CONTRACT"))
        record(paste0(id,"_INTERCEPT_ONLY"),"required restricted formula","Refused",code(q))
    }
    check(identical(coefficient('coef(fit)["x"]')$name,"fit"))
    q <- trap(coefficient('coef(fit)["(Intercept)"]'))
    check(inherits(q,"error")&&identical(code(q),"RC2_COEFFICIENT_PORT"))
    record("INTERCEPT_EXTRACTION","required coefficient port","Refused",code(q))
    q <- trap(adapter('stats::glm(RFormula("y ~ x"), data = data(x, y), family = "poisson", link = "identity")'))
    check(inherits(q,"error")&&identical(code(q),"RC2_ADAPTER_CONFIGURATION"))
    record("INVALID_POISSON_LINK","negative static control","Rejected",code(q))

    reference_fit <- function(family,full,x,y){
        ref_fits <<- ref_fits+1L
        formula <- if(full)y~x else y~1
        data <- data.frame(x=x,y=y)
        if(family=="lm")return(stats::lm(formula,data=data,na.action=stats::na.fail,singular.ok=FALSE))
        stats::glm(formula,data=data,family=stats::poisson("log"),
            control=stats::glm.control(maxit=100L,epsilon=1e-13),singular.ok=FALSE)
    }
    documented <- function(id,fit,calls){
        fits[[length(fits)+1L]] <<- data.frame(id,native_fit_calls=calls,status=fit$status,
            reason=if(is.null(fit$reason))""else fit$reason,
            convergence=if(is.null(fit$diagnostics$converged))NA else fit$diagnostics$converged)
    }
    base_formula <- 'stats::%s(RFormula("y ~ x"), data = data(x, y)%s)'
    for(n in c(20L,40L))for(family in c("lm","poisson")){
        x <- rep(c(-1,1),each=n%/%2L)
        y <- if(family=="lm")0.5+0.5*x+rep(c(-0.25,0.25),n%/%2L)else
            rep(c(1,2),each=n%/%2L)+rep(c(0,2),n%/%2L)
        call <- sprintf(base_formula,if(family=="lm")"lm"else"glm",
            if(family=="lm")""else', family = "poisson", link = "log"')
        law <- if(family=="lm")"Normal(0.5 + U, 1)"else"Poisson(exp(0.5 + U))"
        fixture <- paste0('method FitMethod {
    input n : ℕ₊
    input x : ℝ(n)
    input y : ℝ(n)
    target slope : ℝ
    fit = ',call,'
    output point : Estimate(slope) = coef(fit)["x"]
}
study SuppliedPath {
    aims {
        "Exercise the existing adapter on supplied operands."
    }
    design {
        n : ℕ₊ = ',n,'
        beta1 : ℝ = 0.5
        public(n)
    }
    generate {
        x = vector([',paste(x,collapse=", "),'])
        U ~ PointMass(0)
        Y | U ~ ',law,' : n
        observe(x, Y)
    }
    targets {
        slope : ℝ = beta1
    }
    method Fit = FitMethod(n = context.n, x = observed.x, y = observed.Y, slope = targets.slope)
    evaluate {
        Bias = bias(Fit.point)
        MC = mcse(Bias)
    }
    replication {
        seed = 20260303
        replicates = 4
    }
}
execute SuppliedPath {
    backend = serial
    store = "results/a3-supplied"
}
report SuppliedPath {
    store = "results/a3-supplied"
    snapshot = "a3-supplied"
    table(Bias, MC)
}
')
        label <- paste0(family,"-",n)
        vector_source <- paste0("vector([",paste(x,collapse=", "),"])")
        if(n==20L&&family=="lm"){
            alias <- sl_validate(charToRaw(enc2utf8(fixture)),"a3-supplied","r1",
                "common_probability",resources=limits(n))
            check(!identical(alias$status,"ProspectivePlanValidated"))
            record("FIXED_ALIAS_RELEASE","native fixed covariate alias","Refused",
                paste(alias$diagnostics[[1L]]$code,alias$diagnostics[[1L]]$message))
        }
        fixture <- sub(paste0("x = ",vector_source),paste0("x ~ PointMass(",vector_source,")"),fixture,fixed=TRUE)
        source <- charToRaw(enc2utf8(fixture))
        writeLines(fixture,file.path(out,paste0("SUPPLIED-",label,".siml")),useBytes=TRUE)
        lifecycle <- f("sl_rc2_lifecycle_local")(source,"a3-supplied","r1",resources=limits(n))
        ctx <- lifecycle$context
        h <- ctx$plan$identity
        check(h$declared_units==4L&&!ctx$plan$dispatch_authorized)
        task <- f("sl_rc2_task_local")(ctx$plan,0L)
        columns <- c("x","Y")
        entries <- ctx$entries
        dims <- lapply(task$premises,function(a)f("sl_b_dim_binding")(a$type$domain,a$premise,TRUE))
        env <- lapply(task$premises,function(a)f("sl_c_binding")(a$type,authorized=TRUE))
        state <- lapply(task$premises,function(a)f("sl_e4_input")(a$outcome,a$type))
        for(name in names(task$streams))entries[[name]]$type <- task$streams[[name]]$type
        for(name in names(entries))if(entries[[name]]$form=="alias")
            entries[[name]]$type <- f("sl_c_resolve_extents_local")(entries[[name]]$type,dims)
        evaluate <- function(ast,env,store,id)f("sl_e4_core")(f("sl_5d_text")(ctx$text,ast),
            ctx$profile,env,store,id,rc2=TRUE,dimensions=dims)
        supplied <- list(x=x,U=0,Y=y)
        draw <- function(ast,entry,env,store){
            d <- evaluate(ast$law,env,store,"a3-supplied-law")
            check(identical(d$status,"Available"))
            check(identical(d$outcome$type$law,switch(ast$name,x="PointMass",U="PointMass",Y=if(family=="lm")"Normal"else"Poisson")))
            if(ast$name=="Y"){
                check(identical(unlist(entry$parents,use.names=FALSE),"U"))
                bits <- d$outcome$payload$rc2$parameters
                if(family=="lm")near(f("sl_a4_unhex")(bits$mean[[1L]]),0.5,0)else
                    near(f("sl_a4_unhex")(bits$rate[[1L]]),exp(0.5))
            }
            t <- entry$type
            r <- f("sl_a4_realize")(t,as.list(supplied[[ast$name]]),"native","supplied-not-sampled",if(t$kind=="array")f("sl_c4_shape")(t)else NULL)
            if(!identical(r$status,"Available"))stop(paste(ast$name,r$status,r$code,r$context$message))
            list(status="Available",parents=entry$parents,law=d,sample=NULL,result=f("sl_e4_input")(r,t))
        }
        walk <- f("sl_c7_generator_walk_local")(ctx$generation$body,entries,evaluate,draw,env, state)
        check(!walk$halt&&is.null(walk$records$Y$sample)&&is.null(walk$records$x$sample))
        near(val(walk$store$x),x,0)
        near(val(walk$store$Y),y,0)
        obs <- list(unit=task$unit,plan_id=task$plan_id,producer=h$generator,records=walk$records,
            observed=walk$store[columns],status="Available")
        supplied_receipt <- list(record=obs,sha256=hash(obs))
        key <- h$methods[[1L]]
        method <- ctx$verified$scenarios[[task$unit$scenario]]$methods[[f("sl_key_token")(key)]]
        session <- f("sl_rc2_method_session_local")(ctx,task,key,method,supplied_receipt,list())
        check(identical(sort(names(session$state$store)),c("n","x","y")))
        before <- method_fits
        fit <- f("sl_m1_realize_method_local")(ctx,task,key,NULL,supplied_receipt$sha256,TRUE,session=session)
        r <- fit$adapter_fits$fit$record
        check(method_fits==before+1L&&identical(r$fit$status,"Available")&&
            identical(r$observation_sha256,supplied_receipt$sha256)&&identical(r$invocation,key)&&
            identical(r$unit,task$unit)&&identical(r$plan_id,task$plan_id))
        check(identical(fit$outputs$point$record$result$proof$fit_sha256,fit$adapter_fits$fit$sha256))
        check(is.null(r$fit$standard_errors)&&is.null(r$fit$covariance))
        full_fit <- reference_fit(family,TRUE,x,y)
        rest_fit <- reference_fit(family,FALSE,x,y)
        closed <- if(family=="lm")c(mean(y),mean(x*y))else {
            gg <- log(as.double(tapply(y,x,mean)))
            c(mean(gg),diff(gg)/2)
        }
        restricted <- if(family=="lm")mean(y)else log(mean(y))
        near(stats::coef(full_fit),closed)
        near(stats::coef(rest_fit),restricted)
        near(vapply(r$fit$coefficient_bits,f("sl_a4_unhex"),numeric(1)),closed)
        near(val(fit$outputs$point$record$result),closed[[2L]])
        if(family=="lm"){
            full_se <- sqrt(sum((y-closed[[1L]]-closed[[2L]]*x)^2)/(n-2L)/n)
            rest_se <- sqrt(sum((y-restricted)^2)/(n-1L)/n)
        } else {
            sum_by_group <- as.double(tapply(y,x,sum))
            full_se <- sqrt(sum(1/sum_by_group))/2
            rest_se <- 1/sqrt(sum(y))
        }
        near(sqrt(diag(stats::vcov(full_fit))),rep(full_se,2),1e-6)
        near(sqrt(diag(stats::vcov(rest_fit))),rest_se,1e-6)
        documented(label,r$fit,1L)
        gaussian_refs[[length(gaussian_refs)+1L]] <- data.frame(family,n,
            full_intercept=closed[1L],full_slope=closed[2L],restricted_intercept=restricted,
            restricted_slope=0,full_intercept_se=full_se,full_slope_se=full_se,
            restricted_intercept_se=rest_se,restricted_slope_se=NA_real_)
        saveRDS(list(plan=ctx$plan,observation=supplied_receipt,fit=fit),file.path(out,paste0("SUPPLIED-",label,".rds")))
        record(paste0("SUPPLIED_",label),"reachable conditional-to-full-slope path","Passed",
            "supplied authenticated-shape projection; no scientific dispatch or admission")
        fake <- supplied_receipt
        fake$record$producer$revision <- "wrong"
        q <- trap(f("sl_rc2_method_session_local")(ctx,task,key,method,fake,list()))
        check(inherits(q,"error")&&identical(code(q),"RC2_OBSERVATION_CUSTODY"))
        q <- trap(f("sl_rc3_affine_model_local")(ctx,task$unit$scenario,
            method$ports$point$role$qualifiers$port))
        check(is.null(q))
        if(n==20L&&family=="lm"){
            mutate <- function(before,after)charToRaw(enc2utf8(sub(before,after,fixture,fixed=TRUE)))
            no_truth <- sl_validate(mutate("n = context.n, x", "n = context.beta1, x"),"a3-supplied","r1",
                "common_probability",resources=limits(n))
            check(!identical(no_truth$status,"ProspectivePlanValidated"))
            record("PRIVATE_COEFFICIENT_ACCESS","negative source control","Rejected",no_truth$diagnostics[[1L]]$code)
            bad_target <- sl_validate(mutate("slope : ℝ = beta1","slope : ℝ(2) = 1 + zero(2)"),
                "a3-supplied","r1","common_probability",resources=limits(n))
            check(identical(bad_target$diagnostics[[1L]]$code,"TEMPLATE_TARGET_CARRIER"))
            record("INCOMPATIBLE_COEFFICIENT_TARGET","negative source control","Rejected",bad_target$diagnostics[[1L]]$code)
            output <- 'output point : Estimate(slope) = coef(fit)["x"]'
            se <- sl_validate(mutate(output,paste0(output,'\n    output se : StandardError(slope) = standard_error(fit)["x"]')),
                "a3-supplied","r1","common_probability",resources=limits(n))
            check(identical(se$diagnostics[[1L]]$code,"TEMPLATE_BODY_REFERENCE"))
            record("NATIVE_ADAPTER_STANDARD_ERROR","required estimate-associated native output","Refused",se$diagnostics[[1L]]$code)
        }
    }
    write_tab(do.call(rbind,gaussian_refs),"SUPPLIED_REFERENCE_VALUES.tsv")

    do_fit <- f("sl_w3d3_fit_local")
    x <- rep(c(-1,1),each=10L)
    for(family in c("lm","poisson")){
        q <- do_fit(registry[[family]],rep(1,20L),rep(1,20L))
        check(identical(q$status,"TerminalScientificFailure")&&identical(q$reason,"rank_deficient_design"))
        documented(paste0(family,"-rank"),q,0L)
        q <- trap(do_fit(registry[[family]],x,c(rep(1,19L),NA_real_)))
        check(inherits(q,"error")&&identical(code(q),"REG_OBSERVED"))
        record(paste0(family,"_MALFORMED"),"negative supplied control","Rejected",code(q))
    }
    for(y in list(c(rep(1,19L),-1),c(rep(1,19L),1.5),c(rep(1,19L),4097))){
        q <- do_fit(registry$poisson,x,y)
        check(identical(q$status,"Unresolved")&&identical(q$reason,"glm_response_domain"))
        documented("poisson-invalid-count",q,0L)
    }
    for(case in list(zero_group=rep(c(0,2),each=10L),zero_total=rep(0,20L))){
        total <- tapply(case,x,sum)
        label <- if(sum(total)==0)"zero_total"else"zero_group"
        check(any(total==0))
        q <- do_fit(registry$poisson,x,case)
        documented(label,q,1L)
        saveRDS(q,file.path(out,paste0("POISSON-",label,".rds")))
        record(paste0("POISSON_",label),"mathematical finite MLE control",q$status,
            paste("No finite full-model MLE; adapter disposition",q$status,q$reason))
    }
    q <- f("sl_w3d3_disposition")("stats::glm",2L,FALSE,NULL,c("(Intercept)"=0,x=0),list(),NULL)
    check(identical(q$reason,"glm_iteration_nonconvergence"))
    q <- f("sl_w3d3_disposition")("stats::glm",2L,TRUE,NULL,c("(Intercept)"=0,x=0),list(),"error")
    check(identical(q$reason,"external_adapter_error"))
    record("NONCONVERGENCE_VS_EXCEPTION","supplied classifier controls","Distinguished",
        "glm_iteration_nonconvergence and external_adapter_error")
    for(text in c('Poisson(vector([1,2]))','IndependentPoisson(exp(vector([0,1])))','Normal(vector([1,2]), 1)')){
        q <- f("sl_e4_core")(text,profile,list(),list(),"a3-law-control",rc2=TRUE)
        check(!identical(q$status,"Available"))
        record(text,"required varying-mean law probes",q$status,
            if(!is.null(q$outcome$code))q$outcome$code else q$outcome$reasons[[1L]]$code)
    }
}
tryCatch(run_checks(),finally=on.exit_report())
cat("A3 gate diagnostics PASS;",checks,"assertions. Scientific dispatch NO-GO.\n")
