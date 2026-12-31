source(file.path(commandArgs(TRUE)[[1L]],"qualification/a3-r1/helpers.R"))
stage <- "Q2 retained numerical reconciliation"
prevent(c("sl_rc2_unit_local","sl_rc2_sample_local","sl_5b_step","sl_regression_host_local",
    "sl_w3d3_fit_local","sl_rc2_fit_from_state_local"))
meter$limits <- c(independent=1L)
on.exit_budget <- function()budget_report()
decode <- function(xs)vapply(xs,f("sl_a4_unhex"),numeric(1L))
retained <- function(path,profile,n){
    a <- readRDS(path)
    fit <- a$method$adapter_fits[[1L]]
    r <- fit$record
    check(identical(fit$sha256,hash(r))&&identical(r$unit,a$task$unit)&&
        identical(r$observation_sha256,a$observation$sha256)&&
        identical(a$observation$sha256,hash(a$observation$record))&&
        identical(r$fit$status,"Available")&&isTRUE(r$fit$host_attempted))
    y <- values(a$observation$record$observed$y)
    x <- values(a$observation$record$observed$x)
    check(length(y)==n&&length(x)==n&&identical(r$operands_sha256,hash(list(x,y))))
    check(identical(a$task$streams$y$row_family,profile))
    list(fit=fit,point=decode(r$fit$coefficient_bits),x=x,y=y,source_plan=r$plan_id)
}
run <- function(){
    on.exit(on.exit_budget())
    g <- retained(args[[3L]],"Normal",20L)
    check(identical(unname(g$point[[2L]]),0)&&is.null(g$fit$record$fit$se_bits))
    ref <- reference_fit(g$x,g$y,"Normal",FALSE)
    near(g$point,ref$point,2e-12)
    near(g$point,c(mean(g$y),0),0)
    # Analytic one-column dispersion from the retained coefficient and exact
    # supplied response. This yields no new native fit receipt.
    s <- sqrt(sum((g$y-g$point[[1L]])^2)/(length(g$y)*(length(g$y)-1L)))
    M <- matrix(c(g$point[[1L]],s),1L,dimnames=list("(Intercept)",c("Estimate","Std. Error")))
    gse <- f("sl_regression_se_local")(M,"(Intercept)")
    near(gse,ref$se,2e-15)
    p <- retained(args[[4L]],"Poisson",20L)
    X <- cbind(1,p$x)
    entry <- f("sl_regression_registry_local")()$poisson_full
    captured <- list(coefficients=setNames(unname(p$point),c("(Intercept)","x")),
        fitted.values=exp(drop(X%*%p$point)),rank=2L,converged=TRUE)
    corrected <- f("sl_regression_result_local")(entry,captured,list(),NULL,X)
    check(identical(corrected$status,"Available")&&identical(decode(corrected$coefficient_bits),p$point))
    group <- c(sum(p$y[p$x==-1]),sum(p$y[p$x==1]))
    analytic <- rep(sqrt(sum(1/group)/4),2L)
    near(decode(corrected$se_bits),analytic,2e-12)
    check(any(abs(decode(p$fit$record$fit$se_bits)-analytic)>2e-8))
    check(meter$independent==1L)
    saveRDS(list(gaussian=list(source_fit=g$fit,expected=ref,se=gse),
        poisson=list(source_fit=p$fit,corrected_information=corrected,reference_se=analytic),
        native_fit_count=0L,independent_fit_count=meter$independent),
        file.path(out,"Q2-retained-numerical-reconciliation.rds"))
    done()
}
run()
