args <- commandArgs(TRUE)
root <- normalizePath(args[[1L]],mustWork=TRUE)
library(SimLang,lib.loc=normalizePath(args[[2L]],mustWork=TRUE))
ns <- asNamespace("SimLang")
f <- function(name)get(name,ns)
profile <- f("sl_installed_profile")()
fixture <- function(n)sl_read(file.path(root,"qualification/a3-r1",n))
source_a3 <- fixture("A3_RegressionAndCountModel.siml")
source_custody <- fixture("A3_RegressionDeterministic.siml")
policy <- function(custody=FALSE)list(max_scenarios=8,max_units=if(custody)4 else 32,
    max_streams=if(custody)4 else 32,max_elements_per_unit=if(custody)40 else 80,
    max_observations=if(custody)80 else 960,max_elements=if(custody)160 else 1920,
    max_primitives=if(custody)0 else 1440,max_methods=if(custody)8 else 64,
    max_shared=0,max_fits=if(custody)8 else 64,max_attempts=1,reserve_units=0)
out <- file.path(getwd(),"a3-r1-evidence")
dir.create(out,showWarnings=FALSE)
stage <- "setup"
checks <- 0L
check <- function(ok,...) {
    checks <<- checks+1L
    if(!isTRUE(ok))stop(sprintf("A3-R1 %s assertion %d failed: %s %s",stage,checks,
        paste(deparse(substitute(ok)),collapse=" "),paste(...,collapse=" ")),call.=FALSE)
}
near <- function(x,y,tol=2e-8)
    check(length(x)==length(y)&&all(is.finite(x))&&all(abs(x-y)<=tol*pmax(1,abs(y))),
        paste(x,collapse=","),paste(y,collapse=","))
refuse <- function(expr,code) {
    e <- tryCatch(force(expr),error=identity)
    check(inherits(e,"error")&&identical(e$code,code),e$code,e$message)
}
done <- function(){
    cat(sprintf("A3-R1 %s PASS; %d assertions\n",stage,checks))
    checks <<- 0L
}
write_tsv <- function(x,name)write.table(x,file.path(out,name),sep="\t",row.names=FALSE,quote=FALSE)
values <- function(r)f("sl_c4_values")(r$outcome)
hash <- f("sl_w1e4_hash")
ctx_make <- function(s=source_a3,custody=FALSE)
    f("sl_rc2_lifecycle_local")(s,if(custody)"a3-r1-custody"else"a3-regression","r1",
        resources=policy(custody))$context
edit <- function(s,old,new){
    t <- enc2utf8(rawToChar(s))
    stopifnot(grepl(old,t,fixed=TRUE))
    charToRaw(sub(old,new,t,fixed=TRUE))
}

# The guard records each boundary crossing before the work is attempted.
meter <- new.env()
meter$host <- 0L
meter$fit_boundary <- 0L
meter$independent <- 0L
meter$unit <- 0L
meter$method <- 0L
meter$draw <- 0L
meter$rows <- 0L
meter_fit <- function(host,boundary,independent){
    meter$limits <- c(host=host,fit_boundary=boundary,independent=independent)
    for(spec in list(c("sl_regression_host_local","host"),c("sl_rc2_fit_from_state_local","fit_boundary"))){
        code <- substitute(increment(FIELD),list(FIELD=spec[[2L]]))
        suppressMessages(trace(spec[[1L]],where=ns,print=FALSE,tracer=code))
    }
}
increment <- function(field){
    prev <- meter[[field]]
    check(prev < meter$limits[[field]],paste(field,"work ceiling"))
    meter[[field]] <- prev+1L
    cat(sprintf("WORK %s %s %d\n",stage,field,meter[[field]]))
}
budget_report <- function(){
    d <- data.frame(stage=stage,native_host_fits=meter$host,trusted_boundary_calls=meter$fit_boundary,
        independent_fits=meter$independent,unit_attempts=meter$unit,method_attempts=meter$method,
        draw_requests=meter$draw,response_rows=meter$rows,primitive_transitions=0L)
    print(d)
    write_tsv(d,paste0(stage,"-attempted-work.tsv"))
}
prevent <- function(names)
    for(n in names)suppressMessages(trace(n,where=ns,print=FALSE,
        tracer=quote(stop("unapproved qualification work",call.=FALSE))))

# Separate reference kernels and data construction. Never call package fit helpers.
reference_fit <- function(x,y,family,full){
    increment("independent")
    X <- if(full)cbind(1,x)else matrix(1,length(x),1L)
    if(family=="Normal"){
        r <- stats::lm.fit(X,y)
        stopifnot(length(r$coefficients)==ncol(X),r$rank==ncol(X))
        covariance <- sum(r$residuals^2)/r$df.residual*base::solve(crossprod(X))
    }else{
        r <- stats::glm.fit(X,y,family=stats::poisson(),control=stats::glm.control(epsilon=1e-12))
        stopifnot(isTRUE(r$converged))
        covariance <- base::solve(crossprod(X*sqrt(r$fitted.values)))
        expected <- if(full){
            lower <- sum(y[x==-1])
            upper <- sum(y[x==1])
            c((log(lower/sum(x==-1))+log(upper/sum(x==1)))/2,
                (log(upper/sum(x==1))-log(lower/sum(x==-1)))/2)
        }else log(mean(y))
        near(r$coefficients,expected)
        near(diag(covariance),if(full)rep((1/lower+1/upper)/4,2L)else 1/sum(y))
    }
    list(point=c(unname(r$coefficients),if(!full)0),se=sqrt(diag(covariance)))
}
