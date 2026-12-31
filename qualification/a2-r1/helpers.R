args <- commandArgs(TRUE)
root <- normalizePath(args[[1L]],mustWork=TRUE)
library(SimLang,lib.loc=normalizePath(args[[2L]],mustWork=TRUE))
ns <- asNamespace("SimLang")
f <- function(name)get(name,ns)
profile <- f("sl_installed_profile")()
fixtures <- file.path(root,"qualification","a2-r1")
out <- file.path(getwd(),"a2r1-evidence")
dir.create(out,showWarnings=FALSE)
checks <- 0L
check <- function(ok,...) {
    checks <<- checks+1L
    if(!isTRUE(ok))stop(sprintf("A2-R1 assertion %d failed: %s %s",checks,
        paste(deparse(substitute(ok)),collapse=" "),paste(...,collapse=" ")),call.=FALSE)
}
near <- function(x,y,tol=2e-12)
    check(length(x)==length(y)&&all(is.finite(x))&&all(abs(x-y)<=tol*pmax(1,abs(y))))
refuse <- function(expr,code) {
    e <- tryCatch(force(expr),error=identity)
    check(inherits(e,"error")&&identical(e$code,code),e$code,e$message)
}
policy <- function(s,u,obs,elem,prim,per,methods=u,shared=0)
    list(max_scenarios=s,max_units=u,max_streams=u,max_elements_per_unit=per,
        max_observations=obs,max_elements=elem,max_primitives=prim,max_methods=methods,
        max_shared=shared,max_fits=0,max_attempts=1,reserve_units=0)
value <- function(r)f("sl_c4_values")(r$outcome)
eval_native <- function(expr,env=list(),values=list(),dims=list())
    f("sl_e4_core")(expr,profile,env,values,"a2-r1-qualification",rc2=TRUE,dimensions=dims)
diagnostic <- function(r)
    if(r$status=="Diagnostic")r$outcome$code else if(r$status=="Unavailable")r$outcome$reasons[[1L]]$code else r$status
probe <- function(s,r=NULL)sl_validate(s,"a2-multivariate","r1","common_probability",resources=r)
disposition <- function(v)if(length(v$diagnostics))v$diagnostics[[1L]]$code else v$status
save_table <- function(x,name)write.table(x,file.path(out,name),sep="\t",row.names=FALSE,quote=FALSE)
done <- function(part)cat(sprintf("A2-R1 %s PASS; %d focused assertions\n",part,checks))
