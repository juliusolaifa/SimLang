args <- commandArgs(TRUE)
stopifnot(length(args)==3L)
root <- normalizePath(args[[1L]])
evidence <- normalizePath(args[[2L]])
library(SimLang,lib.loc=normalizePath(args[[3L]]))
ns <- asNamespace("SimLang")
f <- function(n)get(n,ns)
sha <- function(p)digest::digest(file=p,algo="sha256",serialize=FALSE)
hash <- f("sl_w1e4_hash")
dir <- file.path(root,"qualification/a4-r1")
original_path <- file.path(root,"qualification/a4/A4_StatisticalInference.siml")
native <- sl_read(original_path)
fixture <- sl_read(file.path(dir,"A4InferenceCustody.siml"))
original_namespace <- "a4-statistical-inference"
fixture_namespace <- "a4-r1-custody"
policy <- function(deterministic=FALSE)list(max_scenarios=8,max_units=if(deterministic)4 else 32,
    max_streams=if(deterministic)4 else 32,max_elements_per_unit=if(deterministic)40 else 80,
    max_observations=if(deterministic)80 else 960,max_elements=if(deterministic)160 else 1920,
    max_primitives=if(deterministic)0 else 1440,max_methods=if(deterministic)4 else 32,max_shared=0,
    max_fits=if(deterministic)6 else 48,max_attempts=1,reserve_units=0,
    max_procedures=if(deterministic)8 else 64)
ctx <- function(deterministic=FALSE)
    f("sl_rc2_lifecycle_local")(if(deterministic)fixture else native,
        if(deterministic)fixture_namespace else original_namespace,"r1",resources=policy(deterministic))
count <- 0L
check <- function(ok,desc=deparse(substitute(ok))) {
    count <<- count+1L
    if(!isTRUE(ok))stop(sprintf("A4-R1 assertion %d failed. %s",count,paste(desc,collapse=" ")),call.=FALSE)
}
near <- function(a,b,tol=2e-8) {
    check(length(a)==length(b)&&all(is.finite(a))&&all(is.finite(b))&&
        all(abs(as.double(a)-as.double(b))<=tol*pmax(1,abs(as.double(b)))),
        paste("represented",paste(a,collapse=","),"reference",paste(b,collapse=",")))
}
refuse <- function(expr,code) {
    e <- tryCatch(force(expr),error=identity)
    check(inherits(e,"error")&&identical(e$code,code),
        paste("required",code,"observed",if(inherits(e,"error"))conditionMessage(e)else"accepted"))
}
put <- function(x,name)saveRDS(x,file.path(evidence,name))
write_tsv <- function(x,name)
    write.table(x,file.path(evidence,name),row.names=FALSE,quote=FALSE,sep="\t",na="")
no_optimizers <- function(also_native=TRUE) {
    for(n in c("lm","lm.fit","glm","glm.fit"))
        suppressMessages(trace(n,quote(stop("Unbudgeted optimizer entry",call.=FALSE)),
            where=asNamespace("stats"),print=FALSE))
    if(also_native)for(n in c("sl_regression_host_local","sl_w3d3_fit_local"))
        suppressMessages(trace(n,quote(stop("Unbudgeted native fit",call.=FALSE)),where=ns,print=FALSE))
}
no_dispatch <- function()for(n in c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_step"))
    suppressMessages(trace(n,quote(stop("Unbudgeted scientific dispatch",call.=FALSE)),where=ns,print=FALSE))
values <- function(r)f("sl_c4_values")(r$outcome)
check(packageVersion("SimLang")=="0.0.0.9211")
check(sha(original_path)=="3c9a739ed77a61c672107975e6fbed1d5a1ae8fe8d66b3498c016752b4ea573e")
