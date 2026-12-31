args <- commandArgs(TRUE)
stopifnot(length(args)==4L)
root <- normalizePath(args[[1L]])
retained <- normalizePath(args[[2L]])
out <- normalizePath(args[[3L]])
library(SimLang,lib.loc=normalizePath(args[[4L]]))
ns <- asNamespace("SimLang")
f <- function(n)get(n,ns)
sha <- function(path)digest::digest(file=path,algo="sha256",serialize=FALSE)
hash <- f("sl_w1e4_hash")
manifest <- sha(f("sl_installed_manifest")())
fixture_path <- file.path(root,"qualification/a4-r1/A4InferenceCustody.siml")
fixture <- sl_read(fixture_path)
policy <- list(max_scenarios=8,max_units=4,max_streams=4,max_elements_per_unit=40,
    max_observations=80,max_elements=160,max_primitives=0,max_methods=4,max_shared=0,
    max_fits=6,max_attempts=1,reserve_units=0,max_procedures=8)
public <- list(fixture,NULL,NULL,"a4-r1-custody","r1","common_probability",
    "results/a4-inference-custody","a4-inference-custody")
life <- function()do.call(f("sl_rc1_public_lifecycle_local"),
    list(fixture,NULL,NULL,"a4-r1-custody","r1",public[[7L]],public[[8L]],
        NULL,NULL,"common_probability",policy))
assertions <- 0L
check <- function(ok, label=deparse(substitute(ok))) {
    assertions <<- assertions+1L
    if(!isTRUE(ok))stop(sprintf("A4-R1 reporting assertion %d failed. %s",assertions,
        paste(label,collapse=" ")),call.=FALSE)
}
refuse <- function(expr,code) {
    err <- tryCatch(force(expr),error=identity)
    check(inherits(err,"error")&&identical(err$code,code),
        paste("expected",code,"observed",if(inherits(err,"error"))err$code else "accepted"))
    invisible(err)
}
put <- function(value,name)saveRDS(value,file.path(out,name),version=2)
write_tsv <- function(x,name)write.table(x,file.path(out,name),sep="\t",row.names=FALSE,quote=FALSE,na="")
inventory <- function(){
    files <- sort(list.files(retained,recursive=TRUE,full.names=TRUE,all.files=TRUE),method="radix")
    setNames(vapply(files,sha,character(1)),substring(files,nchar(retained)+2L))
}
seed <- function()get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
meter <- new.env(parent=emptyenv())
meter$blocked <- 0L
meter$projections <- 0L
begin_guard <- function(){
    for(n in c("sl_c5_event_run_local","sl_rc2_unit_local","sl_m1_unit_local",
        "sl_finite_graph_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_step",
        "sl_rc2_fit_from_state_local","sl_regression_host_local","sl_w3d3_fit_local"))
        suppressMessages(trace(n,where=ns,print=FALSE,tracer=quote({
            meter$blocked <- meter$blocked+1L
            stop("read-only reporting forbids scientific dispatch, sampling and fitting",call.=FALSE)
        })))
    suppressMessages(trace("sl_m1_realize_method_local",where=ns,print=FALSE,tracer=quote({
        if(is.null(retained_fits)){
            meter$blocked <- meter$blocked+1L
            stop("only pure projection from retained fit receipts is authorized",call.=FALSE)
        }
        meter$projections <- meter$projections+1L
    })))
}
write_work <- function(stage){
    write_tsv(data.frame(stage=stage,scientific_units=0L,scientific_attempts=0L,native_statistical_fits=0L,
        independent_optimizer_calls=0L,rng_transitions=0L,scientific_replays=0L,
        pure_retained_method_projections=meter$projections,blocked_boundary_entries=meter$blocked),
        paste0(stage,"-work.tsv"))
}
list_fields_unique <- function(x){
    if(!is.list(x))return(TRUE)
    !anyDuplicated(names(x))&&all(vapply(x,list_fields_unique,logical(1)))
}
