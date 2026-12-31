root <- normalizePath(commandArgs(TRUE)[[1L]], mustWork=TRUE)
lib <- normalizePath(commandArgs(TRUE)[[2L]], mustWork=TRUE)
library(SimLang, lib.loc=lib)
ns <- asNamespace("SimLang")
f <- function(n) get(n,ns)
out <- file.path(getwd(),"a1r1-evidence")
dir.create(out,showWarnings=FALSE)
checks <- 0L
check <- function(ok, ...) {
    checks <<- checks+1L
    if(!isTRUE(ok))stop(sprintf("A1-R1 assertion %d failed: %s %s",checks,
        paste(deparse(substitute(ok)),collapse=" "),paste(...,collapse=" ")),call.=FALSE)
}
near <- function(x,y,tol=2e-11)check(length(x)==length(y)&&all(abs(x-y)<=tol*pmax(1,abs(y))))
refuse <- function(expr,code){
    e<-tryCatch(force(expr),error=identity)
    check(inherits(e,"error")&&identical(e$code,code),c(e$code,e$message))
}
passes <- function(suite)cat(sprintf("A1-R1 %s PASS; %d focused assertions\n",suite,checks))
write_evidence <- function(x,file)write.table(x,file.path(out,file),sep="\t",row.names=FALSE,quote=FALSE)
time_it <- function(phase,expr) {
    t<-system.time(x<-force(expr))
    line<-data.frame(phase=phase,user_seconds=t[["user.self"]],system_seconds=t[["sys.self"]],
        elapsed_seconds=t[["elapsed"]],object_bytes=as.double(object.size(x)))
    file<-file.path(out,"performance.tsv")
    write.table(line,file,sep="\t",append=file.exists(file),col.names=!file.exists(file),row.names=FALSE,quote=FALSE)
    x
}
policy <- function(scenarios,units,streams=units,obs=units,primitives=0,methods=2*units,shared=units,
    fits=0,attempts=1,reserve=0,per_unit=1)list(max_scenarios=scenarios,max_units=units,max_streams=streams,
        max_elements_per_unit=per_unit,max_observations=obs,max_elements=obs,max_primitives=primitives,
        max_methods=methods,max_shared=shared,max_fits=fits,max_attempts=attempts,reserve_units=reserve)
cap <- "common_probability"
namespace <- "a1r1-qualification"
revision <- "r1"
store <- "results/a1r1"
label <- "a1r1"
a1_original <- function()sl_read(file.path(root,"qualification","a1-r1","A1_EstimatorComparison.siml"))
raw_source <- function(text)charToRaw(enc2utf8(text))
replace_source <- function(s,from,to) {
    x<-enc2utf8(rawToChar(s))
    stopifnot(grepl(from,x,fixed=TRUE))
    raw_source(sub(from,to,x,fixed=TRUE))
}
fixture <- function(ls="[1, 2, 3, 4, 5]",R=5L,law="PointMass(location)",prefix=""){
    raw_source(paste0('method Average {\n    input v : ℝ\n    target T : ℝ\n    output point : Estimate(T) = v\n}\n',
        'method Transformed {\n    input v : ℝ\n    target T : ℝ\n    z = 0.5 * v\n    output point : Estimate(T) = z + 0.25\n}\n',
        'study RosterCheck {\n    aims { "Check one shared statistic per scientific unit." }\n',
        '    design { location : ℝ = ',ls,' }\n',
        '    generate {\n',prefix,'        X ~ ',law,' : 1\n        observe(X)\n    }\n',
        '    targets { T : ℝ = location }\n    operation Shared { output avg : ℝ = mean(X) }\n',
        '    method First = Average(v = Shared.avg, T = targets.T)\n',
        '    method Second = Transformed(v = Shared.avg, T = targets.T)\n',
        '    evaluate {\n        A = bias(First.point)\n        B = bias(Second.point)\n',
        '        Pair = paired_difference(B, A)\n        U = mcse(Pair)\n    }\n',
        '    replication {\n        seed = 18423\n        replicates = ',R,'\n    }\n}\n',
        'execute RosterCheck {\n    backend = serial\n    store = "results/a1r1"\n}\n',
        'report RosterCheck {\n    store = "results/a1r1"\n    snapshot = "a1r1"\n    table(A, B, Pair, U)\n}\n'))
}
validate <- function(s,resources=NULL)sl_validate(s,namespace,revision,cap,resources=resources)
valid <- function(s,resources){
    r<-validate(s,resources)
    check(r$status=="ProspectivePlanValidated",unlist(r$diagnostics))
    r$contract
}
refused <- function(s,resources,code){
    r<-validate(s,resources)
    check(r$status=="ContractRefused"&&identical(r$diagnostics[[1L]]$code,code),unlist(r$diagnostics))
}
context <- function(s,resources)f("sl_rc2_lifecycle_local")(s,namespace,revision,resources=resources)
public <- function(s)list(s,NULL,NULL,namespace,revision,cap,store,label)
