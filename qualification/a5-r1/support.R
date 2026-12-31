args<-commandArgs(TRUE)
stopifnot(length(args)==4L)
root<-normalizePath(args[[1L]])
evidence<-normalizePath(args[[2L]])
library(SimLang,lib.loc=normalizePath(args[[3L]]))
prior<-normalizePath(args[[4L]])
ns<-asNamespace("SimLang")
get_internal<-function(name)get(name,envir=ns,inherits=FALSE)
hash<-get_internal("sl_w1e4_hash")
sha<-function(path)digest::digest(file=path,algo="sha256",serialize=FALSE)
profile<-"certified_scalar_r1"
numerical_profile<-get_internal("sl_installed_profile")()
a5<-sl_read(file.path(root,"qualification/a5/A5_ConditionalFailureAware.siml"))
a5_limits<-list(max_scenarios=8,max_units=32,max_streams=64,max_elements_per_unit=11,
    max_observations=272,max_elements=272,max_primitives=304,max_methods=96,max_shared=32,
    max_fits=0,max_attempts=1,reserve_units=0)
checks<-0L
work<-new.env()
for(n in c("units","attempts","completed","values","parents","responses","shared","methods",
    "fits","optimizers","rng","replays","supplied","blocked"))work[[n]]<-0L
verify<-function(ok,label=deparse(substitute(ok))) {
    if(!isTRUE(ok))stop(paste("A5-R1 assertion",checks+1L,paste(label,collapse=" ")),call.=FALSE)
    checks<<-checks+1L
}
approx<-function(x,y,tol=2e-13) {
    verify(length(x)==length(y)&&all(is.finite(x))&&all(is.finite(y))&&
        all(abs(x-y)<=tol*pmax(1,abs(y))),paste("independent numerical parity",
            paste(x,collapse=","),paste(y,collapse=",")))
}
refuse<-function(expr,code) {
    result<-tryCatch(force(expr),error=identity)
    verify(inherits(result,"error")&&identical(result[["code"]],code),paste("refusal",code))
}
write_tsv<-function(x,name)write.table(x,file.path(evidence,name),sep="\t",quote=FALSE,row.names=FALSE,na="")
save_evidence<-function(x,name)saveRDS(x,file.path(evidence,name))
account<-function(stage) {
    data<-as.list(work)
    write_tsv(as.data.frame(c(list(stage=stage,assertions=checks),data[sort(names(data))])),
        paste0(stage,"-accounting.tsv"))
}
guard<-function(names)for(n in names)suppressMessages(trace(n,
    quote({work[["blocked"]]<-work[["blocked"]]+1L;stop("unapproved computational path",call.=FALSE)}),
    where=ns,print=FALSE))
names_unique<-function(x) {
    if(is.list(x)){
        verify(is.null(names(x))||!anyDuplicated(names(x)))
        for(y in x)names_unique(y)
    }
}
value<-function(r)get_internal("sl_c4_values")(r[["outcome"]])
make_lifecycle<-function(source,namespace,limits=a5_limits,selector=profile)
    get_internal("sl_rc2_lifecycle_local")(source,namespace,"r1",resources=limits,evaluation_profile=selector)
text_bytes<-function(x)charToRaw(enc2utf8(x))
assert_true_or_explain<-function(view,expected) {
    verify(identical(view[["status"]],expected),
        paste(expected,paste(capture.output(str(view[["diagnostics"]])),collapse=" ")))
}
