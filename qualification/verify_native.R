args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.4B assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
resolve<-function(s,rev="r1")fn("sl_c14b_resolve")(raw(s),profile,"c14b",rev,"S")
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-4a-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
module<-function(...)paste(...,sep="\n")
g<-paste(c("generate G {","input n : \u2115","input mu : \u211d","X ~ Normal(mu,1) : n","observe(X)","}"),collapse="\n")
m<-paste(c("method M {","input X : \u211d(n)","input n : \u2115","target T : \u211d","output est : Estimate(T) = mean(X)","}"),collapse="\n")
study<-function(ns="[20,50]",gen="G(n=context.n,mu=context.mu)",met="M(n=context.n,X=observed.X,T=targets.mean)")paste(c(
 "study S {",'aims { "Conditional template fixture." }',"design {",paste0("n : \u2115 = ",ns),
 "mu : \u211d = 0","public(n)","}",paste0("generate = ",gen),
 "targets {","mean : \u211d = mu","}",paste0("method A = ",met),
 "evaluate { rmse(A.est) }","replication {","seed = 2026","replicates = 2","}","}"),collapse="\n")
fixture<-function(ns="[20,50]",gen="G(n=context.n,mu=context.mu)",met="M(n=context.n,X=observed.X,T=targets.mean)",gg=g,mm=m)module(gg,mm,study(ns,gen,met))
src<-fixture();q<-resolve(src)
check(length(q$scenarios)==2L)
check(!q$runnable&&!q$authorization_granted&&!q$scientific_admission&&!q$dispatch_authorized)
check(identical(q$inventory$method_inputs[[1L]]$X$status,"unresolved"))
for(id in names(q$scenarios)){
    n<-as.integer(as.numeric(q$design$assignments[[id]]$n$literal));r<-q$scenarios[[id]]
    check(identical(r$observed$X$type$dimensions[[1L]]$value,n))
    check(identical(r$method_inputs[[1L]]$X$expected$dimensions[[1L]]$value,n))
    check(identical(r$method_inputs[[1L]]$X$status,"satisfied"))
    check(identical(r$method_inputs[[1L]]$n$status,"satisfied"))
    check(is.null(r$method_inputs[[1L]]$X$actual$value))
    check(identical(r$generator_inputs$mu$actual$source$request,"generator_context_candidate"))
    check(!r$realized_data&&!r$authorization_granted)
}
check(isTRUE(fn("sl_c14b_check")(q,raw(src),profile,"c14b","r1","S")))
for(n in c(0L,1L,2L,5L,20L,100L)){
    z<-resolve(fixture(ns=as.character(n)))
    r<-z$scenarios[[1L]]
    check(identical(r$observed$X$type$dimensions[[1L]]$value,n))
    check(identical(r$method_inputs[[1L]]$X$status,"satisfied"))
    check(identical(r$method_inputs[[1L]]$X$expected$dimensions[[1L]]$value,n))
}
# Shape determined by actual binding, not by formal spelling.
z<-resolve(fixture(ns="20",gen="G(n=7,mu=-1)",met="M(n=7,X=observed.X,T=targets.mean)"))
check(identical(z$scenarios[[1L]]$observed$X$type$dimensions[[1L]]$value,7L))
check(identical(z$scenarios[[1L]]$method_inputs[[1L]]$X$status,"satisfied"))
err(resolve(fixture(ns="20",gen="G(n=7,mu=0)")),"TEMPLATE_INPUT_SHAPE")
err(resolve(fixture(mm=sub("X : \u211d(n)","X : \u211d(n+1)",m,fixed=TRUE))),"TEMPLATE_INPUT_SHAPE")
err(resolve(fixture(mm=sub("X : \u211d(n)","X : \u211d",m,fixed=TRUE))),"TEMPLATE_INPUT_SHAPE")
err(resolve(fixture(mm=sub("X : \u211d(n)","X : \u211d(T)",m,fixed=TRUE))),"TEMPLATE_DIMENSION_SOURCE")
err(resolve(fixture(gen="G(n=-1,mu=0)")),"TEMPLATE_INPUT_TYPE")
err(resolve(fixture(gen="G(n=context.missing,mu=0)")),"TEMPLATE_SOURCE")
err(resolve(fixture(met="M(n=context.mu,X=observed.X,T=targets.mean)")),"TEMPLATE_SOURCE_PRIVATE")
err(resolve(fixture(met="M(n=context.n,X=observed.missing,T=targets.mean)")),"TEMPLATE_SOURCE")
# Empty designs still check source contracts, but do not invent a scenario.
z<-resolve(fixture(ns="[]"))
check(length(z$scenarios)==0L&&identical(z$inventory$method_inputs[[1L]]$X$status,"unresolved"))
err(resolve(fixture(ns="[]",met="M(n=context.n,X=observed.missing,T=targets.mean)")),"TEMPLATE_SOURCE")
err(resolve(fixture(ns="[]",met="M(n=context.mu,X=observed.X,T=targets.mean)")),"TEMPLATE_SOURCE_PRIVATE")
# Exact count outside the inherited dimension arithmetic budget stays unresolved.
z<-resolve(fixture(ns="1000000000"))
check(identical(z$scenarios[[1L]]$observed$X$type$dimensions[[1L]]$status,"unresolved"))
check(identical(z$scenarios[[1L]]$method_inputs[[1L]]$X$status,"unresolved"))
# Inline direct draw is also source-bound, no ambient observed value.
src0<-module(m,study(ns="5",gen="G"))
src0<-sub("generate = G","generate {\n X ~ Normal(mu,1) : n\n observe(X)\n}",src0,fixed=TRUE)
z<-resolve(src0)
check(identical(z$scenarios[[1L]]$method_inputs[[1L]]$X$status,"satisfied"))
# Type comparison independent controls, no arbitrary realized values.
cmp<-fn("sl_c14b_status");ty<-fn("sl_c_type")
check(identical(cmp(ty("PositiveInteger"),ty("Real")),"satisfied"))
check(identical(cmp(ty("Real"),ty("PositiveReal")),"unresolved"))
err(cmp(ty("Boolean"),ty("Real")),"TEMPLATE_INPUT_TYPE")
mut<-q;mut$scenarios[[1L]]$method_inputs[[1L]]$X$status<-"forged"
err(fn("sl_c14b_check")(mut,raw(src),profile,"c14b","r1","S"),"TEMPLATE_REPLAY")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.4B SCOPED NATIVE TEMPLATE INPUT TYPE PASS; %d focused assertions plus inherited C1.4A/C1.3/C1.2/C1.1; source-bound conditional scalar and direct-draw dependent dimensions, explicit public requests, unresolved and empty-design controls; no authorization, target instance or execution\n",k))
