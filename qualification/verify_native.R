args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.4A assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
bind<-function(s,rev="r1",study="S")fn("sl_c14a_bind")(raw(s),profile,"c14a",rev,study)
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-3f2-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
g<-paste(c("generate G {","input n : \u2115\u208a","input mu : \u211d","X ~ Normal(mu,1) : n","observe(X)","}"),collapse="\n")
m<-paste(c("method M {","input n : \u2115\u208a","input X : \u211d(n)","target T : \u211d","output est : Estimate(T) = mean(X)","}"),collapse="\n")
study<-function(gen="G(n=context.n,mu=context.mu)",method="M(n=context.n,X=observed.X,T=targets.mean)",second=TRUE,name="S")paste(c(
 paste0("study ",name," {"),'aims { "Template binding fixture." }',
 "design {","n : \u2115\u208a = [20,50]","mu : \u211d = 0","public(n)","}",
 paste0("generate = ",gen),"targets {","mean : \u211d = mu","other : \u211d = mu","}",
 paste0("method A = ",method),if(second)"method B = M(T=targets.other,X=observed.X,n=context.n)",
 "evaluate { rmse(A.est) }","replication {","seed = 2026","replicates = 2","}","}"),collapse="\n")
module<-function(...)paste(...,sep="\n")
src<-module(study(),g,m);q<-bind(src)
check(length(q$invocations)==3L)
reg<-q$declaration$index$registry
gg<-Filter(function(v)v$kind=="generator",q$invocations)[[1L]]
mm<-Filter(function(v)v$kind=="method",q$invocations)
aa<-mm[[1L]];bb<-mm[[2L]]
check(identical(gg$definition,fn("sl_key")("generator",fn("sl_i3_path")("c14a","module","G"),"r1")))
check(identical(names(gg$bindings),c("n","mu")))
check(identical(gg$bindings$mu$actual$namespace,"context")&&identical(gg$bindings$mu$actual$name,"mu"))
check(identical(names(aa$bindings),c("n","X","T"))&&identical(names(bb$bindings),c("n","X","T")))
check(identical(aa$definition,bb$definition)&&!identical(aa$owner,bb$owner))
check(!identical(aa$bindings$T$actual$key,bb$bindings$T$actual$key))
check(setequal(vapply(mm,function(v)fn("sl_reg_get")(reg,v$bindings$T$actual$key,"target")$payload$name,character(1)),c("mean","other")))
check(all(vapply(mm,function(v)identical(v$bindings$X$actual$namespace,"observed")&&identical(v$bindings$X$actual$name,"X"),logical(1))))
check(all(vapply(q$invocations,function(v)!v$typechecked&&!v$authorization_granted&&!v$target_instantiated&&!v$sharing_authorized,logical(1))))
check(!q$scientific_ir&&!q$scientific_admission&&!q$authorization_granted&&!q$runnable&&!q$dispatch_authorized)
check(isTRUE(fn("sl_c14a_check")(q,raw(src),profile,"c14a","r1","S")))
# All named permutations bind the same formal/actual associations.
perms<-list(c(1L,2L,3L),c(1L,3L,2L),c(2L,1L,3L),c(2L,3L,1L),c(3L,1L,2L),c(3L,2L,1L))
as0<-c("n=context.n","X=observed.X","T=targets.mean")
getA<-function(x)Filter(function(v)v$kind=="method",x$invocations)[[1L]]
base<-bind(module(g,m,study(second=FALSE)))
for(p in perms){
    z<-bind(module(m,study(method=paste0("M(",paste(as0[p],collapse=","),")"),second=FALSE),g))
    check(identical(getA(z)$bindings,getA(base)$bindings))
    check(identical(getA(z)$owner,getA(base)$owner)&&identical(getA(z)$definition,getA(base)$definition))
}
# Literal inputs and zero-requirement bare generator; no value proof inferred.
z<-bind(module(g,m,study(gen="G(n=20,mu=-1)",second=FALSE)))
check(all(vapply(Filter(function(v)v$kind=="generator",z$invocations)[[1L]]$bindings,function(b)b$actual$form=="literal",logical(1))))
g0<-"generate G {\n X ~ Normal(0,1) : 20\n observe(X)\n}"
z<-bind(module(g0,m,study(gen="G",second=FALSE)))
check(length(Filter(function(v)v$kind=="generator",z$invocations)[[1L]]$bindings)==0L)
# Structural errors refuse instead of silently matching names or using truth.
bad<-function(gen="G(n=context.n,mu=context.mu)",method="M(n=context.n,X=observed.X,T=targets.mean)")module(g,m,study(gen,method,FALSE))
err(bind(bad(gen="G")),"TEMPLATE_ARGUMENT")
err(bind(bad(gen="G(context.n,context.mu)")),"TEMPLATE_ARGUMENT")
err(bind(bad(gen="G(n=context.n)")),"TEMPLATE_ARGUMENT")
err(bind(bad(gen="G(n=context.n,mu=context.mu,z=1)")),"TEMPLATE_ARGUMENT")
err(bind(bad(gen="G(n=context.n,mu=targets.mean)")),"TEMPLATE_ROLE")
err(bind(bad(gen="G(n=observed.X,mu=0)")),"TEMPLATE_INPUT_PROFILE")
err(bind(bad(gen="G(n=n,mu=0)")),"TEMPLATE_INPUT_PROFILE")
err(bind(bad(method="M(n=context.n,X=observed.X,T=context.mu)")),"TEMPLATE_ROLE")
err(bind(bad(method="M(n=targets.mean,X=observed.X,T=targets.mean)")),"TEMPLATE_ROLE")
err(bind(bad(method="M(n=context.n,X=observed.X,T=targets.missing)")),"UNRESOLVED_NAME")
err(bind(bad(method="M(n=context.n,X=observed.X)")),"TEMPLATE_ARGUMENT")
err(bind(bad(method="M(context.n,observed.X,targets.mean)")),"TEMPLATE_ARGUMENT")
err(bind(bad(method="M(n=context.n,X=observed.X,T=targets.mean,z=1)")),"TEMPLATE_ARGUMENT")
err(bind(bad(method="M(n=context.n,X=X,T=targets.mean)")),"TEMPLATE_INPUT_PROFILE")
# Same-named formal input and target is ambiguous for named invocation.
amb<-sub("target T :","target n :",m,fixed=TRUE)
err(bind(module(g,amb,study(second=FALSE))),"TEMPLATE_SLOT")
# A projection is syntactic, not proof of its existence, type or grant.
z<-bind(bad(method="M(n=context.private,X=observed.missing,T=targets.mean)"))
check(identical(getA(z)$bindings$n$actual$status,"pending_source_type_and_authorization"))
check(!getA(z)$authorization_granted&&!getA(z)$typechecked)
mut<-q;mut$invocations[[1L]]$definition<-mut$invocations[[1L]]$owner
err(fn("sl_c14a_check")(mut,raw(src),profile,"c14a","r1","S"),"TEMPLATE_REPLAY")
err(fn("sl_c14a_check")(q,raw(src),profile,"c14a","r2","S"),"TEMPLATE_REPLAY")
err(fn("sl_c14a_check")(q,raw(paste0(src,"\n")),profile,"c14a","r1","S"),"TEMPLATE_REPLAY")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.4A SCOPED NATIVE TEMPLATE SLOT MATCHING PASS; %d focused assertions plus inherited C1.3/C1.2/C1.1; exact source-bound formal/actual association, distinct invocation keys, nominal target identity and refusal controls; dependent typing, source availability, authorization and execution pending\n",k))
