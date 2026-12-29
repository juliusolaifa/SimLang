args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.4C assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
resolve<-function(s,rev="r1")fn("sl_c14c_resolve")(raw(s),profile,"c14c",rev,"S")
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-4b-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
module<-function(...)paste(...,sep="\n")
g<-paste(c("generate G {","input n : \u2115\u208a","input mu : \u211d","X ~ Normal(mu,1) : n","observe(X)","}"),collapse="\n")
m<-paste(c("method M {","input X : \u211d(n)","input n : \u2115\u208a","target T : \u211d","a = mean(X)","output est : Estimate(T) = a","}"),collapse="\n")
study<-function(ns="[20,50]",ts=c("mean : \u211d = mu","other : \u211d = mu"),t2="other")paste(c(
 "study S {",'aims { "Target and port identity fixture." }',"design {",paste0("n : \u2115\u208a = ",ns),
 "mu : \u211d = [0,1]","public(n)","}","generate = G(n=context.n,mu=context.mu)",
 "targets {",ts,"}","method A = M(n=context.n,X=observed.X,T=targets.mean)",
 paste0("method B = M(T=targets.",t2,",X=observed.X,n=context.n)"),
 "evaluate { rmse(A.est) }","replication {","seed = 2026","replicates = 2","}","}"),collapse="\n")
fixture<-function(ns="[20,50]",mm=m,ts=c("mean : \u211d = mu","other : \u211d = mu"),t2="other")module(g,mm,study(ns,ts,t2))
src<-fixture();q<-resolve(src);reg<-q$registry
check(length(q$scenarios)==4L&&length(q$target_contracts)==2L)
check(isTRUE(fn("sl_reg_check")(reg)))
check(!q$runnable&&!q$scientific_admission&&!q$authorization_granted&&!q$dispatch_authorized)
check(all(vapply(q$inventory,function(v)is.null(v$ports$est$role),logical(1))))
for(id in names(q$scenarios)){
    z<-q$scenarios[[id]];row<-q$inputs$design$assignments[[id]]
    a<-z$methods[[1L]];b<-z$methods[[2L]]
    x<-a$ports$est$role;y<-b$ports$est$role
    check(identical(x$schema,"SimLang-I3D-role-v0.1")&&identical(x$role,"Estimate"))
    check(identical(x$identity$scope$scenario,id)&&identical(y$identity$scope$scenario,id))
    check(identical(x$identity$context$mu$exact,fn("sl_i3_canonical")(row$mu$exact)))
    check(identical(names(x$identity$context$mu$exact),c("digits","exponent","sign")))
    check(identical(names(row$mu$exact),c("sign","digits","exponent")))
    check(all(vapply(c("sign","digits","exponent"),function(n)
        identical(x$identity$context$mu$exact[[n]],row$mu$exact[[n]]),logical(1))))
    altered<-row$mu$exact;altered$digits<-if(altered$digits=="0")"1"else"0"
    check(!identical(x$identity$context$mu$exact,fn("sl_i3_canonical")(altered)))
    check(identical(x$identity$context,y$identity$context)&&!identical(x$identity,y$identity))
    # Registry keys and canonical role maps differ in field order only.
    check(identical(fn("sl_key_check")(x$qualifiers$port$producer),a$owner)&&
          identical(fn("sl_key_check")(y$qualifiers$port$producer),b$owner))
    check(identical(names(x$qualifiers$port$producer),c("id","kind","revision"))&&
          identical(names(a$owner),c("kind","id","revision")))
    check(all(vapply(c("kind","id","revision"),function(n)
          identical(x$qualifiers$port$producer[[n]],a$owner[[n]])&&
          identical(y$qualifiers$port$producer[[n]],b$owner[[n]]),logical(1))))
    check(!identical(fn("sl_key_check")(x$qualifiers$port$producer),b$owner))
    check(identical(fn("sl_key_token")(x$qualifiers$port$producer),fn("sl_key_token")(a$owner)))
    check(!identical(x$qualifiers$port,y$qualifiers$port)&&identical(a$definition,b$definition))
    check(identical(x$carrier,fn("sl_c_type")("Real"))&&isTRUE(fn("sl_d_role_check")(reg,x)))
    check(isTRUE(fn("sl_d_role_check")(reg,y)))
    check(is.null(a$ports$est$value)&&!a$ports$est$admitted&&!a$authorization_granted)
    check(!z$realized_data&&!z$reference_admitted)
}
check(isTRUE(fn("sl_c14c_check")(q,raw(src),profile,"c14c","r1","S")))
# Same target identity, distinct invocation ports; separate scope even
# when two scenarios have identical relevant scalar context.
z<-resolve(fixture(t2="mean"))
for(r in z$scenarios){
    a<-r$methods[[1L]]$ports$est$role;b<-r$methods[[2L]]$ports$est$role
    check(identical(a$identity,b$identity)&&!identical(a$qualifiers$port,b$qualifiers$port))
}
ids<-lapply(z$scenarios,function(r)r$methods[[1L]]$ports$est$role$identity)
check(length(unique(ids))==4L)
# Explicit role constructor and scientific relation independently enforce
# identity alignment rather than coincident target values.
a<-q$scenarios[[1L]]$methods[[1L]]$ports$est$role
b<-q$scenarios[[1L]]$methods[[2L]]$ports$est$role
truth<-fn("sl_d_role")(reg,"Truth",b$identity,b$carrier)
ref<-fn("sl_d_reference")(reg,b$identity,"Exact","fixture","conditional")
err(fn("sl_d_relation")(reg,"error",a,truth,ref),"TARGET_ALIGNMENT")
z<-resolve(fixture(ts=c("mean : \u211d = 2","other : \u211d = 2")))
check(identical(z$scenarios[[1L]]$methods[[1L]]$ports$est$role$identity$context,list()))
z<-resolve(fixture(ns="[]"))
check(length(z$scenarios)==0L&&all(vapply(z$inventory,function(v)is.null(v$ports$est$role),logical(1))))
err(resolve(fixture(mm=sub("target T : \u211d","target T : \u2115",m,fixed=TRUE))),"TEMPLATE_TARGET_CARRIER")
err(resolve(fixture(mm=sub("Estimate(T)","Estimate(U)",m,fixed=TRUE))),"TEMPLATE_PORT_TARGET")
err(resolve(fixture(mm=sub("Estimate(T)","ConfidenceSet(T)",m,fixed=TRUE))),"TEMPLATE_PORT_PROFILE")
err(resolve(fixture(mm=sub("a = mean(X)","a = T",m,fixed=TRUE))),"TEMPLATE_BODY_REFERENCE")
err(resolve(fixture(mm=sub("a = mean(X)","a = mu",m,fixed=TRUE))),"TEMPLATE_BODY_REFERENCE")
err(resolve(fixture(mm=sub("a = mean(X)","a = targets.mean",m,fixed=TRUE))),"TEMPLATE_TARGET_VALUE")
err(resolve(fixture(mm=sub("a = mean(X)","a = true",m,fixed=TRUE))),"TEMPLATE_PORT_CARRIER")
err(resolve(fixture(ns="[]",mm=sub("Estimate(T)","Estimate(U)",m,fixed=TRUE))),"TEMPLATE_PORT_TARGET")
err(resolve(fixture(ts=c("mean : \u211d = X","other : \u211d = mu"))),"TEMPLATE_TARGET_SOURCE")
err(resolve(fixture(ts=c("mean : \u211d = mu+1","other : \u211d = mu"))),"TEMPLATE_TARGET_PROFILE")
mut<-q;mut$scenarios[[1L]]$methods[[1L]]$ports$est$role$identity<-b$identity
err(fn("sl_c14c_check")(mut,raw(src),profile,"c14c","r1","S"),"TEMPLATE_REPLAY")
err(fn("sl_c14c_check")(q,raw(src),profile,"c14c","r2","S"),"TEMPLATE_REPLAY")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.4C SCOPED NATIVE TARGET PORT CONTRACT PASS; %d focused assertions plus inherited C1.4B/A C1.3/C1.2/C1.1; I3D scalar scenario target identity, reusable Estimate port candidates, nominal separation and source replay; no reference admission, authorization or execution\n",k))
