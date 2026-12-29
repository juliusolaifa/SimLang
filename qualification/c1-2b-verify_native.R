args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.2B assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s));make<-function(lines)paste(c("method M {",lines,"}"),collapse="\n")
resolve<-function(s,rev="r1",method="M")fn("sl_c12b_resolve")(raw(s),profile,"c12b",rev,method)
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-2a-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
src<-make(c("input x : PositiveReal","input y : Real","target T : Real",
 "a = x + x","b : Real = a - y","c : PositiveReal = b","d = log(c)",
 "output z : Estimate(T) = d"))
q<-resolve(src)
check(identical(names(q$inputs),c("x","y")))
check(identical(names(q$locals),c("a","b","c","d")))
check(identical(q$inputs$x$status,"unbound_input_premise"))
check(identical(q$locals$a$expression$type$domain,"PositiveReal"))
check(identical(q$locals$b$annotation$status,"satisfied"))
check(identical(q$locals$c$annotation$status,"unresolved"))
check(identical(q$locals$c$annotation$basis,"membership_obligation"))
check(identical(q$obligations$c$annotation,q$locals$c$annotation))
check(identical(q$locals$d$expression$type$domain,"Real"))
check(any(vapply(q$locals$d$expression$obligations,function(o)identical(o$code,"DOMAIN_PositiveReal")&&identical(o$status,"satisfied"),logical(1))))
check(identical(q$ports$z$status,"unresolved_port")&&identical(q$targets$T$status,"unbound_identity"))
check(all(vapply(q$locals,function(x)is.null(x$value)&&identical(x$owner,q$owner)&&identical(x$status,"conditional_static_binding"),logical(1))))
check(!q$scientific_ir&&!q$scientific_admission&&!q$runnable&&!q$dispatch_authorized)
check(isTRUE(fn("sl_c12b_check")(q,raw(src),profile,"c12b","r1","M")))
check(identical(q$source_sha256,digest::digest(raw(src),algo="sha256",serialize=FALSE)))
# Independent expected static types from registered expression rules.
cases<-list(c("1","PositiveInteger"),c("0","Natural"),c("0.5","PositiveReal"),
 c("true","Boolean"),c("1 + 2","PositiveReal"),c("2 - 3","Real"),
 c("2 / 3","Real"),c("2^2","PositiveReal"),c("sqrt(4)","NonnegativeReal"),
 c("exp(1)","PositiveReal"),c("1 < 2","Boolean"),c("not false","Boolean"))
for(v in cases){a<-resolve(make(paste("z =",v[1L])));check(identical(a$locals$z$expression$type$domain,v[2L]));check(is.null(a$locals$z$value))}
# Exact represented literal membership, and no propagation of fabricated values.
for(i in 1:20){a<-resolve(make(c(paste0("a : PositiveInteger = ",i),"b = a + 1")));check(identical(a$locals$a$annotation$status,"satisfied"));check(identical(a$locals$a$annotation$type$domain,"PositiveInteger"));check(is.null(a$locals$b$value))}
a<-resolve(make(c("input x : Real","a = log(x)","b = a + 1")))
check(any(vapply(a$obligations$a$expression,function(o)o$status=="unresolved",logical(1))))
check(identical(names(a$locals),c("a","b")))
b<-resolve(make("a = false and (log(-1) > 0)"))
check(any(vapply(b$obligations$a$expression,function(o)o$status=="violated"&&length(o$guards)>0L,logical(1))))
# Independent source order and formal declaration collection.
a<-resolve(make(c("a = x","input x : Real","b = a")))
check(identical(names(a$locals),c("a","b"))&&a$inputs$x$position==2L)
err(resolve(make(c("a = b","b = 1"))),"UNBOUND_NAME")
err(resolve(make(c("a = 1","a = 2"))),"DUPLICATE_LOCAL")
err(resolve(make(c("input a : Real","a = 1"))),"DUPLICATE_LOCAL")
err(resolve(make("a : Boolean = 1")),"LOCAL_TYPE")
err(resolve(make("a : PositiveReal = -1")),"LOCAL_DOMAIN")
err(resolve(make("a = log(-1)")),"LOCAL_DOMAIN")
err(resolve(make("a = 1/0")),"LOCAL_DOMAIN")
err(resolve(make(c("target T : Real","a = T"))),"UNBOUND_NAME")
err(resolve(make(c("output z : Real = 1","a = z"))),"UNBOUND_NAME")
err(resolve(make(c("input x : Real(2)","a = x"))),"LOCAL_PROFILE")
err(resolve(make("a = vector([1,2])")),"LOCAL_PROFILE")
bad<-q;bad$locals$c$annotation$status<-"satisfied"
err(fn("sl_c12b_check")(bad,raw(src),profile,"c12b","r1","M"),"LOCAL_REPLAY")
err(fn("sl_c12b_check")(q,raw(paste0(src,"\n")),profile,"c12b","r1","M"),"LOCAL_REPLAY")
err(fn("sl_c12b_check")(q,raw(src),profile,"c12b","r2","M"),"LOCAL_REPLAY")
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C1.2B SCOPED NATIVE STATIC LOCAL BINDING PASS; %d focused assertions plus inherited C1.2A/C1.1; conditional scalar premises, exact literal membership, retained unresolved and guarded obligations, immutable lexical scope and source replay; no scientific IR, realized values, admission or execution\n",k))
