args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
nassert<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C2.3 assertion %d failed: %s",nassert+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);nassert<<-nassert+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c2-2-verify_native.R")),shQuote(root),shQuote(lib))),0L))
old<-new.env(parent=ns)
hashes<-c("arrays.R"="e8d5e3cbcfe73b7299ccbdb45e6dde3d0149abe5116ee053b0e14616adbfe028","array_composition.R"="a6a8a3857fa57a26301810c06b966818e2f6319a2afe5b9c9455db1c780e0d2e","statistical.R"="0c3060981ce0febef7a0f8e28cec8ea73d0695b2aa51973da61f9981f9e4fc62","statistical_composition.R"="a1497442a3bc20f89bf466a5cd2224c0fc53a74165c5aec49eb92b155b99e108")
for(p in names(hashes)){f<-file.path(root,"c2-3-reference",p);check(identical(digest::digest(file=f,algo="sha256",serialize=FALSE),unname(hashes[[p]])));sys.source(f,envir=old)}
reduce<-fn("sl_c2_reduce");profile<-fn("sl_installed_profile")()
array<-fn("sl_c4_evaluate");stat<-fn("sl_d4_evaluate");core<-fn("sl_e4_core")
ty<-fn("sl_c_type");dm<-fn("sl_c_dim");realize<-fn("sl_c4_realize");binding<-fn("sl_c4_binding")
decode<-function(r)fn("sl_c4_values")(r$outcome)
# Independent enumeration for bounded integer reductions, including empty identities.
for(n in 0:5)for(a in -3:3)for(b in -3:3){
 x<-if(n==0)numeric()else rep(c(a,b),length.out=n);e<-rep(TRUE,n)
 check(isTRUE(all.equal(reduce("sum",as.list(x),e)$value,sum(x),tolerance=0)))
 check(isTRUE(all.equal(reduce("product",as.list(x),e)$value,prod(x),tolerance=0)))
 check(isTRUE(reduce("sum",as.list(x),e)$exact)&&isTRUE(reduce("product",as.list(x),e)$exact))
}
check(reduce("sum",list(2^1023,2^1023),c(TRUE,TRUE))$code=="NONFINITE_REPRESENTATION")
check(reduce("product",list(2^-1000,2^-1000),c(TRUE,TRUE))$code=="NONZERO_UNDERFLOW")
check(!reduce("sum",list(1,2),c(FALSE,TRUE))$exact)
for(n in c(0L,1L,2L,7L,10000L)){
 t<-ty("Real",list(dm(n)));check(identical(fn("sl_c2_index_values")(t)$values,as.list(seq_len(n))))
}
check(tryCatch(fn("sl_c2_index_values")(ty("Real",list(dm(10001L)))),error=function(e)e$code)=="RESOURCE_SCOPE")
for(op in c("product","integrate","argmin","argmax"))check(identical(fn("sl_c2_binder_refusal")(op,list(binders=list(1))),"binder outside registered realization profile"))
check(identical(fn("sl_c2_binder_refusal")("sum",list(binders=list(1,2))),"nested binders outside profile"))
for(n in c(0L,1L,4L)){
 t<-ty("Real",list(dm(n)));x<-as.double(seq_len(n));env<-list(X=binding(t,TRUE));store<-list(X=realize(t,as.list(x),"native","X",n))
 check(store$X$status=="Available")
 for(s in c("sum(X)","product(X)","mean(X)")){
  r<-array(s,profile,env,store);check(identical(r,old$sl_c4_evaluate(s,profile,env,store)))
  if(s=="mean(X)"&&n==0L)check(r$status=="Diagnostic")else{
   check(r$status=="Available");expected<-switch(s,"sum(X)"=sum(x),"product(X)"=prod(x),"mean(X)"=mean(x));check(isTRUE(all.equal(decode(r),expected,tolerance=0)))
  }
 }
 # Binder domain and source order are validated in actual interpreters.
 for(s in c("indices(X)","sum(i, over = i, domain = indices(X))","product(i, over = i, domain = indices(X))","sum(i, over = i, domain = indices(i))")){
  r<-stat(s,profile,env,store);check(identical(r,old$sl_d4_evaluate(s,profile,env,store)))
  ast<-fn("sl_parse")(charToRaw(s),profile,"expression")$tree
  es<-fn("sl_e4_inputs")(env,store,profile)
  rr<-fn("sl_e4_statistical")(s,profile,env,es,"expression",ast)
  check(identical(rr,old$sl_e4_statistical(s,profile,env,es,"expression",ast)))
 }
 r<-stat("sum(i, over = i, domain = indices(X))",profile,env,store);check(r$status=="Available");check(isTRUE(all.equal(decode(r),sum(seq_len(n)),tolerance=0)))
 check(stat("product(i, over = i, domain = indices(X))",profile,env,store)$status=="Unavailable")
 check(stat("sum(i, over = i, domain = indices(i))",profile,env,store)$status=="Diagnostic")
}
# Analytic and finite support references, including exact zero-weight skipping.
cases<-c("expectation(x, over = x, law = Bernoulli(0.25))","probability(x == 1, over = x, law = Bernoulli(0.25))","expectation(x, over = x, law = PointMass(3))","expectation(x, over = x, law = Normal(2,3))","expectation(x ^ 2, over = x, law = Normal(2,3))","probability(x < 2, over = x, law = Normal(2,3))","expectation(1 / x, over = x, law = Bernoulli(1))")
expected<-c(.25,.25,3,2,7,.5,1)
for(i in seq_along(cases)){
 s<-cases[[i]];r<-stat(s,profile);check(identical(r,old$sl_d4_evaluate(s,profile)))
 check(r$status=="Available");check(isTRUE(all.equal(decode(r),expected[i],tolerance=0)))
 rr<-core(s,profile,list(),list(),"expression");check(rr$status=="Available");check(isTRUE(all.equal(decode(rr),expected[i],tolerance=0)))
}
check(stat("expectation(x, over = x, law = Poisson(2))",profile)$status=="Unavailable")
check(stat("expectation(1 / x, over = x, law = Bernoulli(0))",profile)$status=="Diagnostic")
# Internal fold refuses to evaluate an exact zero-weight support point.
body<-function(x){if(x==0)stop("zero weight body invoked");r<-array("2",profile);r}
f<-fn("sl_c2_binder_fold")(list(0,1),body,list(list(value=0,exact=TRUE),list(value=1,exact=TRUE)))
check(isTRUE(all.equal(f$total$value,2,tolerance=0))&&f$total$exact)
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C2.3 SCOPED NATIVE REDUCTIONS AND BINDERS PASS; %d focused assertions plus C2.2 inherited; ordered folds, finite domains, exact parent replay, analytic and finite support references, zero-weight and lexical refusal; no new binder or scientific admission\n",nassert))
