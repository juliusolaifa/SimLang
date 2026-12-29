args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
nassert<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C2.7 assertion %d failed: %s",nassert+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);nassert<<-nassert+1L}
err<-function(x,code)check(identical(tryCatch(force(x),error=function(e)e$code),code))
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
run<-function(f)check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
run("c2-6-verify_native.R")
old<-new.env(parent=ns)
hashes<-c("w3b-contracts.R"="9092373059e37e7aa92d50af4c9cbe9e14d62d39a87f3e20f15aa0a17990a012","w3b-realization.R"="b638ab6fd8f5b3494acfbed001871e71e26e45b0e78285f2d69446dca74d67bf","w3d-adapters.R"="10b6df7a690048485c7d0cad03b0fd9d57459d3b4919b8b6caccf5195d70bb9f")
for(p in names(hashes)){f<-file.path(root,"c2-7-reference",p);check(identical(digest::digest(file=f,algo="sha256",serialize=FALSE),unname(hashes[[p]])));sys.source(f,envir=old)}
reg<-fn("sl_c2_algorithm_registry");lookup<-fn("sl_c2_algorithm_profile");evidence<-fn("sl_c2_algorithm_evidence")
r<-reg();check(identical(names(r),c("quadratic","ols","robust")))
for(id in names(r)){
 p<-lookup(id);e<-evidence(id);check(identical(p,r[[id]]));check(!p$dispatch_authorized&&!p$scientific_admission)
 check(identical(e,list(profile=p$id,evidence=p$evidence,globality=p$globality,dispatch_authorized=FALSE,scientific_admission=FALSE)))
 err(lookup(id,"r2"),"ALGORITHM_PROFILE")
}
for(id in c("integrate","argmax","general_argmin","optim","arbitrary_R"))err(lookup(id),"ALGORITHM_PROFILE")
check(lookup("quadratic")$globality=="mathematical_singleton_only")
check(all(vapply(r[c("ols","robust")],function(p)p$globality=="not_certified_by_adapter",logical(1))))
profile<-fn("sl_installed_profile")()
s<-sl_read(file.path(root,"wave3","QuadraticOptimization.study.siml"))
p<-fn("sl_w3b1_contracts")(s,profile,"wave3","r1");check(identical(p,old$sl_w3b1_contracts(s,profile,"wave3","r1")))
for(i in seq_along(p$scenarios)){
 sc<-p$scenarios[[i]];n<-sc$count
 for(j in 1:3){
  x<-as.double((seq_len(n)*7L+j*11L)%%31L-15L)/8
  a<-fn("sl_w3b2_realize_local")(p,sc$id,as.integer(j),x)
  check(identical(a,old$sl_w3b2_realize_local(p,sc$id,as.integer(j),x)))
  check(a$record$minimizer$cardinality==1L&&!a$record$scientific_admission&&!a$record$dispatch_authorized)
  check(identical(a$record$selection$bits,fn("sl_a4_hex")(sum(x)/n)))
 }
}
bad<-p;bad$minimizer$theorem<-"unregistered";err(fn("sl_w3b2_realize_local")(bad,p$scenarios[[1]]$id,1L,rep(0,p$scenarios[[1]]$count)),"QUAD_THEOREM")
registry<-fn("sl_w3d3_registry")();check(identical(registry,old$sl_w3d3_registry()))
for(e in registry$identity$entries){
 for(n in c(10L,20L,50L)){
  x<-seq(-2,2,length.out=n);y<-2*x+sin(seq_len(n)*1.71)+.15*cos(seq_len(n)*.23)
  a<-fn("sl_w3d3_fit_local")(e,x,y);check(identical(a,old$sl_w3d3_fit_local(e,x,y)))
  check(!a$dispatch_authorized&&!a$scientific_admission)
  if(e$id=="stats::lm")check(isTRUE(all.equal(fn("sl_a4_unhex")(a$estimate_bits),sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2),tolerance=1e-10)))
 }
}
# Replay existing independent and source-bound specialized qualification suites.
run("w3b2-verify_native.R");run("w3d3-verify_native.R")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C2.7 SCOPED NATIVE NUMERICAL ALGORITHMS AND ADAPTERS PASS; %d focused assertions plus C2.6, W3B2 and W3D3 inherited; exact parent contract and fit replay, algorithm scope refusal, separate mathematical singleton and iterative convergence evidence; no generic optimizer, integration, or admission\n",nassert))
