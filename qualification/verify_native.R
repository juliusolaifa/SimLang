args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C3.7 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
run<-function(f)check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
# Target only changed adapter path. C3.6 full inherited run already passed.
run("w3d3-verify_native.R")
old<-new.env(parent=ns);p0<-file.path(root,"c3-7-reference","w3d-adapters.R")
check(identical(readLines(file.path(root,"c3-7-reference","SHA256SUMS")),paste(digest::digest(file=p0,algo="sha256",serialize=FALSE),"w3d-adapters.R",sep="  ")))
sys.source(p0,old)
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
profile<-fn("sl_installed_profile")();source<-sl_read(file.path(root,"wave3","RegressionComparison.study.siml"))
p<-fn("sl_w3d1_contracts")(source,profile,"wave3","r1")
reg<-fn("sl_w3d3_registry")();check(identical(reg,old$sl_w3d3_registry()))
discover<-fn("sl_c3_external_profiles");a<-discover(reg)
check(length(a)==2L)
for(i in seq_along(a)){
 e<-reg$identity$entries[[i]]
 check(identical(a[[i]]$entry,e)&&identical(a[[i]]$registry_id,reg$registry_id))
 check(identical(a[[i]]$dependency_fingerprint,fn("sl_w1e4_hash")(e)))
 check(!a[[i]]$arbitrary_host_evaluation&&!a[[i]]$scientific_admission&&!a[[i]]$dispatch_authorized)
}
for(field in c("version","formula","coefficient","options","implementation")){
 bad<-reg;bad$identity$entries[[2L]][[field]]<-"forged";bad$registry_id<-fn("sl_w1e4_hash")(bad$identity)
 check(err(discover(bad)))
}
info<-fn("sl_d_derive")(p$policy,lapply(p$observed_tokens,function(t)fn("sl_d_information")(p$policy,t)))
bind<-fn("sl_c3_external_binding")
for(sc in p$scenarios){
 n<-sc$count;x<-seq(-2,2,length.out=n);y<-as.double(sc$design[["β"]]$literal)*x+sin(seq_len(n)*1.71)
 a<-fn("sl_w3d3_realize_local")(p,reg,sc$id,1L,x,y)
 b<-old$sl_w3d3_realize_local(p,reg,sc$id,1L,x,y)
 check(identical(a,b)&&!a$record$scientific_admission&&!a$record$dispatch_authorized)
 for(i in 1:2){
  check(identical(bind(p,reg,sc,i,info),a$record$methods[[i]]$access))
  bad<-sc;bad$roles[[i]]<-sc$roles[[3L-i]]
  check(err(bind(p,reg,bad,i,info)))
  for(field in c("adapter","formula","columns","coefficient")){
   bad<-p;bad$method_specs[[i]][[field]]<-"forged";check(err(bind(bad,reg,sc,i,info)))
  }
  private<-fn("sl_d_information")(p$policy,p$truth_token)
  check(err(bind(p,reg,sc,i,private)))
 }
}
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C3.7 SCOPED NATIVE EXTERNAL INTEROPERABILITY PASS; %d focused assertions; exact dependency and parent adapter replay, canonical port, observed-only source authorization, mutated adapter refusal; targeted W3D3 regression; no arbitrary host evaluation or scientific admission\n",k))
