args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
nassert<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C2.6 assertion %d failed: %s",nassert+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);nassert<<-nassert+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c2-5-verify_native.R")),shQuote(root),shQuote(lib))),0L))
old<-new.env(parent=ns)
hashes<-c("w1c-sd.R"="674455a58e40a25675457e0995254a44984c3fee9ddb4e186a3a24e804482c97","w1c-quantile.R"="785fb73baacb5c65faafc814a7e3ff75459e20a3442f07b587b35f10b4bee9a3","w1c-composition.R"="7c3677705023b7c4db87cf3dab90e6cbd917481b42c9bfcf41b86c62472ebf06","w1c-contracts.R"="4fe3e58be3e3006b3e34b50d19bc991174d9082b54a95d5490f755b031680e45")
for(p in names(hashes)){f<-file.path(root,"c2-6-reference",p);check(identical(digest::digest(file=f,algo="sha256",serialize=FALSE),unname(hashes[[p]])));sys.source(f,envir=old)}
sig<-fn("sl_c2_stat_signature");proof<-fn("sl_c2_stat_proof")
for(op in c("sd","quantile","interval")){
 s<-sig(op);check(identical(s,fn("sl_c_lookup")(fn("sl_w1c_catalog")(),"call",op)))
 check(identical(proof(s),list(signature=s,input_scope="represented_binary64",accuracy="uncertified")))
}
check(identical(proof(sig("interval"),TRUE),list(signature=sig("interval"),accuracy="uncertified",scientific_admission="not_established")))
check(identical(tryCatch(sig("variance"),error=function(e)e$code),"STATISTICAL_PROFILE"))
kernel<-fn("sl_w1c_sd_kernel")
for(a in -10:10)for(b in -10:10){
 z<-kernel(as.double(c(a,b)));check(identical(z,old$sl_w1c_sd_kernel(as.double(c(a,b)))))
 check(isTRUE(all.equal(z$value,abs(a-b)/sqrt(2),tolerance=2e-15)))
 check(identical(z$constant,a==b))
}
for(x in list(c(-1e308,1e308),c(1e308,1e308),c(1e-300,2e-300),c(-.Machine$double.xmax,.Machine$double.xmax),c(0,2^-1074))){
 z<-kernel(x);check(identical(z,old$sl_w1c_sd_kernel(x)))
}
profile<-fn("sl_installed_profile")();session<-fn("sl_e4_start")()
sd<-fn("sl_w1c_sd");quantile<-fn("sl_w1c_quantile");decode<-fn("sl_a4_unhex")
for(s in c("quantile(Normal(2,4),0.5)","quantile(StudentT(1),0.5)","quantile(StudentT(3),0.5)","quantile(Normal(0,1),0)","quantile(Normal(0,1),1)","quantile(Normal(0,1),0.25)","quantile(StudentT(1),0.25)")){
 r<-quantile(session,s,profile);check(identical(r,old$sl_w1c_quantile(session,s,profile)))
}
for(df in c(1,2,3,10))for(p in c(.125,.25,.5,.75,.875)){
 s<-sprintf("quantile(StudentT(%d),%s)",df,p);r<-quantile(session,s,profile)
 check(r$status=="Available");check(identical(r,old$sl_w1c_quantile(session,s,profile)))
 check(isTRUE(all.equal(decode(r$outcome$payload$items[[1]]$bits),stats::qt(p,df),tolerance=2e-12)))
 if(df==1)check(isTRUE(all.equal(decode(r$outcome$payload$items[[1]]$bits),tan(pi*(p-.5)),tolerance=2e-12)))
}
for(mu in -3:3)for(v in c(1,4,9)){
 s<-sprintf("quantile(Normal(%d,%d),0.5)",mu,v);r<-quantile(session,s,profile)
 check(r$status=="Available");check(identical(r,old$sl_w1c_quantile(session,s,profile)))
 check(decode(r$outcome$payload$items[[1]]$bits)==mu&&isTRUE(r$element_exactness[[1]]))
}
ty<-fn("sl_c_type");dm<-fn("sl_c_dim");realize<-fn("sl_c4_realize");binding<-fn("sl_c4_binding")
for(x in list(numeric(),1,c(2,2),c(1,3),c(-1e308,1e308),c(1e-300,2e-300))){
 n<-as.integer(length(x));t<-ty("Real",list(dm(n)))
 ss<-fn("sl_e4_start")(list(X=binding(t,TRUE)),list(X=realize(t,as.list(x),"native","X",n)),profile)
 r<-sd(ss,"sd(X)",profile);check(identical(r,old$sl_w1c_sd(ss,"sd(X)",profile)))
 if(n<2)check(r$status=="Diagnostic")else check(r$status=="Available")
}
state<-fn("sl_e4_replay")(session,profile);core<-fn("sl_w1c4_core")
for(a in -4:4)for(b in -4:4){
 s<-sprintf("interval(%d,%d)",a,b);r<-core(session,state,s,profile,"interval")
 check(identical(r,old$sl_w1c4_core(session,state,s,profile,"interval")))
 if(a>b)check(r$status=="Diagnostic")else{
  check(r$status=="Available");check(decode(r$outcome$payload$lower_bits)==a&&decode(r$outcome$payload$upper_bits)==b)
  check(r$outcome$payload$order_scope=="exact_on_inputs")
  check(r$scientific_admission=="not_established"&&!r$dispatch_authorized)
 }
}
for(s in c("interval(0.1,0.2)","interval(0.2,0.1)","interval(1/3,1/3)")){
 r<-core(session,state,s,profile,"interval");check(identical(r,old$sl_w1c4_core(session,state,s,profile,"interval")))
}
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C2.6 SCOPED NATIVE FOUNDATIONAL STATISTICAL OPERATIONS PASS; %d focused assertions plus C2.5 inherited; exact parent replay, independent two-point SD and Cauchy quantile references, represented interval and numerical evidence; no new kernel, variance registration, or scientific admission\n",nassert))
