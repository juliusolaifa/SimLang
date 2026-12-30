args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.11 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("uncertainty.R","w4c-sequence.R","w4c-stopping.R")){
 h<-readLines(file.path(root,"c4-11-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-11-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-11-reference",p),old)
}
pr<-fn("sl_c4_sequence_procedure")()
check(identical(pr,old$sl_w4c2_procedure())&&identical(pr,fn("sl_w4c2_procedure")()))
check(identical(pr$looks,as.list(seq.int(1000L,100000L,1000L)))&&pr$grid_denominator==10000L&&pr$width_goal_ticks==100L)
check(identical(pr$level,list(numerator=95L,denominator=100L))&&identical(pr$tail_budget,list(numerator=1L,denominator=4000L))&&pr$exponent==9L)
# 200 tails with exp(-9)<1/4000, using a strict positive Taylor lower bound.
check(sum(c(1,3,9/2,27/6,81/24))^3>4000&&200/4000==0.05)
prem<-setNames(rep(TRUE,5L),c("complete_ordered_prefix","iid_binary_outer","common_probability","reference_compatible","registered_monitoring"))
preview<-fn("sl_c4_sequence_preview")
for(N in seq.int(1000L,100000L,1000L)){
 for(K in unique(as.integer(c(0,1,N*.01,N*.05,N*.2,N*.5,N*.8,N*.95,N*.99,N-1,N)))){
  z<-fn("sl_c4_sequence_counts")(N,K);d<-fn("sl_c4_sequence_decision")(N,K)
  check(identical(z,old$sl_w4c2_counts_local(N,K))&&identical(d,old$sl_w4c3_decision_local(N,K)))
  check(identical(d,fn("sl_w4c3_decision_local")(N,K)))
  j<-as.double(0:10000);m<-N/1000;e<-10*K-m*j
  good<-j[1000*(e*e-60*abs(e))<=18*m*j*(10000-j)]
  lo<-max(0,min(good)-1);hi<-min(10000,max(good)+1)
  check(z$lower_tick==lo&&z$upper_tick==hi&&z$attained==(hi-lo<=100))
  status<-if(hi-lo<=100)"PrecisionAchieved"else if(N==100000L)"BudgetExhausted"else"AwaitingLook"
  check(d$status==status&&identical(d$next_look,if(status=="AwaitingLook")N+1000L else NULL))
  a<-preview(pr,N,K,prem)
  check(a$status=="ConditionalNumericalPreviewAvailable"&&identical(a$decision,d)&&!a$scientific_admission&&!a$stopping_authorized&&!a$uncertainty_authorized)
  check(is.null(a$mcse)&&!a$stopped_fixed_time_mcse_is_valid&&!a$stopped_mean_unbiasedness_established)
  check(identical(a$point,if(status=="AwaitingLook")NULL else K/N))
 }
}
for(i in seq_along(prem))for(v in c(FALSE,NA)){
 p<-prem;p[i]<-v;a<-preview(pr,1000L,950L,p)
 check(a$status=="Withheld"&&is.null(a$decision)&&is.null(a$mcse)&&is.null(a$point))
}
for(N in c(999L,1001L,101000L))check(err(preview(pr,N,0L,prem)))
for(K in c(-1,1001,950.5))check(err(preview(pr,1000L,K,prem)))
for(field in c("width_goal_ticks","exponent","grid_denominator","looks","tail_budget")){
 p<-pr;p[[field]]<-NULL;check(err(preview(p,1000L,950L,prem)))
}
check(err(preview(pr,1000L,950L,rep(TRUE,5L))))
check(fn("sl_c4_sequence_decision")(30000L,28760L)$status=="PrecisionAchieved")
check(fn("sl_c4_sequence_decision")(100000L,50000L)$status=="BudgetExhausted")
check(fn("sl_c4_sequence_decision")(3000L,3000L)$status=="PrecisionAchieved")
for(f in c("w4c2-verify_native.R","w4c3-verify_native.R","w4c4-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.11 SCOPED NATIVE SEQUENTIAL UNCERTAINTY PASS; %d focused assertions; independent exact grid at all registered looks, conditional premise refusal, predecessor parity, W4C2/C3/C4 source and bounded actual-prefix regressions; no actual first look, general stopping or scientific admission\n",k))
