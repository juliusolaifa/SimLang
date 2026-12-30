args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.5 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("performance.R","w2b-performance.R","w2b-hypothesis.R")){
 h<-readLines(file.path(root,"c4-5-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-5-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-5-reference",p),old)
}
f<-fn("sl_c4_inferential_binary");elig<-fn("sl_c4_hypothesis_eligibility")
for(t in c(TRUE,FALSE,NA)){
 check(identical(elig("eligible",t),TRUE))
 check(identical(elig("null",t),t))
 check(identical(elig("alternative",t),!t))
}
metrics<-c("coverage","noncoverage","rejection_rate","size","power")
grid<-expand.grid(rep(list(c(NA_real_,0,1)),4),stringsAsFactors=FALSE)
for(i in seq_len(nrow(grid))){
 x<-as.double(unlist(grid[i,],use.names=FALSE))
 for(r in sum(!is.na(x)):4L)for(t in c(TRUE,FALSE,NA))for(m in metrics){
  q<-f(x,4L,as.integer(r),m,t)
  eligible<-if(m=="size")t else if(m=="power")!t else TRUE
  if(is.na(eligible))check(q$status=="Withheld"&&q$reason=="unknown_eligibility"&&is.null(q$value)&&is.null(q$denominator))
  else if(!eligible)check(q$status=="EmptyEligibleCohort"&&is.null(q$value)&&is.null(q$denominator))
  else if(anyNA(x))check(q$status=="Withheld"&&is.null(q$value)&&is.null(q$denominator))
  else check(q$status=="Available"&&q$denominator==4L&&q$value==if(m=="noncoverage")sum(x==0)/4 else sum(x==1)/4)
 }
}
for(m in metrics)check(f(numeric(),0L,0L,m,TRUE)$status=="EmptyEligibleCohort")
check(err(f(c(0,2),2L,2L,"coverage")));check(err(f(c(0,NaN),2L,2L,"coverage")))
check(err(f(c(0,1),2L,1L,"coverage")));check(err(f(c(0,1),2L,2L,"unregistered")))
check(err(elig("unknown",TRUE)));check(err(elig("null",1L)))
hex<-fn("sl_a4_hex");len<-fn("sl_c4_interval_length");reduce<-fn("sl_c4_interval_length_reduce")
for(a in -5:5)for(b in a:5){
 q<-len(hex(as.double(a)),hex(as.double(b)))
 check(q$status=="Available"&&q$value==b-a)
}
check(err(len(hex(2.0),hex(1.0))))
check(len(hex(-1e308),hex(1e308))$status=="NumericalUnavailable")
check(len(hex(1e16),hex(1e16+2))$value==2)
for(i in seq_len(nrow(grid))){
 v<-as.double(unlist(grid[i,],use.names=FALSE));q<-reduce(v,4L,4L)
 check(if(anyNA(v))q$status=="Withheld"&&is.null(q$value)else q$status=="Available"&&q$value==mean(v))
}
# Explicit null eligibility is separate from the represented decision.
# Compare legacy reducer with canonical path on independently constructed
# aligned, already classified two-port evaluation contracts.
ports<-list(list(id="left"),list(id="right"))
evs<-list(R=list(key="R",operation="rejection_rate",ports=ports[1],eligible=TRUE,declared_eligible=2L),
 S=list(key="S",operation="size",ports=ports[1],eligible=TRUE,declared_eligible=2L),
 P=list(key="P",operation="power",ports=ports[1],eligible=FALSE,declared_eligible=0L),
 Q=list(key="Q",operation="rejection_rate",ports=ports[2],eligible=TRUE,declared_eligible=2L),
 D=list(key="D",operation="paired_difference",dependencies=list("R","Q"),eligible=TRUE,declared_eligible=2L))
for(i in seq_len(nrow(grid))){
 x<-as.double(unlist(grid[i,],use.names=FALSE));M<-matrix(x,2L,2L)
 check(identical(fn("sl_w2b3_reduce_local")(evs,M,ports,2L,2L),old$sl_w2b3_reduce_local(evs,M,ports,2L,2L)))
}
# Existing scalar loss profiles still use the canonical complete-cohort
# nonnegative mean and their source-specific role/target verification.
for(i in 1:32){
 v<-as.double((i+1:4)%%5L)
 p<-fn("sl_w2c3_reduce_local")(v,4L,4L)
 s<-fn("sl_w3c4_reduce_local")(v,4L,4L,4L)
 check(p$value==mean(v)&&s$value==mean(v)&&p$operation=="prediction_mse"&&s$operation=="support_loss")
}
# Target the changed hypothesis route. Structured arithmetic is unchanged
# from C4.3's actual W2C3/W3C4 regression; W4B4 full nested replay is
# deferred to the integrated suite because its evaluation path is unchanged.
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"w2b3-verify_native.R")),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.5 SCOPED NATIVE INFERENTIAL PERFORMANCE PASS; %d focused assertions; conditional binary rates, explicit null eligibility, finite interval length and structured loss references, predecessor parity and actual W2B3 regression; no new public operation or calibration\n",k))
