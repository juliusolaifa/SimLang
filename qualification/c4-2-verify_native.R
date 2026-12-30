args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.2 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("performance.R","w2f-performance.R","w3d-performance.R")){
 h<-readLines(file.path(root,"c4-2-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-2-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-2-reference",p),old)
}
fail<-fn("sl_fixed_terminal_failure_local");joint<-fn("sl_c4_joint_success_coverage");bounds<-fn("sl_c4_binary_completion_bounds")
for(B in 1:10)for(P in 0:B)for(U in 0:(B-P))for(F in 0:(B-P-U)){
 z<-fail(B,P,U,F)
 check(identical(z,old$sl_fixed_terminal_failure_local(B,P,U,F)))
 check(if(P+U==0L)z$status=="Available"&&z$denominator==B&&z$value==F/B else z$status=="Withheld"&&is.null(z$denominator)&&is.null(z$value))
}
for(B in 1:8)for(K in 0:B)for(L in 0:(B-K)){
 b<-bounds(B,K,L);m<-B-K-L
 # Independently enumerate possible counts of favorable completions.
 v<-(K+0:m)/B
 check(identical(b$value,list(lower=min(v),upper=max(v)))&&b$unresolved==m&&b$denominator==B)
 check(b$scope=="hypothetical_binary_outer_completion_not_sampling_confidence_interval")
 for(F in 0:m){
  z<-joint(B,K,L,F)
  check(if(F==m)z$status=="Available"&&z$value==K/B&&z$denominator==B else z$status=="Withheld"&&is.null(z$value)&&is.null(z$denominator))
 }
}
check(err(fail(0L,0L,0L,0L)));check(err(fail(1L,1L,1L,0L)))
check(err(fail(1L,0L,0L,-1L)));check(err(fail(1,0L,0L,0L)))
check(err(joint(1L,1L,0L,1L)));check(err(joint(1L,NA_integer_,0L,0L)))
check(err(bounds(1L,1L,1L)));check(err(bounds(0L,0L,0L)))
check(err(bounds(2L,-1L,1L)));check(err(bounds(2L,1.5,0L)))
# Guard integer overflow in the historical bound numerator without changing
# registered B<=2000 outputs; no allocation of huge cohorts.
big<-bounds(.Machine$integer.max,.Machine$integer.max,0L)
check(big$value$lower==1&&big$value$upper==1&&big$unresolved==0L)
labels<-c("Pending","Unresolved","TerminalScientificFailure","ValidReferenceUnavailable","Covered","Uncovered")
g<-expand.grid(rep(list(labels),4),stringsAsFactors=FALSE)
for(i in seq_len(nrow(g))){
 x<-as.character(unlist(g[i,],use.names=FALSE))
 z<-fn("sl_w2f3_reduce_local")(x,4L)
 check(identical(z,old$sl_w2f3_reduce_local(x,4L)))
 if(any(x=="TerminalScientificFailure"))check(is.null(z$results[[1L]]$value))
}
# A failed method contributes to the explicitly defined joint success event,
# but does not manufacture an interval membership.
x<-fn("sl_w2f3_reduce_local")(c("Covered","TerminalScientificFailure"),2L)
check(x$results[[1L]]$status=="Withheld"&&x$results[[2L]]$value==1&&x$results[[3L]]$value==0.5&&x$results[[4L]]$value==0.5)
check(identical(x$results[[5L]]$value,list(lower=0.5,upper=1)))
x<-fn("sl_w2f3_reduce_local")(c("Covered","ValidReferenceUnavailable"),2L)
check(x$results[[4L]]$value==0&&x$results[[3L]]$status=="Withheld")
# Existing W3D wrapper consumes canonical failure arithmetic, retaining its
# distinct method and loss provenance and withholding scientific MCSE.
g<-expand.grid(rep(list(c("Pending","Unresolved","TerminalScientificFailure","Available")),4),stringsAsFactors=FALSE)
for(i in seq_len(nrow(g))){
 x<-as.character(unlist(g[i,],use.names=FALSE));l<-ifelse(x=="Pending",NA_real_,1.0);r<-ifelse(x=="Available",2.0,NA_real_)
 z<-fn("sl_w3d4_reduce_local")(l,r,x,4L,"Normal")
 check(identical(z,old$sl_w3d4_reduce_local(l,r,x,4L,"Normal"))&&!z$scientific_mcse_authorized)
}
# Historical W3D4 runner includes W2F3 once; no duplicate invocation.
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"w3d4-verify_native.R")),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.2 SCOPED NATIVE FAILURE ACCOUNTING PASS; %d focused assertions; fixed eligible failure rate, joint success event, hypothetical binary completion, exhaustive parent replay and W3D4/W2F3 regression; arbitrary penalty and general admission unqualified\n",k))
