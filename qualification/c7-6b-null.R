args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(x)get(x,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6B assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),"error"))
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
src<-sl_read(file.path(root,"wave2","MeanTests.study.siml"))
tab<-read.delim(file.path(root,"wave2","MeanTests.nominal.tsv"),colClasses="character",check.names=FALSE)
sha<-digest::digest(src,algo="sha256",serialize=FALSE)
check(identical(sha,"0e2a62d14575e57350cd4b5ddad8765b8efcaf5821c84ab3125ce972bdcacd5d"))
check(nrow(tab)==2L&&all(tab$source_sha256==sha)&&all(tab$level=="0.05")&&all(tab$boundary=="retain_on_equality")&&all(tab$rule=="abs_stat_gt_quantile"))
key<-function(kind,id)fn("sl_key")(kind,fn("sl_i3_path")("wave2","MeanTests",id),"r1")
md<-list(schema="SimLang-W2B1-metadata-v0.1",source_sha256=sha,study=key("study","study"),
 entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key("method",tab$method[i]),output=tab$output[i]),target=key("target",tab$target[i]),level=tab$level[i],rule=tab$rule[i],boundary=tab$boundary[i])))
make<-function(m=md)fn("sl_w2b1_contracts")(src,profile,"wave2","r1",m)
p<-make();ids<-names(p$scenarios)
check(length(ids)==6L)
grid<-expand.grid(mu=c(0,.2,.5),n=c(20L,100L))
# Direct analytic density, deliberately not pt/pnorm/qt/qnorm.
tail2<-function(c0,df=Inf){
  f<-if(is.infinite(df))function(x)exp(-x*x/2)/sqrt(2*pi) else {
     logC<-lgamma((df+1)/2)-lgamma(df/2)-log(df*pi)/2
     function(x)exp(logC-(df+1)/2*log1p(x*x/df))
  }
  z<-integrate(f,c0,Inf,abs.tol=1e-12,rel.tol=1e-12,subdivisions=1000L,stop.on.error=TRUE)
  check(is.finite(z$value)&&z$abs.error<=1e-11)
  2*z$value
}
decode<-fn("sl_a4_unhex");hex<-fn("sl_a4_hex");cmp<-fn("sl_w2b2_compare_bits")
maxerr<-0;refs<-0L
for(i in seq_along(ids)){
  sid<-ids[i];n<-p$static$semantic$scenarios[[i]]$draw$count
  check(n==grid$n[i])
  check(identical(p$scenarios[[sid]]$hypothesis_truth$value,grid$mu[i]==0))
  check(p$scenarios[[sid]]$hypothesis_truth$authorized_for=="scientific_evaluation_only")
  for(shift in c(0,1)){
    x<-as.double(seq(-1,1,length.out=n)+shift)
    v<-fn("sl_w1d2_realize_validated")(p,src,profile,sid,as.integer(shift)+1L,x)
    check(identical(names(v$methods),c("Student","KnownVariance")))
    for(j in seq_along(v$methods)){
      r<-v$methods[[j]]$outputs[["δ"]]$result
      check(r$status=="Available"&&!r$ideal_comparison_certified)
      a<-decode(r$statistic_bits);b<-decode(r$critical_bits)
      stat<-if(j==1L)abs(sqrt(n)*mean(x)/sd(x))else abs(sqrt(n)*mean(x))
      check(isTRUE(all.equal(a,stat,tolerance=2e-12,check.attributes=FALSE)))
      check(identical(r$decision,a>b)&&identical(r$decision,stat>b))
      check(r$comparison$boundary=="retain_on_equality"&&r$calibration=="not_established")
      t0<-tail2(b,if(j==1L)n-1L else Inf)
      maxerr<-max(maxerr,abs(t0-.05));refs<-refs+1L
      check(abs(t0-.05)<=5e-11)
      check(!cmp(hex(b),hex(b))$decision&&cmp(hex(b),hex(b))$equality)
      # Wrong threshold is distinguishable from the intended null reference.
      check(abs(tail2(b*.9,if(j==1L)n-1L else Inf)-.05)>1e-3)
      cat(sprintf("RP03 NULL REFERENCE n=%d mu=%g method=%s shift=%g critical=%.16g ideal_two_sided=%.16g\n",n,grid$mu[i],names(v$methods)[j],shift,b,t0))
    }
    check(isTRUE(fn("sl_w2b2_check")(v,src,profile,"wave2","r1",md,sid,as.integer(shift)+1L,x)))
    bad<-v;bad$methods$Student$outputs[["δ"]]$result$decision<-!bad$methods$Student$outputs[["δ"]]$result$decision
    err(fn("sl_w2b2_check")(bad,src,profile,"wave2","r1",md,sid,as.integer(shift)+1L,x))
  }
}
bad<-md;bad$entries[[1L]]$level<-"0.10";err(make(bad))
check(refs==24L&&identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6B SCOPED NATIVE RP03 ANALYTICAL NULL REFERENCE PASS; %d focused assertions; %d ideal-law numerical tail references; maximum absolute probability discrepancy %.17g; strict represented decisions, exact null truth, negative controls; no empirical calibration or general admission\n",k,refs,maxerr))
