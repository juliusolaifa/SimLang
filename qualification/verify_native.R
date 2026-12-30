args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.10 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("uncertainty.R","w4b-performance.R")){
 h<-readLines(file.path(root,"c4-10-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-10-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-10-reference",p),old)
}
profile<-fn("sl_installed_profile")();source<-sl_read(file.path(root,"NormalMean.study.siml"))
key<-function(kind,id,rev="r1")fn("sl_key")(kind,fn("sl_i3_path")("wave1","NormalMean",id),rev)
tab<-read.delim(file.path(root,"PROCEDURE_METADATA.tsv"),colClasses="character",check.names=FALSE)
metadata<-list(schema="SimLang-W1D1-metadata-v0.1",source_sha256=tab$source_sha256[1],study=key("study","study"),entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key("method",tab$method[i]),output=tab$output[i]),target=key("target",tab$target[i]),level=tab$level[i],representation=tab$representation[i],basis=tab$basis[i])))
p<-fn("sl_w1d1_contracts")(source,profile,"wave1","r1",metadata);r<-p$static$ir$rho

forms<-c("Exact","Bounded","Approximate","Estimated","Unknown")
for(i in seq_along(p$scenarios)){
 id<-p$static$scenarios[[i]]$target
 for(form in forms){
  ref<-fn("sl_d_reference")(r,id,form,"source_factor","source_design")
  z<-fn("sl_c4_reference_uncertainty")(r,ref,id)
  check(identical(z$descriptor,ref)&&z$form==form&&!z$scientific_admission&&!z$uncertainty_authorized&&!z$shared_reference_uncertainty_admitted)
  check(z$disposition==if(form=="Exact")"ExactCandidateNeedsSourceEvidence"else"Withheld")
  bad<-ref;bad$admission<-"verified";check(err(fn("sl_c4_reference_uncertainty")(r,bad,id)))
  other<-p$static$scenarios[[if(i==1L)2L else 1L]]$target
  check(err(fn("sl_c4_reference_uncertainty")(r,ref,other)))
 }
}
f<-fn("sl_c4_linear_covariance_preview")
prem<-setNames(rep(TRUE,4L),c("fixed_linear_map","joint_covariance_model","reference_compatible","replication_structure_compatible"))
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=3e-13,check.attributes=FALSE))
run<-function(F,C,p=prem,expected=rownames(F))f(F,C,rownames(F),expected,p)
for(i in 1:100){
 n<-3L+i%%7L;ids<-paste0("unit-",seq_len(n))
 # Fixed unequal weights and correlated unit contributions. The independent
 # direct covariance reference is constructed entry by entry.
 w<-as.double(seq_len(n));w<-w/sum(w)
 a<-as.double((seq_len(n)+i)%%5+1)/4;b<-as.double((seq_len(n)*3+i)%%7-3)/4
 F<-cbind(diag(a),b);dimnames(F)<-list(ids,paste0("f-",seq_len(n+1L)))
 C<-matrix(w,1L,n,dimnames=list("weighted_mean",ids))
 z<-run(F,C);V<-sum(w*w*a*a)+sum(w*b)^2
 check(z$status=="ConditionalNumericalPreviewAvailable"&&close(z$covariance$physical[1,1],V)&&close(z$standard_deviation,sqrt(V)))
 check(!z$scientific_admission&&!z$uncertainty_authorized&&!z$covariance_estimated)
}
# Known model shared reference: error mean subtracts the same reference
# once, not independently once per replicate. Include positive and
# negative covariance between the reference and estimate.
for(n in 2:12)for(b in c(-0.5,0,0.5)){
 ids<-c(paste0("unit-",seq_len(n)),"shared_reference")
 F<-matrix(0.0,n+1L,n+1L,dimnames=list(ids,paste0("f-",seq_len(n+1L))))
 F[cbind(seq_len(n),seq_len(n))]<-2
 F[seq_len(n),n+1L]<-b;F[n+1L,n+1L]<-3
 C<-rbind(mean_error=c(rep(1/n,n),-1),mean_estimate=c(rep(1/n,n),0));colnames(C)<-ids
 z<-run(F,C)
 ref<-matrix(c(4/n+(b-3)^2,4/n+b*(b-3),4/n+b*(b-3),4/n+b*b),2L,2L)
 check(close(z$covariance$physical,ref))
 check(close(z$standard_deviation,sqrt(diag(ref))))
}
# Balanced nested average with known independent outer effects and inner
# residuals: Var(mean)=tau^2/R+sigma^2/(R*M), not (tau^2+sigma^2)/(R*M).
for(R in 2:5)for(M in 2:6){
 n<-R*M;ids<-paste0("outer-inner-",seq_len(n));grp<-rep(seq_len(R),each=M)
 F<-cbind(2*outer(grp,seq_len(R),"=="),3*diag(n))
 storage.mode(F)<-"double";dimnames(F)<-list(ids,paste0("f-",seq_len(R+n)))
 C<-matrix(rep(1/n,n),1L,n,dimnames=list("nested_average",ids))
 z<-run(F,C)
 check(close(z$covariance$physical[1,1],4/R+9/(R*M)))
 check(!close(z$covariance$physical[1,1],13/(R*M)))
}
ids<-c("a","b");F<-matrix(c(1,2,3,4),2L,2L,dimnames=list(ids,c("f1","f2")));C<-matrix(c(0.5,0.5),1L,2L,dimnames=list("avg",ids))
for(j in seq_along(prem))for(v in c(FALSE,NA)){p0<-prem;p0[j]<-v;z<-run(F,C,p0);check(z$status=="Withheld"&&is.null(z$covariance))}
check(err(run(F,C,expected=rev(ids))));bad<-C;colnames(bad)<-rev(ids);check(err(run(F,bad)))
bad<-F;bad[1,1]<-Inf;check(err(run(bad,C)));check(err(run(F,C,rep(TRUE,4L))))
F<-diag(c(1e300,1e-300));dimnames(F)<-list(ids,c("f1","f2"));C<-diag(2);dimnames(C)<-list(ids,ids)
z<-run(F,C);check(z$status=="ConditionalNumericalPreviewAvailable"&&all(diag(z$physical_unrepresentable))&&close(z$standard_deviation,c(1e300,1e-300)))
labels<-c("Pending","Unresolved","TerminalScientificFailure","ValidReferenceUnavailable","Covered","Uncovered")
grid<-expand.grid(rep(list(labels),3),stringsAsFactors=FALSE)
for(i in seq_len(nrow(grid))){
 st<-as.character(unlist(grid[i,],use.names=FALSE))
 z<-fn("sl_w4b3_reduce_local")(st,3L)
 check(identical(z,old$sl_w4b3_reduce_local(st,3L)))
 check(z$inner_replicates==999L&&!z$scientific_mcse_authorized)
 if(all(st %in% c("Covered","Uncovered"))){
  x<-as.double(st=="Covered");check(z$results$U$denominator==3L&&close(z$results$U$value,stats::sd(x)/sqrt(3)))
 }else check(is.null(z$results$U$value))
}
for(s in labels)check(identical(fn("sl_w4b3_reduce_local")(s,1L),old$sl_w4b3_reduce_local(s,1L)))
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"w4b4-verify_native.R")),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.10 SCOPED NATIVE COMPLEX UNCERTAINTY PASS; %d focused assertions; C3 reference descriptor gates, independent weighted/dependent/shared-reference/nested supplied-model covariance identities, outer binary predecessor parity and actual W4B4 replay; no general scientific MCSE or covariance estimation\n",k))
