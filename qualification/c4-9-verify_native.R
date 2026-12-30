args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.9 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("uncertainty.R","w1e-paired.R","w2f-paired.R","w3d-performance.R","w1g-reduction.R")){
 h<-readLines(file.path(root,"c4-9-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-9-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-9-reference",p),old)
}
f<-fn("sl_c4_comparison")
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=3e-12,check.attributes=FALSE))
prem<-setNames(rep(TRUE,6),c("fixed_iid_outer","finite_second_moment","population_regular","reference_compatible","joint_dependence_compatible","conditional_population_model"))
cols<-c("A","B","C")
C<-matrix(c(1,-1,0,0,1,-1),2L,3L,byrow=TRUE,dimnames=list(c("A-B","B-C"),cols))
run<-function(v,membership=rep(list(rep(TRUE,length(v[[1L]]))),3L),population="complete_eligible",transform="identity",p=prem,recorded=as.integer(length(v[[1L]])),reverse=FALSE,scenario="s",expected="s",contrast=C){
 u<-paste0("unit-",seq_along(v[[1L]]))
 f(v,if(reverse)rev(u)else u,u,cols,cols,recorded,membership,population,contrast,transform,p,scenario,expected)
}
for(i in 1:100){
 B<-as.integer(5+i%%7)
 H<-outer(seq_len(B),1:3,function(r,j)((r*7+j*11+i*3)%%29+1)/4)
 v<-lapply(1:3,function(j)as.double(H[,j]))
 for(transform in c("identity","sqrt_expectation")){
  q<-run(v,transform=transform)
  mu<-colMeans(H);g<-if(transform=="identity")mu else sqrt(mu)
  J<-if(transform=="identity")C else sweep(C,2L,2*sqrt(mu),"/")
  V<-J%*%stats::cov(H)%*%t(J)/B
  check(q$status=="Available"&&q$denominator==B&&q$uncertainty_status=="ConditionalNumericalPreviewAvailable")
  check(close(q$point,drop(C%*%g))&&close(q$jacobian,J)&&close(q$mcse,sqrt(diag(V))))
  check(close(q$covariance$normalized*outer(q$covariance$scale,q$covariance$scale),V))
  check(!q$scientific_admission&&!q$uncertainty_authorized&&!q$population_zero_variance_established)
 }
 membership<-list(seq_len(B)%%2L==0L,seq_len(B)%%3L!=0L,rep(TRUE,B))
 ix<-Reduce("&",membership)
 q<-run(v,membership,"jointly_available")
 check(q$denominator==sum(ix)&&close(q$point,drop(C%*%colMeans(H[ix,,drop=FALSE]))))
 if(sum(ix)>=2L)check(close(q$mcse,sqrt(diag(C%*%stats::cov(H[ix,,drop=FALSE])%*%t(C)/sum(ix)))))
 else check(q$uncertainty_status=="InsufficientReplications")
}
v<-list(c(1,2,3),c(2,3,4),c(3,2,1))
check(err(run(v,reverse=TRUE)));check(err(run(v,scenario="s2")))
bad<-C;colnames(bad)<-rev(cols);check(err(run(v,contrast=bad)))
p<-prem;p[5]<-NA
q<-run(v,p=p);check(q$status=="Available"&&q$uncertainty_status=="Withheld"&&is.null(q$mcse))
p<-prem;p[6]<-FALSE
q<-run(v,population="jointly_available",p=p);check(q$status=="Available"&&is.null(q$mcse))
q<-run(v,p=p);check(q$uncertainty_status=="ConditionalNumericalPreviewAvailable")
mem<-rep(list(rep(TRUE,3L)),3L);mem[[1]][2]<-NA
check(run(v,mem,"jointly_available")$status=="Withheld")
mem[[1]]<-rep(FALSE,3L)
check(run(v,mem,"jointly_available")$status=="UndefinedEmptyCohort")
mem[[1]]<-c(TRUE,FALSE,TRUE)
check(run(v,mem)$reason=="incomplete_declared_eligible_population")
vv<-v;vv[[1]][1]<-NA_real_;check(run(vv,mem,"jointly_available")$reason=="missing_joint_contributions")
vv<-list(c(0,0,0),c(1,2,3),c(2,3,4))
check(run(vv,transform="sqrt_expectation")$uncertainty_status=="NonregularObservedZeroRisk")
check(run(list(1.0,2.0,3.0))$uncertainty_status=="InsufficientReplications")
for(B in 1:8)for(a in 0:B)for(b in 0:(B-a))for(c0 in 0:(B-a-b)){
 d<-B-a-b-c0;L<-as.double(c(rep(0,a+b),rep(1,c0+d)));R<-as.double(c(rep(0,a),rep(1,b),rep(0,c0),rep(1,d)))
 q<-fn("sl_w1g4_joint")(L,R)
 check(identical(q,old$sl_w1g4_joint(L,R)))
 check(q$difference==mean(L-R))
}
for(i in 1:64){
 l<-as.double((1:4+i)%%7+1);r<-as.double((1:4*3+i)%%11+1)
 check(identical(fn("sl_w3d4_delta_local")(l,r,4L,4L),old$sl_w3d4_delta_local(l,r,4L,4L)))
 for(law in c("Normal","StudentT3")){
  q<-fn("sl_w3d4_reduce_local")(l,r,rep("Available",4L),4L,law)
  check(identical(q,old$sl_w3d4_reduce_local(l,r,rep("Available",4L),4L,law)))
  check(q$results$U$status=="Withheld"&&!q$scientific_mcse_authorized&&is.null(q$results$U$value))
 }
}
labels<-c("Pending","Unresolved","TerminalScientificFailure","ValidReferenceUnavailable","Covered","Uncovered")
g<-expand.grid(rep(list(labels),4),stringsAsFactors=FALSE)
for(i in seq_len(nrow(g))){
 x<-as.character(unlist(g[i,],use.names=FALSE));a<-x[1:2];b<-x[3:4]
 if(identical(a=="Pending",b=="Pending"))
  check(identical(fn("sl_w2f4_pair_local")(a,b,2L),old$sl_w2f4_pair_local(a,b,2L)))
}
for(f0 in c("verify_native_W1E3.R","w2f4-verify_native.R","w3d4-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f0)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.9 SCOPED NATIVE PAIRED COMPARISONS PASS; %d focused assertions; same-scenario multi-method contrasts, independent joint covariance and root Jacobians, explicit population and premise gates, predecessor parity, actual W1E3/W2F4/W3D4 including W2F3; no cross-scenario authorization or scientific regression MCSE\n",k))
