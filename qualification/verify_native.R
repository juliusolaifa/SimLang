args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.3 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("performance.R","w2c-performance.R","w2e-performance.R","w1e-reduction.R")){
 h<-readLines(file.path(root,"c4-3-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-3-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-3-reference",p),old)
}
p<-fn("sl_c4_contribution_profiles")();check(length(p)==5L&&p$error_root_mean_square$representation!=p$squared_error_root_mean$representation)
f<-fn("sl_c4_scalar_functional");block<-fn("sl_c4_contribution_block")
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-14,check.attributes=FALSE))
for(i in 1:100){
 v<-as.double((i+seq_len(5)*7L)%%23L-11L)/3
 for(metric in c("bias","rmse")){
  ct<-if(metric=="bias")list(metric=metric,contribution="error",transform="identity")else list(metric=metric,contribution="squared_error",transform="sqrt")
  z<-fn("sl_6b_reduce")(v,ct)
  check(identical(z,old$sl_6b_reduce(v,ct)))
  check(close(z$value,if(metric=="bias")sum(v)/length(v)else sqrt(sum(v*v)/length(v))))
 }
 check(close(f(v*v,"nonnegative_mean")$value,sum(v*v)/length(v)))
 check(close(f(v*v,"squared_error_root_mean")$value,sqrt(sum(v*v)/length(v))))
 check(close(f(as.double(v>0),"binary_mean")$value,sum(v>0)/length(v)))
}
grid<-expand.grid(rep(list(c(NA_real_,0,1,4)),4),stringsAsFactors=FALSE)
for(i in seq_len(nrow(grid))){
 v<-as.double(unlist(grid[i,],use.names=FALSE))
 for(r in sum(!is.na(v)):4L){
  r<-as.integer(r)
  check(identical(fn("sl_fixed_nonnegative_mean_local")(v,4L,r,"prediction_mse","PRED_REDUCTION"),old$sl_fixed_nonnegative_mean_local(v,4L,r,"prediction_mse","PRED_REDUCTION")))
  check(identical(fn("sl_w2e3_reduce_local")(v,4L,r),old$sl_w2e3_reduce_local(v,4L,r)))
 }
}
tiny<-.Machine$double.xmin*.Machine$double.eps
for(v in list(c(0,0),c(tiny,0),c(1e308,1e308),c(1e-300,2e-300),c(NA_real_,1),c(0,1e308))){
 check(identical(fn("sl_fixed_nonnegative_mean_local")(v,2L,2L,"support_loss","SUPPORT_REDUCTION"),old$sl_fixed_nonnegative_mean_local(v,2L,2L,"support_loss","SUPPORT_REDUCTION")))
 check(identical(fn("sl_w2e3_reduce_local")(v,2L,2L),old$sl_w2e3_reduce_local(v,2L,2L)))
}
u<-c("unit-1","unit-2","unit-3");cols<-c("error","loss")
for(i in 0:7)for(j in 0:7){
 a<-as.logical(intToBits(i)[1:3]);b<-as.logical(intToBits(j)[1:3])
 x<-as.double(1:3);y<-as.double(4:6);x[!a]<-NA_real_;y[!b]<-NA_real_
 z<-block(list(x,y),u,u,cols,cols,3L)
 check(z$joint_available==sum(a&b)&&identical(z$complete,all(a&b))&&!z$scientific_admission&&!z$uncertainty_authorized)
 check(identical(z$units,u)&&identical(z$columns,cols)&&identical(z$values,list(x,y)))
}
x<-list(as.double(1:3),as.double(4:6))
check(err(block(x,rev(u),u,cols,cols,3L)))
check(err(block(x,u,u,rev(cols),cols,3L)))
check(err(block(x,c("a","a","b"),c("a","a","b"),cols,cols,3L)))
check(err(block(x,u,u,cols,cols,2L)))
check(err(block(list(c(1,2,NaN),x[[2]]),u,u,cols,cols,3L)))
check(err(block(list(c(1,2,Inf),x[[2]]),u,u,cols,cols,3L)))
check(err(f(c(0,2),"binary_mean")));check(err(f(c(-1,2),"nonnegative_mean")));check(err(f(1,"unregistered")))
check(f(c(1,Inf),"error_mean")$status=="NumericalUnavailable")
for(f0 in c("verify_native_W1E2.R","w2e3-verify_native.R","w3c4-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f0)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.3 SCOPED NATIVE CONTRIBUTION FUNCTIONALS PASS; %d focused assertions; five represented profiles, scalar parent parity, ordered block alignment and targeted W1E2/W2E3/W3C4 including W2C3; general vector scientific admission and uncertainty remain open\n",k))
