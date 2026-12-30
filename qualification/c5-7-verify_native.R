args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C5.7 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("randomization.R","orchestration.R","w5b-contracts.R","w5b-allocation.R","w5d-execution.R")){
 h<-readLines(file.path(root,"c5-7-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c5-7-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c5-7-reference",p),old)
}
slots<-fn("sl_c5_append_slots_local")
# Independent enumeration of old keys and appended positions, including
# shrink, reorder, no overlap and partial compatible prefixes.
for(A in 1:5)for(B in 1:6)for(ix in list(c(1L,2L,NA_integer_),c(NA_integer_,2L,1L),c(2L,NA_integer_),c(NA_integer_,NA_integer_))){
 for(overlap in 0:min(A,B)){
  ov<-ifelse(is.na(ix),0L,as.integer(overlap));ov<-as.integer(ov)
  ii<-ix;ii[ov==0L]<-NA_integer_
  ref<-vector("list",length(ii));fresh<-2L*A
  for(i in seq_along(ii)){
   v<-integer(B)
   for(j in seq_len(B)){
    if(j<=ov[i])v[j]<-as.integer((ii[i]-1L)*A+j-1L)else {v[j]<-fresh;fresh<-fresh+1L}
   }
   ref[[i]]<-v
  }
  x<-slots(2L,A,B,ii,ov,100L)
  check(identical(x$slots,ref)&&identical(x$allocated_units,fresh))
  check(err(slots(2L,A,B,ii,ov,fresh-1L)))
 }
}
check(err(slots(2L,2L,3L,c(1L,1L),c(2L,1L),24L)))
check(err(slots(2L,2L,3L,3L,1L,24L)))
check(err(slots(2L,2L,3L,NA_integer_,1L,24L)))
check(err(slots(2L,2L,3L,1L,3L,24L)))
profile<-fn("sl_installed_profile")()
src<-lapply(c("ExtensionBase","ExtensionNext"),function(n)sl_read(file.path(root,"wave5",paste0(n,".study.siml"))))
plan<-fn("sl_w5b2_plan")(src[[1L]],src[[2L]],profile,"wave5","r1","r2")
check(identical(plan,old$sl_w5b2_plan(src[[1L]],src[[2L]],profile,"wave5","r1","r2")))
ctx<-fn("sl_w5c1_context")(plan,src[[1L]],src[[2L]],profile,"wave5","r1","r2")
w<-fn("sl_c5_extension_work_local")(ctx)
check(identical(unname(w$counts),c(4000L,5000L,4000L,14000L)))
check(identical(vapply(w$rows,function(r)r$new_methods,integer(1),USE.NAMES=FALSE),c(4000L,4000L,6000L)))
check(!w$reuse_authorized&&!w$scientific_admission&&!w$dispatch_authorized)
cat("C5.7 PROSPECTIVE ONLY: 4000 compatible data and method candidates; 5000 new data and 14000 new methods if all compatible evidence available\n");flush.console()
# Count actual calls through the existing scientific executor. No mocking
# of samples or numerical procedures. One local environment only.
e<-new.env(parent=ns);e$counts<-c(origin_data=0L,destination_data=0L,origin_methods=0L,destination_methods=0L)
e$sl_w5c1_origin_local<-function(ctx,slot){e$counts["origin_data"]<-e$counts["origin_data"]+1L;fn("sl_w5c1_origin_local")(ctx,slot)}
e$sl_w5c1_new_local<-function(ctx,scenario,replicate){e$counts["destination_data"]<-e$counts["destination_data"]+1L;fn("sl_w5c1_new_local")(ctx,scenario,replicate)}
e$sl_w5c2_values_local<-function(p,source,profile,scenario,replicate,observation,selected_methods=NULL){
 key<-if(identical(p$contract_id,ctx$origin$contract_id))"origin_methods"else"destination_methods"
 e$counts[key]<-e$counts[key]+length(selected_methods)
 fn("sl_w5c2_values_local")(p,source,profile,scenario,replicate,observation,selected_methods)
}
f<-fn("sl_w5d1_core_local");environment(f)<-e
os<-c(0L,2000L);ds<-c(0L,1L,2000L,3000L,6000L)
z<-f(ctx,src[[1L]],src[[2L]],profile,os,ds)
check(identical(unname(z$identity$counts),c(2L,2L,2L,6L,2L,2L,1L)))
check(identical(unname(e$counts),c(2L,2L,2L,6L)))
check(identical(z,old$sl_w5d1_core_local(ctx,src[[1L]],src[[2L]],profile,os,ds)))
check(identical(z$destination[["1"]]$status,"Blocked"))
for(i in c("0","3000"))check(identical(z$destination[[i]]$methods$Student$status,"ReusedMethod")&&is.null(z$destination[[i]]$methods$Student$local_candidate))
# Empty selection and retained-origin count reconciliation.
check(all(fn("sl_c5_extension_counts_local")(list(),list(),FALSE)==0L))
check(identical(unname(fn("sl_c5_extension_counts_local")(z$origin,z$destination,TRUE)),c(0L,0L,2L,6L,2L,2L,1L)))
cat("C5.7 ACTUAL INSTRUMENTED WORK: 2 origin datasets/2 methods, 2 new destination datasets/6 methods, 2 retained datasets/2 methods, 1 blocked unit\n");flush.console()
for(f in c("w5b1-verify_native.R","w5b2-verify_native.R","w5d1-verify_native.R","w5d2-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C5.7 SCOPED NATIVE SCIENTIFIC EXTENSION PASS; %d focused assertions; independent append-only slot enumeration, full prospective work inventory, instrumented actual bounded calls, parent parity and W5B1/W5B2/W5D1/W5D2 regressions; no full campaign or destination admission\n",k))
