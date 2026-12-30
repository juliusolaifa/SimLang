args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C5.2 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("orchestration.R","w2d-realization.R")){
 h<-readLines(file.path(root,"c5-2-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c5-2-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c5-2-reference",p),old)
}
profile<-fn("sl_installed_profile")()
txt<-rawToChar(sl_read(file.path(root,"wave2","ComposedMean.study.siml")));Encoding(txt)<-"UTF-8"
src<-charToRaw(enc2utf8(sub("replicates = 2000","replicates = 2",txt,fixed=TRUE)))
p<-fn("sl_w2d1_contracts")(src,profile,"wave2","r1")
plan<-fn("sl_w2d2_plan")(src,profile,"wave2","r1");h<-plan$identity
check(identical(plan,old$sl_w2d2_plan(src,profile,"wave2","r1")))
# Instrument a local copy of the real runtime adapter, not the package
# namespace. Count actual calls to its original qualified evaluator.
e<-new.env(parent=ns);e$calls<-character()
e$sl_w1c4_core<-function(base,state,text,profile,id,...){
 e$calls<-c(e$calls,id);fn("sl_w1c4_core")(base,state,text,profile,id,...)
}
for(n in c("sl_w2d2_operations_local","sl_w2d2_method_local","sl_w2d2_unit_local")){
 f<-fn(n);environment(f)<-e;assign(n,f,e)
}
hash<-fn("sl_w1e4_hash")
read0<-fn("sl_c5_producer_read_local");make0<-fn("sl_c5_producer_records_local")
for(slot in c(0L,1L,3L,5L,7L,9L,11L)){
 e$calls<-character()
 z<-e$sl_w2d2_unit_local(plan,p,profile,slot)
 check(identical(z,old$sl_w2d2_unit_local(plan,p,profile,slot)))
 check(identical(e$calls,c(paste0("operation:",names(p$ports)),"student-quantile","student-interval")))
 r<-z$receipt;s<-p$scenarios[[slot%/%h$replicates+1L]]
 check(r$status=="ComposedIntervalPreviewAvailable")
 # Repeated consumers receive the identical record. No claim of arbitrary
 # source multi-method graph support: this exercises repeated registered
 # consumer invocations in a single trusted scope.
 e$calls<-character()
 for(j in 1:3)check(identical(e$sl_w2d2_method_local(p,s,h,r$unit,r$operation,profile),r$method))
 check(identical(e$calls,rep(c("student-quantile","student-interval"),3L)))
 for(k0 in names(h$aliases)){
  name<-h$aliases[[k0]]
  ac<-fn("sl_e_check_access")(p$analysis,p$policy,p$method_nodes[[k0]]$node)
  a<-read0(r$operation,r$unit,p$operation,p$ports,h$operation_sources,name,s$local_ports[[k0]],ac)
  check(identical(a,r$operation$ports[[name]]))
  bad<-r$operation;bad$ports[[name]]$source<-"other"
  check(err(read0(bad,r$unit,p$operation,p$ports,h$operation_sources,name,s$local_ports[[k0]],ac)))
  bad<-r$operation;bad$ports[[name]]$result_sha256<-"bad"
  check(err(read0(bad,r$unit,p$operation,p$ports,h$operation_sources,name,s$local_ports[[k0]],ac)))
  ac$status<-"denied";check(err(read0(r$operation,r$unit,p$operation,p$ports,h$operation_sources,name,s$local_ports[[k0]],ac)))
 }
 bad<-r$operation;bad$unit$replicate<-r$unit$replicate+1L
 check(err(e$sl_w2d2_method_local(p,s,h,r$unit,bad,profile)))
 bad<-r$operation;bad$ports<-rev(bad$ports)
 check(err(e$sl_w2d2_method_local(p,s,h,r$unit,bad,profile)))
 # Explicit unavailable result: no producer retry, no method completion.
 bad<-r$operation;name<-h$aliases[[1L]];bad$ports[[name]]$result$status<-"Unavailable";bad$ports[[name]]$result_sha256<-hash(bad$ports[[name]]$result)
 e$calls<-character();q<-e$sl_w2d2_method_local(p,s,h,r$unit,bad,profile)
 check(q$status=="OperationUnavailable"&&is.null(q$interval)&&length(e$calls)==0L)
}
# Independently counted local contract callback controls: refused producer
# is not invoked; duplicate port identity rejected before any invocation.
unit<-list(study=p$study,scenario=p$scenarios[[1L]]$id,replicate=1L)
calls<-character()
authorize<-function(port)list(status="authorized",oracle=FALSE,information=list(sources=list()))
realize<-function(k0,src0){calls<<-c(calls,k0);list(status="Available",outcome=list(type=p$ports[[k0]]$type))}
q<-make0(unit,p$ports,h$operation_sources,authorize,realize)
check(identical(calls,names(p$ports))&&identical(names(q),names(p$ports)))
calls<-character();bad<-p$ports;bad[[2L]]$port<-bad[[1L]]$port
check(err(make0(unit,bad,h$operation_sources,authorize,realize))&&length(calls)==0L)
check(err(make0(unit,p$ports,rev(h$operation_sources),authorize,realize))&&length(calls)==0L)
check(err(make0(unit,p$ports,h$operation_sources,function(port)list(status="denied",oracle=FALSE),realize))&&length(calls)==0L)
for(f in c("w2d2-verify_native.R","w2d3-verify_native.R","w2g2-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C5.2 SCOPED NATIVE SHARED PRODUCER PASS; %d focused assertions; actual instrumented port invocation counts, repeated consumer record parity, source/authorization/custody refusal, unavailable propagation, W2D2/W2D3/W2G2 regressions; no arbitrary source fan-out or persistent reuse\n",k))
