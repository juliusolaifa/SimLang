args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C5.5 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("serial.R","w5d-checkpoint.R")){
 h<-readLines(file.path(root,"c5-5-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c5-5-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c5-5-reference",p),old)
}
profile<-fn("sl_installed_profile")()
src<-lapply(c("ExtensionBase","ExtensionNext"),function(n)sl_read(file.path(root,"wave5",paste0(n,".study.siml"))))
ctx<-fn("sl_w5d2_context")(src[[1L]],src[[2L]],profile,"wave5","r1","r2")
check(ctx$plan$identity$origin_units==4000L&&ctx$plan$identity$destination_units==9000L)
plan<-fn("sl_w5d3_plan_local")(ctx);validator<-fn("sl_w5d3_validator_local")(ctx)
path<-tempfile("c5-5-origin-");copy<-tempfile("c5-5-resume-");out<-tempfile("c5-5-state-")
s<-fn("sl_w5d3_start_local")(path,ctx)
run<-function(s,slots,retry=FALSE,anchor=NULL)fn("sl_w5d3_run_local")(path,ctx,src[[1L]],src[[2L]],profile,s,slots,retry,anchor)
scan<-function()fn("sl_w5d3_scan_local")(path,ctx)
check(identical(s,scan()))
check(err(run(s,1L))&&s$sequence==0L)
for(a in c(0L,24L,48L,72L,96L)){
 slots<-seq.int(a,min(98L,a+23L));z<-run(s,slots);s<-z$state
 check(is.null(z$checkpoint)&&sum(s$status=="Recorded")==tail(slots,1L)+1L&&is.null(s$active))
 cat("C5.5 actual origin prefix:",sum(s$status=="Recorded"),"of",plan$identity$declared_units,"\n");flush.console()
}
check(sum(s$status=="Recorded")==99L&&!file.exists(file.path(path,"checkpoint-000100.rds")))
check(err(run(s,99:100)))
# One simulated interruption at the durable begin boundary. No scientific
# invocation on the interrupted attempt; retained records unchanged.
app<-fn("sl_c5_event_append_local")
s<-app(file.path(path,"events"),plan,s,"begin",99L,1L,list(retry=FALSE),validator)
check(identical(s,scan())&&identical(s$active,list(slot=99L,attempt=1L)))
s<-app(file.path(path,"events"),plan,s,"interrupt",99L,1L,list(reason="qualification_fixture"),validator)
check(err(run(s,99L))&&s$status[100L]=="Interrupted")
z<-run(s,99L,TRUE);s<-z$state;anchor<-z$checkpoint
check(identical(anchor$recorded,100L)&&s$sequence==202L&&s$attempts[100L]==2L)
check(sum(s$status=="Recorded")==100L&&is.null(s$active))
f<-file.path(path,"checkpoint-000100.rds")
check(file.exists(f)&&identical(anchor$sha256,digest::digest(file=f,algo="sha256",serialize=FALSE)))
check(identical(s,fn("sl_w5d3_restore_local")(path,ctx,anchor)))
q<-readRDS(f);check(q$recorded==100L&&q$sequence==202L&&identical(q$tip,s$tip)&&length(q$evidence_sha256)==100L)
counts<-vapply(s$terminal[1:100],function(x)x$production_counts[["origin_data"]],integer(1))
methods<-vapply(s$terminal[1:100],function(x)x$production_counts[["origin_methods"]],integer(1))
check(sum(counts)==100L&&sum(methods)==100L)
check(err(run(s,100L))&&err(fn("sl_c5_checkpoint_seal_local")(path,s)))
bad<-anchor;bad$sha256<-paste(rep("0",64),collapse="")
check(err(fn("sl_w5d3_restore_local")(path,ctx,bad)))
# Copy the exact 100-unit prefix for a separate-process restart, not a
# second 100-unit campaign. Compare both independently executed suffixes.
dir.create(copy);check(all(file.copy(list.files(path,full.names=TRUE),copy,recursive=TRUE)))
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c5-5-resume-child.R")),shQuote(root),shQuote(lib),shQuote(copy),anchor$sha256,shQuote(out)))
check(identical(status,0L)&&file.exists(out))
resumed<-readRDS(out);direct<-run(s,100L,FALSE,anchor)$state
check(identical(direct,resumed)&&identical(s$terminal[1:100],direct$terminal[1:100]))
check(sum(direct$status=="Recorded")==101L&&direct$sequence==204L)
check(identical(direct,scan()))
for(i in 203:204){
 nm<-fn("sl_c5_event_name_local")(s$header,as.integer(i))
 check(identical(readBin(file.path(path,"events",nm),"raw",n=1024^2),readBin(file.path(copy,"events",nm),"raw",n=1024^2)))
}
# Exact-boundary restore refuses trailing or deleted events, not silent
# reconstitution. Existing per-event scan remains available internally.
check(err(fn("sl_w5d3_restore_local")(path,ctx,anchor)))
for(i in 203:204)unlink(file.path(copy,"events",fn("sl_c5_event_name_local")(s$header,as.integer(i))))
check(identical(s,fn("sl_w5d3_restore_local")(copy,ctx,anchor)))
unlink(file.path(copy,"events",fn("sl_c5_event_name_local")(s$header,202L)))
check(err(fn("sl_w5d3_restore_local")(copy,ctx,anchor)))
# Compare one real retained record with independently recomputed parent.
p0<-old$sl_w5d2_record_local(ctx,src[[1L]],src[[2L]],profile,0L)
check(identical(unserialize(old$sl_w5d2_bytes_local(p0)),s$terminal[[1L]]))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat("C5.5 ACTUAL CHECKPOINT: original 4000-unit roster, 100 data and 100 method records, 101st independently continued in both paths, one interrupted begin, 202 prefix events, retained receipts unchanged\n");flush.console()
unlink(c(path,copy,out),recursive=TRUE)
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"w5d2-verify_native.R")),shQuote(root),shQuote(lib))),0L))
cat(sprintf("C5.5 SCOPED NATIVE PERIODIC CHECKPOINT PASS; %d focused assertions; actual every-100 boundary, separate-process exact-prefix continuation and independent suffix parity, anchored refusal and W5D2 regression; no full campaign or general checkpoint durability\n",k))
