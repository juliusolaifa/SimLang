args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C5.3 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("randomization.R","w4b-contracts.R","w4b-sampling.R","w4d-task.R","w5b-allocation.R")){
 h<-readLines(file.path(root,"c5-3-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c5-3-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c5-3-reference",p),old)
}
child<-fn("sl_c5_reserved_child");chunks<-fn("sl_c5_reserved_chunks");ledger<-fn("sl_c5_reserved_ledger_check")
for(G in 1:8)for(n in 1:9)for(w in 1:4){
 budget<-as.integer(G*n*w)
 spans<-unlist(lapply(seq_len(G),function(j)lapply(seq_len(n),function(i)child(G,n,w,budget,j,i))),recursive=FALSE)
 check(identical(vapply(spans,function(a)a$first_offset,integer(1)),as.integer(seq.int(0L,budget-1L,by=w))))
 check(identical(vapply(spans,function(a)a$last_offset,integer(1)),as.integer(seq.int(w-1L,budget-1L,by=w))))
 check(all(vapply(spans,function(a)a$budget==w,logical(1))))
}
check(err(child(2L,3L,4L,23L,1L,1L)));check(err(child(2L,3L,4L,24L,3L,1L)))
check(err(child(2L,3L,4L,24L,1L,4L)));check(err(child(2L,3L,4L,24L,1,1L)))
check(err(child(1000000L,2147483647L,2147483647L,2147483647L,1L,1L)))
for(n in c(2L,3L,20L,50L,99L,100L)){
 pr<-fn("sl_w4b1_procedure")(n);g<-pr$randomization
 for(j in c(1L,2L,499L,998L,999L))for(i in unique(c(1L,2L,n))){
  z<-fn("sl_w4b1_child_local")(pr,j,i)
  check(identical(z,old$sl_w4b1_child_local(pr,j,i)))
  check(z$first_offset==4*((j-1)*n+i-1)&&z$last_offset==z$first_offset+3L)
 }
 ss<-chunks(999L,g$steps_per_resample,g$budget)
 # Independent group-to-chunk labels, no production chunk implementation.
 labels<-ceiling(seq_len(999L)/floor(100000/(4*n)))
 ref<-split(seq_len(999L),labels)
 check(length(ss)==length(ref))
 for(i in seq_along(ss)){
  a<-ss[[i]];v<-ref[[i]]
  check(identical(a,list(first=min(v),last=max(v),offset=as.integer((min(v)-1)*4*n),steps=as.integer(length(v)*4*n))))
 }
 z<-lapply(ss,function(a)list(first_inner=a$first,last_inner=a$last,first_offset=a$offset,primitive_steps=a$steps,numerators_sha256=paste(rep("a",64L),collapse=""),failed_count=0L))
 check(ledger(z,999L,n,4L,g$budget,0L))
 bad<-z;bad[[1L]]$first_offset<-1L;check(err(ledger(bad,999L,n,4L,g$budget,0L)))
 bad<-z;bad[[1L]]$primitive_steps<-bad[[1L]]$primitive_steps-4L;check(err(ledger(bad,999L,n,4L,g$budget,0L)))
 bad<-z;bad[[1L]]$numerators_sha256<-"bad";check(err(ledger(bad,999L,n,4L,g$budget,0L)))
 bad<-z;bad[[1L]]$failed_count<-1L;check(err(ledger(bad,999L,n,4L,g$budget,0L)))
 check(ledger(bad,999L,n,4L,g$budget,1L))
 check(err(ledger(z[-1L],999L,n,4L,g$budget,0L)))
 if(length(z)>1L)check(err(ledger(rev(z),999L,n,4L,g$budget,0L)))
}
check(err(chunks(999L,80L,79919L)));check(err(chunks(1L,100001L,100001L)))
profile<-fn("sl_installed_profile")()
txt<-rawToChar(sl_read(file.path(root,"wave4","BootstrapMean.study.siml")));Encoding(txt)<-"UTF-8"
src<-charToRaw(enc2utf8(sub("replicates = 2000","replicates = 2",txt,fixed=TRUE)))
p<-fn("sl_w4d1_compile")(src,profile,"wave4","r1");ctx<-fn("sl_w4d2_context_local")(p,src,profile,"wave4","r1")
check(identical(p$native,old$sl_w4b2_plan(src,profile,"wave4","r1")))
for(slot in c(0L,1L,4L,8L,11L))check(identical(fn("sl_w4b2_task_local")(p$native,slot),old$sl_w4b2_task_local(p$native,slot)))
# Actual full 999-resample native unit and exact predecessor replay,
# plus refusal of an inconsistent full chunk ledger before compaction.
q<-fn("sl_w4d2_native_local")(p,ctx,profile,0L)
t<-fn("sl_w4d1_task_local")(p,0L)
z<-q$generation$receipt$resampling;pr<-ctx$scenarios[[1L]]$procedure
r<-old$sl_w4b2_resample_local(p$identity$config,z$start$record,pr)
check(identical(r,z))
a<-fn("sl_w4d2_compact_local")(p,ctx,t,q)
check(identical(a,old$sl_w4d2_compact_local(p,ctx,t,q)))
check(a$record$evidence$inner$completed_means==999L&&length(a$record$streams)==2L)
bad<-q;bad$generation$receipt$resampling$chunks[[1L]]$first_offset<-1L
hash<-fn("sl_w1e4_hash")
bad$generation$receipt_sha256<-hash(bad$generation$receipt)
bad$contribution$generation_sha256<-bad$generation$receipt_sha256
bad$contribution_sha256<-hash(bad$contribution)
check(err(fn("sl_w4d2_compact_local")(p,ctx,t,bad)))
for(f in c("w4b2-verify_native.R","w4d2-verify_native.R","w5b2-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C5.3 SCOPED NATIVE NESTED RESERVATION PASS; %d focused assertions; independent child offsets and chunk partition, exact old native resampling/compaction parity, chunk ledger mutation refusals and W4B2/W4D2/W5B2 regression; no general coupling or independence qualification\n",k))
