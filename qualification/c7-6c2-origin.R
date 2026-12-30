args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(x)get(x,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6C2 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
src<-sl_read(file.path(root,"wave5","ExtensionBase.study.siml"));dst<-sl_read(file.path(root,"wave5","ExtensionNext.study.siml"))
ex<-sl_read(file.path(root,"wave5","ExtensionBase.execute.siml"));rp<-sl_read(file.path(root,"wave5","ExtensionBase.report.siml"))
store<-"results/10-extension-base";label<-"snapshot-001";path<-tempfile("c7-origin-");cp<-tempfile("c7-copy-")
ctx<-fn("sl_c7_origin_context_local")(src,ex,rp,profile,"wave5","r1",store,label)
check(ctx$plan$identity$declared_units==4000L&&ctx$plan$identity$origin_units==4000L)
check(ctx$plan$identity$config$capacity==24000L&&is.null(ctx$destination))
call<-function(action,slots=NULL,retry=FALSE,anchor=NULL,reason=NULL,at=path,revision="r1",e=ex)
 fn("sl_c7_origin_lifecycle_local")(src,e,rp,"wave5",revision,store,label,at,action,slots,retry,anchor,reason)
z<-call("start");s<-z$state;check(s$sequence==0L&&z$binding_id==ctx$binding$binding_id)
check(s$header$retention=="replicate_results"&&s$header$checkpoint_policy=="every_100_recorded_units_r1")
check(err(call("run",1L))&&identical(s,call("restore")$state))
for(a in c(0L,24L,48L,72L,96L)){
 slots<-seq.int(a,min(98L,a+23L));z<-call("run",slots);s<-z$state
 check(is.null(z$checkpoint)&&sum(s$status=="Recorded")==tail(slots,1L)+1L&&is.null(s$active))
 cat("C7.6C2 actual origin prefix:",sum(s$status=="Recorded"),"of",s$header$declared_units,"\n");flush.console()
}
check(!file.exists(file.path(path,"checkpoint-000100.rds"))&&err(call("run",99:100)))
# Explicit interrupted begin at 99, then recover and retry. No realization on interrupted attempt.
s<-fn("sl_c5_event_append_local")(file.path(path,"events"),ctx$plan,s,"begin",99L,1L,list(retry=FALSE),fn("sl_c7_origin_validator_local")(ctx))
check(identical(call("restore")$state,s));s<-call("recover",reason="qualification_fixture")$state
check(s$status[100L]=="Interrupted"&&err(call("run",99L)))
z<-call("run",99L,retry=TRUE);s<-z$state;anchor<-z$checkpoint
check(identical(anchor$recorded,100L)&&s$sequence==202L&&s$attempts[100L]==2L)
f<-file.path(path,"checkpoint-000100.rds")
check(file.exists(f)&&identical(anchor$sha256,digest::digest(file=f,algo="sha256",serialize=FALSE)))
check(identical(s,call("restore",anchor=anchor)$state)&&err(call("restore"))&&err(call("run",100L)))
bad<-anchor;bad$sha256<-paste(rep("0",64),collapse="");check(err(call("restore",anchor=bad)))
check(err(call("restore",anchor=anchor,revision="r2")))
dir.create(cp);check(all(file.copy(list.files(path,full.names=TRUE),cp,recursive=TRUE)))
check(identical(s,call("restore",anchor=anchor,at=cp)$state))
direct<-call("run",100L,anchor=anchor)$state
check(sum(direct$status=="Recorded")==101L&&direct$sequence==204L&&identical(s$terminal[1:100],direct$terminal[1:100]))
check(identical(direct,call("restore")$state)&&err(call("restore",anchor=anchor)))
check(identical(direct,call("audit",c(0L,100L))$state))
# Independent R streams and formulas, not SimLang sampling or method helpers.
reference<-function(){
 prior<-seed();oldkind<-RNGkind()
 on.exit({do.call(RNGkind,as.list(oldkind));if(is.null(prior)){if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)}else assign(".Random.seed",prior,.GlobalEnv)},add=TRUE)
 RNGkind("L'Ecuyer-CMRG");set.seed(2026L);st<-get(".Random.seed",.GlobalEnv)
 out<-vector("list",101L)
 for(i in seq_len(101L)){
   assign(".Random.seed",st,.GlobalEnv);u<-runif(40L)
   x<-2*sqrt(-2*log(u[seq(1,40,2)]))*cos(2*pi*u[seq(2,40,2)])
   m<-mean(x);w<-qt(.975,19)*sd(x)/sqrt(20)
   out[[i]]<-list(x=x,est=m,lo=m-w,hi=m+w)
   st<-parallel::nextRNGStream(st)
 }
 out
}
refs<-reference();dec<-fn("sl_a4_unhex");close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-12,check.attributes=FALSE))
for(i in seq_len(101L)){
 q<-direct$terminal[[i]];v<-q$origin[[1L]];p<-v$projections$Student
 check(q$production_counts[["origin_data"]]==1L&&q$production_counts[["origin_methods"]]==1L)
 check(identical(q$header$slots,as.integer(i-1L))&&identical(v$observation$identity$record$slot,as.integer(i-1L)))
 check(close(vapply(v$observation$sample$payload$items,function(x)dec(x$bits),numeric(1)),refs[[i]]$x))
 ep<-Filter(function(x)x$role=="Estimate",p)[[1L]]$value
 ci<-Filter(function(x)x$role=="ConfidenceSet",p)[[1L]]$value
 check(close(dec(ep$bits),refs[[i]]$est)&&close(dec(ci$lower_bits),refs[[i]]$lo)&&close(dec(ci$upper_bits),refs[[i]]$hi))
}
# Same origin scientific evidence, independent of a future destination.
pair<-fn("sl_w5d2_context")(src,dst,profile,"wave5","r1","r2")
check(identical(ctx$plan$identity$config,pair$plan$identity$config)&&identical(ctx$plan$identity$origin_templates,pair$plan$identity$origin_templates))
for(slot in c(0L,100L)){
 x<-fn("sl_w5d2_record_local")(pair,src,dst,profile,slot)
 y<-direct$terminal[[slot+1L]]
 check(identical(unserialize(fn("sl_w5d2_bytes_local")(x))$origin,y$origin))
}
check(identical(before,seed())&&identical(kind,RNGkind()))
unlink(c(path,cp),recursive=TRUE)
cat(sprintf("C7.6C2 SCOPED NATIVE ORIGIN LIFECYCLE PASS; %d focused assertions; actual 100+1 retained units of original 4000, 101 independent samples and Student method references, anchor/explicit recovery/retry controls, two source-pair origin-record comparisons; no public reporting or general reuse admission\n",k))
