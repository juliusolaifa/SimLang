args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));k<-0L
check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6C4 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){v<-tryCatch(force(x),error=function(e)e);check(inherits(v,"error")&&(is.null(code)||identical(v$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
read5<-function(n)sl_read(file.path(root,"wave5",n))
old<-read5("ExtensionBase.study.siml");new<-read5("ExtensionNext.study.siml")
oex<-read5("ExtensionBase.execute.siml");orp<-read5("ExtensionBase.report.siml")
ex0<-read5("ExtensionNext.execute.siml");rp<-read5("ExtensionNext.report.siml")
ex<-charToRaw('execute ExtensionNext {\n    store = "results/10-extension-next"\n    backend = serial\n    reuse_from = "results/10-extension-base"\n}\n')
os<-"results/10-extension-base";ds<-"results/10-extension-next";lab<-"snapshot-001";path<-tempfile("c7-origin-reuse-")
run<-function(action,slots=NULL,anchor=NULL)sl_execute(old,oex,orp,"wave5","r1","retained_origin",os,lab,path,action,slots=slots,checkpoint_anchor=anchor)
ext<-function(slots=as.integer(c(0,99,100,2000)),anchor=NULL,execute=ex,origin_ex=oex,rev="r1",origin_path=path,checkpoint=NULL)
 sl_extend(old,new,execute,rp,"wave5",rev,"r2",os,ds,lab,"extend_origin",destination_slots=slots,
   checkpoint=checkpoint,origin_execute_source=origin_ex,origin_report_source=orp,origin_snapshot_label=lab,
   origin_path=origin_path,origin_checkpoint_anchor=anchor)
mut<-function(x,a,b){t<-rawToChar(x);Encoding(t)<-"UTF-8";v<-sub(a,b,t,fixed=TRUE);stopifnot(!identical(t,v));charToRaw(enc2utf8(v))}
err(ext(execute=ex0),"PUBLIC_EXTENSION_BACKEND")
z<-run("start");check(z$declared==4000L&&z$recorded==0L)
for(a in c(0L,24L,48L,72L,96L)){
 z<-run("run",seq.int(a,min(99L,a+23L)))
 cat("C7.6C4 origin retained:",z$recorded,"of",z$declared,"\n");flush.console()
}
anchor<-z$checkpoint;check(z$recorded==100L&&anchor$recorded==100L)
inventory<-function(){
 f<-sort(list.files(path,recursive=TRUE,full.names=TRUE,all.files=TRUE))
 setNames(vapply(f,function(p)digest::digest(file=p,algo="sha256",serialize=FALSE),character(1)),f)
}
inventory0<-inventory()
err(ext(),"PUBLIC_EXTENSION_CUSTODY")
bad<-anchor;bad$sha256<-paste(rep("0",64L),collapse="")
err(ext(anchor=bad),"CHECKPOINT_DIGEST")
err(ext(anchor=anchor,origin_ex=mut(oex,"every(100","every(99")))
err(ext(anchor=anchor,rev="r3"))
err(ext(anchor=anchor,checkpoint="unused"),"PUBLIC_EXTENSION_CUSTODY")
err(ext(anchor=anchor,execute=ex0),"PUBLIC_EXTENSION_BACKEND")
a<-ext(anchor=anchor);v<-a$value;h<-v$execution$identity
check(identical(unname(h$counts),c(0L,0L,1L,4L,2L,2L,1L)))
check(identical(v$origin_custody$selected_origin_slots,c(0L,99L))&&!v$origin_custody$origin_replayed)
check(identical(v$origin_custody$anchor,anchor)&&identical(v$origin_custody$tip,z$tip))
check(identical(v$admission$custody,"trusted_local_independent_anchor")&&!a$scientific_admission&&!a$dispatch_authorized)
for(i in c(0L,99L)){
 d<-v$execution$destination[[as.character(i)]]
 check(d$data_status=="ReusedOrigin"&&d$methods$Student$status=="ReusedMethod"&&d$methods$NormalApprox$status=="NewMethod")
 check(is.null(d$methods$Student$local_candidate)&&identical(d$observation,z$state$terminal[[i+1L]]$origin[[1L]]$observation))
 check(identical(d$methods$Student$projection,z$state$terminal[[i+1L]]$origin[[1L]]$projections$Student))
}
d<-v$execution$destination[["100"]];check(d$status=="Blocked"&&d$data_status=="OriginNotRetained"&&is.null(d$observation)&&!length(d$methods))
d<-v$execution$destination[["2000"]];check(d$data_status=="NewObservation"&&all(vapply(d$methods,function(m)m$status=="NewMethod",logical(1))))
# Independent represented method references, not W5 projection helpers.
dec<-fn("sl_a4_unhex");close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-12,check.attributes=FALSE))
for(i in c(0L,99L,2000L)){
 d<-v$execution$destination[[as.character(i)]]
 x<-vapply(d$observation$sample$payload$items,function(y)dec(y$bits),numeric(1));n<-length(x)
 for(m in c("Student","NormalApprox")){
  p<-d$methods[[m]]$projection
  est<-Filter(function(y)y$role=="Estimate",p)[[1L]]$value
  ci<-Filter(function(y)y$role=="ConfidenceSet",p)[[1L]]$value
  w<-(if(m=="Student")qt(.975,n-1L)else qnorm(.975))*sd(x)/sqrt(n)
  check(close(dec(est$bits),mean(x))&&close(dec(ci$lower_bits),mean(x)-w)&&close(dec(ci$upper_bits),mean(x)+w))
 }
}
fresh<-sl_extend(old,new,ex,rp,"wave5","r1","r2",os,ds,lab,"evaluate_fresh",origin_slots=c(0L,99L),destination_slots=c(0L,99L,100L,2000L))
check(identical(v$evaluation$results,fresh$value$evaluation$results))
for(i in c("0","99","2000"))for(m in c("Student","NormalApprox"))
 check(identical(v$execution$destination[[i]]$methods[[m]]$projection,fresh$value$execution$destination[[i]]$methods[[m]]$projection))
for(row in v$evaluation$results)for(cell in row)check(cell$status=="Withheld"&&is.null(cell$value)&&is.null(cell$denominator))
check(identical(inventory0,inventory()))
check(run("run",100L,anchor)$recorded==101L)
err(ext(anchor=anchor))
check(identical(before,seed())&&identical(kind,RNGkind()))
unlink(path,recursive=TRUE)
cat(sprintf("C7.6C4 SCOPED NATIVE RETAINED ORIGIN REUSE PASS; %d focused assertions; 100 actual origin units and 101st continuation; four destination selections, two retained, one new, one blocked; zero origin replay, independent method references and fresh projection parity; source and anchor refusals; no full campaign or general admission\n",k))
