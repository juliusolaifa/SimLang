args<-commandArgs(TRUE)
non_rp09<-length(args)==3L&&identical(args[[3L]],"non-rp09")
stopifnot(length(args)==2L||non_rp09)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C6.7 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind();sha<-function(x)digest::digest(x,algo="sha256",serialize=FALSE)
mut<-function(s){t<-rawToChar(s);Encoding(t)<-"UTF-8";charToRaw(enc2utf8(sub("replicates = 2000","replicates = 2",t,fixed=TRUE)))}
key<-function(kind,id){parts<-enc2utf8(c("wave1","NormalMean",id));list(kind=kind,id=paste0(paste0(nchar(parts,type="bytes"),":",parts),collapse=""),revision="r1")}
metadata<-function(s){t<-read.delim(file.path(root,"PROCEDURE_METADATA.tsv"),colClasses="character",check.names=FALSE)
 list(schema="SimLang-W1D1-metadata-v0.1",source_sha256=sha(s),study=key("study","study"),
 entries=lapply(seq_len(nrow(t)),function(i)list(port=list(producer=key("method",t$method[i]),output=t$output[i]),
 target=key("target",t$target[i]),level=t$level[i],representation=t$representation[i],basis=t$basis[i])))}
cases<-list(c("NormalMean","normal_estimation","wave1","results/01-normal"),
 c("CustomMetric","custom_metric","wave2","results/12-custom-metric"),
 c("FailureAware","terminal_refusal","wave2","results/08-failure"),
 c("BootstrapMean","nested_bootstrap","wave4","results/06-bootstrap"),
 c("PrecisionStudy","sequential_precision","wave4","results/09-precision"))
if(non_rp09)cases<-Filter(function(a)a[[2L]]!="sequential_precision",cases)
for(a in cases){
 n<-a[1L];cap<-a[2L];w<-a[3L];store<-a[4L];label<-"snapshot-001"
 p<-if(w=="wave1")file.path(root,n)else file.path(root,w,n)
 raw<-sl_read(paste0(p,".study.siml"));src<-if(cap=="sequential_precision")raw else mut(raw)
 ex<-sl_read(paste0(p,".execute.siml"));rp<-sl_read(paste0(p,".report.siml"))
 md<-if(w=="wave1")metadata(src)else NULL
 live<-tempfile("c6-7-live-");f<-tempfile("c6-7-export-")
 act<-function(action,slots=NULL)sl_execute(src,ex,rp,w,"r1",cap,store,label,live,action,md,slots)
 report<-function()sl_report(src,ex,rp,w,"r1",cap,store,label,live,md)
 inspect<-function(path=live,seals=NULL,sa=NULL)sl_inspect_report(src,ex,rp,w,"r1",cap,store,label,path,md,seals,sa)
 export<-function(action,file=f,anchor=NULL,path=live,seals=NULL,sa=NULL)
  sl_export_report(src,ex,rp,w,"r1",cap,store,label,file,action,path,md,seals,sa,anchor)
 inventory<-function()setNames(vapply(list.files(live,recursive=TRUE,full.names=TRUE),function(x)digest::digest(file=x,algo="sha256",serialize=FALSE),character(1)),list.files(live,recursive=TRUE))
 check(act("start")$recorded==0L);r0<-report();i0<-inspect()
 check(identical(i0$report_id,r0$report_id)&&identical(i0$accounting$recorded,r0$recorded))
 for(j in seq_along(r0$rows))for(col in r0$columns){
  x<-i0$rows[[j]]$cells[[col]];y<-r0$rows[[j]]$cells[[col]]
  check(identical(x$record,y)&&identical(x$status,y$status)&&identical(x$fields,names(y)))
  check(identical(x$denominator,y[intersect("denominator",names(y))])&&identical(x$reason,y[intersect("reason",names(y))]))
 }
 check(act("run",0L)$recorded==1L);r<-report();i<-inspect();saved<-inventory()
 check(identical(i,inspect())&&identical(i$identity,r$identity)&&identical(i$columns,r$columns))
 check(identical(i$summary,r[intersect("summary",names(r))])&&!i$scientific_admission&&!i$dispatch_authorized)
 for(j in seq_along(r$rows))for(col in r$columns)check(identical(i$rows[[j]]$cells[[col]]$record,r$rows[[j]]$cells[[col]]))
 err(export("publish",file=file.path(live,"projection.rds")),"PUBLIC_EXPORT_PATH")
 z<-export("publish");check(identical(z$report_id,r$report_id)&&identical(z$snapshot_id,r$identity$snapshot_id))
 b<-readBin(f,"raw",n=file.info(f)$size);check(identical(sha(b),z$sha256))
 # Read only our own producer file for the fixture, not a public import.
 q<-unserialize(b)
 check(identical(q$report,r)&&identical(q$inspection,i)&&identical(q$source,src)&&identical(q$execute_source,ex)&&identical(q$report_source,rp))
 check(isTRUE(export("verify",anchor=z)$verified)&&identical(saved,inventory()))
 err(export("publish"),"PUBLIC_EXPORT_CUSTODY")
 bad<-z;bad$sha256<-paste(rep("0",64L),collapse="");err(export("verify",anchor=bad),"PUBLIC_EXPORT_DIGEST")
 if(cap=="normal_estimation"){
  # Even with a recomputed byte anchor, a changed projection is not evidence.
  b2<-b;b2[length(b2)]<-as.raw(bitwXor(as.integer(tail(b2,1L)),1L));writeBin(b2,f)
  bad<-z;bad$sha256<-sha(b2);err(export("verify",anchor=bad),"PUBLIC_EXPORT_CONTENT")
  writeBin(b,f);check(isTRUE(export("verify",anchor=z)$verified))
 }
 if(cap=="nested_bootstrap"){
  seals<-tempfile("c6-7-seals-");dir.create(seals)
  sa<-sl_snapshot(src,ex,rp,w,"r1",cap,store,label,seals,"seal",live)
  historical<-inspect(NULL,seals,sa);g<-tempfile("c6-7-historical-")
  az<-export("publish",file=g,path=NULL,seals=seals,sa=sa)
  check(identical(historical$identity$snapshot_custody,"independently_anchored_historical_W4"))
  check(identical(historical$identity$snapshot_id,r$identity$snapshot_id)&&!identical(historical$report_id,r$report_id))
  check(act("run",1L)$recorded==2L)
  err(export("verify",anchor=z),"PUBLIC_EXPORT_IDENTITY")
  moved<-paste0(live,"-retained");check(file.rename(live,moved))
  check(identical(historical,inspect(NULL,seals,sa)))
  check(isTRUE(export("verify",file=g,anchor=az,path=NULL,seals=seals,sa=sa)$verified))
  unlink(c(moved,seals,g),recursive=TRUE)
 }else{
  check(act("run",1L)$recorded==2L)
  err(export("verify",anchor=z),"PUBLIC_EXPORT_IDENTITY")
  r2<-report();i2<-inspect()
  if(cap=="normal_estimation")check(all(vapply(i2$rows[[1L]]$cells,function(x)identical(x$denominator,list(denominator=2L)),logical(1))))
  if(cap=="custom_metric"){
   u<-i2$rows[[1L]]$cells[["U"]]
   check("mcse" %in% names(u$values)&&length(u$denominator)==0L&&identical(u$record,r2$rows[[1L]]$cells[["U"]]))
  }
  if(cap=="sequential_precision")check(is.null(i2$accounting$declared)&&i2$accounting$prospective_capacity==600000L&&
   all(vapply(i2$rows[[1L]]$cells,function(x)x$status=="Withheld"&&identical(x$denominator,list(denominator=NULL)),logical(1))))
  unlink(live,recursive=TRUE)
 }
 unlink(f)
 cat("C6.7 PROFILE:",cap,"typed inspection, independent byte anchor and stale-prefix refusal\n");flush.console()
}
check(identical(before,seed())&&identical(kind,RNGkind()))
check(identical(sl_capabilities()$report_custody$export,"sl_export_report"))
if(non_rp09){
    cat(sprintf("C6.7 NON-RP09 NATIVE REPORT INSPECTION AND EXPORT CUSTODY PASS; %d focused assertions; %d non-RP09 profiles, no sequential execution\n",k,length(cases)))
}else{
    cat(sprintf("C6.7 SCOPED NATIVE REPORT INSPECTION AND EXPORT CUSTODY PASS; %d focused assertions; five actual public profiles, complete native cell records, independent byte anchors, tampered and stale projection refusal, anchored historical W4 export; no projection admission, portable interchange or full campaign\n",k))
}
