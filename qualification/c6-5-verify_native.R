args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C6.5 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind();sha<-function(x)digest::digest(x,algo="sha256",serialize=FALSE)
profile<-fn("sl_installed_profile")()
old<-new.env(parent=ns)
for(p in c("package-interface.R","report.R","w2g-report.R","w3e-report.R")){
 check(paste(digest::digest(file=file.path(root,"c6-5-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% readLines(file.path(root,"c6-5-reference","SHA256SUMS")))
 sys.source(file.path(root,"c6-5-reference",p),old)
}
caps<-sl_capabilities()
check(sum(vapply(caps$validation,function(v)v$public_execution&&v$public_reporting,logical(1)))==11L&&!caps$dispatch_authorized)
check(!caps$validation$static$public_execution&&caps$validation$sequential_precision$execution_scope=="explicit_ordered_batches_through_first_look_only")
for(n in c("sl_read","sl_parse_source","sl_compile","sl_bind_requests"))check(identical(body(fn(n)),body(old[[n]]))&&identical(formals(fn(n)),formals(old[[n]])))
key<-function(ns,study,kind,id)fn("sl_key")(kind,fn("sl_i3_path")(ns,study,id),"r1")
md<-function(src,ns,study,kind){
 f<-if(kind=="confidence")file.path(root,"PROCEDURE_METADATA.tsv")else file.path(root,"wave2","MeanTests.nominal.tsv")
 t<-read.delim(f,colClasses="character",check.names=FALSE)
 list(schema=if(kind=="confidence")"SimLang-W1D1-metadata-v0.1"else"SimLang-W2B1-metadata-v0.1",
 source_sha256=sha(src),study=key(ns,study,"study","study"),entries=lapply(seq_len(nrow(t)),function(i){
 r<-list(port=list(producer=key(ns,study,"method",t$method[i]),output=t$output[i]),target=key(ns,study,"target",t$target[i]),level=t$level[i])
 if(kind=="confidence")c(r,list(representation=t$representation[i],basis=t$basis[i]))else c(r,list(rule=t$rule[i],boundary=t$boundary[i]))
 }))
}
cases<-list(c("NormalMean","normal_estimation","wave1","results/01-normal"),
 c("MeanTests","hypothesis","wave2","results/03-testing"),c("FuturePrediction","prediction","wave2","results/05-prediction"),
 c("ComposedMean","composition","wave2","results/11-composition"),c("CustomMetric","custom_metric","wave2","results/12-custom-metric"),c("FailureAware","terminal_refusal","wave2","results/08-failure"),
 c("QuadraticOptimization","quadratic","wave3","results/07-optimization"),c("SupportRecovery","support_recovery","wave3","results/04-highdim"),
 c("RegressionComparison","regression_comparison","wave3","results/02-regression"),c("BootstrapMean","nested_bootstrap","wave4","results/06-bootstrap"),
 c("PrecisionStudy","sequential_precision","wave4","results/09-precision"))
close<-function(a,b)isTRUE(all.equal(unname(a),unname(b),tolerance=5e-12,check.attributes=FALSE))
decode<-fn("sl_a4_unhex");total<-0L
for(a in cases){
 n<-a[1];cap<-a[2];w<-a[3];store<-a[4];label<-"snapshot-001"
 p<-if(w=="wave1")file.path(root,paste0(n,".study.siml"))else file.path(root,w,paste0(n,".study.siml"))
 orig<-sl_read(p);ex<-sl_read(sub(".study.siml",".execute.siml",p,fixed=TRUE));rs<-sl_read(sub(".study.siml",".report.siml",p,fixed=TRUE))
 txt<-rawToChar(orig);Encoding(txt)<-"UTF-8"
 adaptive<-cap=="sequential_precision";s<-if(adaptive)orig else charToRaw(enc2utf8(sub("replicates = 2000","replicates = 2",txt,fixed=TRUE)))
 m<-if(cap=="normal_estimation")md(s,w,n,"confidence")else if(cap=="hypothesis")md(s,w,n,"hypothesis")else NULL
 b<-sl_bind_requests(s,ex,rs,w,"r1",cap,store,label,m);check(b$status=="RequestsBound")
 q<-b$validation$contract;h<-q$identity
 path<-tempfile("c6-5-public-")
 act<-function(action,slots=NULL,retry=FALSE,reason=NULL)sl_execute(s,ex,rs,w,"r1",cap,store,label,path,action,m,slots,retry,reason)
 report<-function()sl_report(s,ex,rs,w,"r1",cap,store,label,path,m)
 inventory<-function()setNames(vapply(list.files(path,recursive=TRUE,full.names=TRUE),function(f)digest::digest(file=f,algo="sha256",serialize=FALSE),character(1)),list.files(path,recursive=TRUE))
 z<-act("start");check(z$recorded==0L&&z$declared==h$declared_units)
 if(adaptive){err(act("run",1000L),"PUBLIC_FIRST_LOOK");err(act("run",1L))}
 # One complete reduced scenario and another pending scenario, or an
 # unchanged actual adaptive prefix below the registered first look.
 z<-act("run",0L);check(z$recorded==1L)
 partial<-report();check(partial$recorded==1L&&!partial$dispatch_authorized&&!partial$scientific_admission)
 z<-act("run",1L);check(z$recorded==2L&&z$sequence==4L)
 total<-total+z$recorded
 bytes<-inventory();r<-report();check(r$recorded==2L&&r$attempts==2L&&identical(r$columns,b$request$columns))
 check(identical(r,report())&&identical(bytes,inventory()))
 check(identical(z$state,act("restore")$state)&&!identical(r$report_id,partial$report_id))
 # C6.5-R1: adaptive prefix guard precedes generic duplicate selection.
 err(act("run",0L),if(adaptive)"W4_LEDGER_PREFIX" else "LEDGER_SELECTION");check(identical(bytes,inventory()))
 ledger<-file.path(path,"ledger")
 direct<-switch(w,wave1=fn("sl_w1g4_snapshot")(ledger,q,s,profile,w,"r1",m),
 wave2=old$sl_w2g4_snapshot(ledger,q,s,profile,w,"r1",m),
 wave3=old$sl_w3e4_snapshot(ledger,q,s,profile,w,"r1"),
 wave4=fn("sl_w4d4_snapshot")(ledger,q,s,profile,w,"r1"))
 check(identical(r$snapshot,direct)&&identical(r$identity$snapshot_id,direct$snapshot_id))
 check(all(vapply(r$rows,function(x)identical(names(x$cells),r$columns),logical(1))))
 # Independently compare the retained native records and exact scoped
 # projections; no claim of fresh independent science for all profiles.
 for(i in seq_along(r$rows)){
  x<-direct$rows[[i]];v<-r$rows[[i]]$cells
  expected<-switch(cap,normal_estimation=x,hypothesis=x$point,
   prediction=setNames(list(x$point),r$columns),composition=setNames(list(x$point),r$columns),
   custom_metric=setNames(list(x$point,x$uncertainty),r$columns),
   terminal_refusal=c(x$point$results,setNames(list(x$paired),tail(r$columns,1L))),
   quadratic=setNames(list(x$performance),r$columns),support_recovery=setNames(list(x$performance),r$columns),
   x$performance$results)
  check(identical(v,expected))
 }
 if(cap=="terminal_refusal"){
  check(length(r$summary)==length(h$scenario_order)&&identical(r$summary[[1]]$counts,direct$rows[[1]]$point$counts))
  check(r$rows[[1]]$cells[[5L]]$status==direct$rows[[1]]$point$results[[5L]]$status)
 }
 if(cap=="custom_metric")check(identical(r$rows[[1]]$cells[[2L]]$mcse,direct$rows[[1]]$uncertainty$mcse)&&!r$rows[[1]]$cells[[2L]]$population_zero_variance_established)
 if(cap=="regression_comparison")check(r$rows[[1]]$cells[["U"]]$status=="Withheld"&&is.null(r$rows[[1]]$cells[["U"]]$value))
 if(cap=="nested_bootstrap"){
  check(r$rows[[1]]$cells[["U"]]$status=="NumericalMCSEAvailable"&&!r$rows[[1]]$cells[["U"]]$uncertainty_admitted)
  K<-sum(vapply(z$state$terminal[1:2],function(x)x$record$evidence$membership,integer(1)))
  check(close(r$rows[[1]]$cells[[1L]]$value,K/2))
 }
 if(adaptive){
  check(is.null(r$declared)&&r$prospective_capacity==600000L&&r$status=="AdaptiveInProgress")
  check(r$summary[[1]]$recorded==2L&&r$summary[[1]]$next_look==1000L&&!r$summary[[1]]$stopping_authorized)
  check(all(vapply(r$rows[[1]]$cells,function(x)x$status=="Withheld"&&is.null(x$value),logical(1))))
 }
 if(cap %in% c("composition","quadratic","nested_bootstrap")){
  audit<-act("audit",0L);check(identical(audit$audited_slots,0L)&&identical(audit$state,z$state))
 }
 check(identical(bytes,inventory()))
 cat("C6.5 PUBLIC PROFILE:",cap,"actual recorded",z$recorded,"report",r$status,"exact native snapshot and cell parity\n");flush.console()
 unlink(path,recursive=TRUE)
}
check(total==22L&&identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C6.5 SCOPED NATIVE COMMON PUBLIC PROFILES PASS; %d focused assertions; eleven public profiles, 22 actual outer units including two nested bootstrap units and two unchanged adaptive-prefix units, exact native snapshot/cell parity, explicit first-look bound, no full campaign or general admission\n",k))
