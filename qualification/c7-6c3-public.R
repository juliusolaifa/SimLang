args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6C3 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
src<-sl_read(file.path(root,"wave5","ExtensionBase.study.siml"));ex<-sl_read(file.path(root,"wave5","ExtensionBase.execute.siml"));rp<-sl_read(file.path(root,"wave5","ExtensionBase.report.siml"))
store<-"results/10-extension-base";lab<-"snapshot-001";cap<-"retained_origin";path<-tempfile("c7-public-");smallpath<-tempfile("c7-small-");export<-tempfile("c7-report-")
mut<-function(x,a,b){t<-rawToChar(x);Encoding(t)<-"UTF-8";v<-sub(a,b,t,fixed=TRUE);stopifnot(!identical(t,v));charToRaw(enc2utf8(v))}
caps<-sl_capabilities();check(length(caps$validation)==13L&&caps$validation[[cap]]$public_execution&&caps$validation[[cap]]$public_reporting)
v<-sl_validate(src,"wave5","r1",cap);check(v$status=="ProspectivePlanValidated"&&v$contract$identity$declared_units==4000L&&!v$dispatch_authorized)
b<-sl_bind_requests(src,ex,rp,"wave5","r1",cap,store,lab);check(b$status=="RequestsBound"&&b$request$periodic_policy$every==100L&&!b$filesystem_action)
badex<-mut(ex,"every(100","every(99")
check(sl_bind_requests(src,badex,rp,"wave5","r1",cap,store,lab)$status=="RequestRefused")
run<-function(action,slots=NULL,anchor=NULL,s=src,p=path,e=ex)sl_execute(s,e,rp,"wave5","r1",cap,store,lab,p,action,slots=slots,checkpoint_anchor=anchor)
report<-function(s=src,p=path,anchor=NULL)sl_report(s,ex,rp,"wave5","r1",cap,store,lab,p,checkpoint_anchor=anchor)
check(err(run("start",e=badex))&&!file.exists(path))
z<-run("start");check(z$binding_id==b$request$origin_binding_id&&z$recorded==0L)
r0<-report();check(r0$recorded==0L&&identical(r0$columns,c("R","C"))&&r0$status=="PerformanceIncomplete")
withheld<-function(r,n){check(r$recorded==n&&r$declared==4000L&&r$status=="PerformanceIncomplete")
 for(row in r$rows)for(cell in row$cells)check(cell$status=="Withheld"&&is.null(cell$value)&&is.null(cell$denominator))}
withheld(r0,0L)
for(a in c(0L,24L,48L,72L,96L)){
 z<-run("run",seq.int(a,min(99L,a+23L)))
 cat("C7.6C3 actual public prefix:",z$recorded,"of",z$declared,"\n");flush.console()
}
anchor<-z$checkpoint;check(z$recorded==100L&&anchor$recorded==100L)
check(err(report())&&err(run("restore"))&&err(run("run",100L)))
bad<-anchor;bad$sha256<-paste(rep("0",64),collapse="");check(err(report(anchor=bad)))
r100<-report(anchor=anchor);withheld(r100,100L)
check(r100$snapshot$identity$plan_id==z$plan_id&&r100$identity$operational_tip==z$state$tip)
i100<-sl_inspect_report(src,ex,rp,"wave5","r1",cap,store,lab,path,checkpoint_anchor=anchor)
check(identical(i100$rows[[1L]]$cells$R$record,r100$rows[[1L]]$cells$R))
a100<-sl_export_report(src,ex,rp,"wave5","r1",cap,store,lab,export,"publish",path,checkpoint_anchor=anchor)
check(isTRUE(sl_export_report(src,ex,rp,"wave5","r1",cap,store,lab,export,"verify",path,anchor=a100,checkpoint_anchor=anchor)$verified))
z1<-run("run",100L,anchor);check(z1$recorded==101L&&identical(z$state$terminal[1:100],z1$state$terminal[1:100]))
r1<-report();withheld(r1,101L);check(r1$report_id!=r100$report_id&&r1$snapshot$identity$plan_id==z1$plan_id)
check(err(sl_export_report(src,ex,rp,"wave5","r1",cap,store,lab,export,"verify",path,anchor=a100)))
# Complete reduced fixture retains both original scientific scenarios and procedures.
small<-mut(src,"replicates = 2000","replicates = 2")
run("start",s=small,p=smallpath);zz<-run("run",0:3,s=small,p=smallpath);rr<-report(small,smallpath)
check(zz$recorded==4L&&rr$recorded==4L&&rr$status=="PerformanceAvailable")
reference<-function(){
 prior<-seed();oldkind<-RNGkind();on.exit({do.call(RNGkind,as.list(oldkind));if(is.null(prior)){if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)}else assign(".Random.seed",prior,.GlobalEnv)},add=TRUE)
 RNGkind("L'Ecuyer-CMRG");set.seed(2026L);st<-get(".Random.seed",.GlobalEnv);out<-list()
 for(n in c(20L,50L)){
   est<-numeric(2);cover<-logical(2)
   for(i in 1:2){
      assign(".Random.seed",st,.GlobalEnv);u<-runif(2*n)
      x<-2*sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)])
      est[i]<-mean(x);w<-qt(.975,n-1)*sd(x)/sqrt(n);cover[i]<-est[i]-w<=0&&est[i]+w>=0
      st<-parallel::nextRNGStream(st)
   }
   out[[length(out)+1L]]<-c(R=sqrt(mean(est^2)),C=mean(cover))
 };out
}
ref<-reference()
for(i in 1:2)for(n in c("R","C")){
 cell<-rr$rows[[i]]$cells[[n]]
 check(cell$status=="Available"&&cell$denominator==2L&&isTRUE(all.equal(cell$value,unname(ref[[i]][n]),tolerance=2e-12)))
}
check(err(sl_report(src,ex,rp,"wave5","r1","normal_estimation",store,lab,path,checkpoint_anchor=anchor)))
check(identical(before,seed())&&identical(kind,RNGkind()))
unlink(c(path,smallpath,export),recursive=TRUE)
cat(sprintf("C7.6C3 SCOPED NATIVE PUBLIC ORIGIN PASS; %d focused assertions; actual original 100+1 public lifecycle and anchored report/inspection/export, 4 reduced complete units and independent RMSE/coverage references; no general reuse or full campaign\n",k))
