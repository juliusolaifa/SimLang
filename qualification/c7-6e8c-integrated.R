args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
original<-sl_read(file.path(root,'wave2','FailureAware.study.siml'));txt<-rawToChar(original);Encoding(txt)<-'UTF-8'
src<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
make<-function(s=src)fn('sl_w2f2_plan')(s,profile,'wave2','r1')
run<-function(p,slots,s=src)fn('sl_w2f2_execute')(p,s,profile,'wave2','r1',slots)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
prior<-seed();kind<-RNGkind();decode<-fn('sl_a4_unhex');hash<-fn('sl_w1e4_hash')
close<-function(x,y)isTRUE(all.equal(x,y,tolerance=2e-12,check.attributes=FALSE))
full<-make(original);check(full$identity$declared_units==12000L&&full$identity$config$capacity==12000L)
p<-make();check(p$identity$declared_units==12L&&p$identity$config$capacity==12L)
check(!p$aggregation_authorized&&!p$dispatch_authorized)


# Reconcile distinct operational quantities on identical registered units.
# Timing is measured once here, never required to reproduce across calls.
static<-fn('sl_w2f1_contracts')(src,profile,'wave2','r1')
slots<-0:11
failure<-function(s=src,ss=slots,use='failure_evidence')fn('sl_c7_registered_failure_local')(s,profile,'wave2','r1',ss,static$restricted,use)
penalty<-function(s=src,ss=slots,lambda='2')fn('sl_c7_registered_penalty_local')(s,profile,'wave2','r1',ss,lambda)
runtime<-function(s=src,ss=slots)fn('sl_c7_registered_runtime_local')(s,profile,'wave2','r1',ss,static$restricted,'seconds','standalone_method_replay')
a<-failure();b<-failure(use='covers');d<-penalty();t<-runtime()
check(identical(a$plan_id,b$plan_id)&&identical(a$plan_id,d$plan_id)&&identical(a$plan_id,t$plan_id))
check(identical(d$contract$producer,t$contract$producer)&&identical(a$producer,t$contract$producer))
check(identical(d$contract$source_sha256,t$contract$source_sha256))
check(!d$source_penalty_declaration&&!t$contract$source_runtime_declaration&&!t$timing_replayable)
check(!d$scientific_admission&&!t$scientific_admission&&!d$uncertainty_authorized&&!t$uncertainty_authorized)
loss<-numeric(12L);elapsed<-numeric(12L);event<-integer(12L)
for(i in seq_along(slots)){
    x<-a$rows[[i]];y<-b$rows[[i]];z<-t$measurements[[i]]
    check(identical(x$unit,y$unit)&&identical(x$unit,z$unit)&&identical(x$slot,z$slot))
    check(identical(x$receipt_sha256,y$receipt_sha256)&&identical(x$receipt_sha256,z$receipt_sha256))
    check(identical(x$method_status,z$scientific_method_status)&&z$attempt=='Completed')
    check(x$status=='RegisteredFailureEvidenceAdmitted'&&is.null(x$membership)&&is.null(y$failure_event))
    event[i]<-x$failure_event
    if(event[i]==1L){check(is.null(y$membership)&&y$status=='Withheld');loss[i]<-2}
    else{check(y$status=='RegisteredMembershipAdmitted');loss[i]<-1-y$membership}
    elapsed[i]<-z$end-z$start
    check(z$measurement$status=='Available'&&identical(z$measurement$value,elapsed[i]))
}
check(any(event==1L)&&any(event==0L))
for(i in seq_along(d$rows)){
    j<-2L*i-c(1L,0L);q<-d$rows[[i]];v<-t$rows[[i]]
    check(identical(q$scenario,v$scenario)&&q$denominator==2L&&v$denominator==2L)
    check(identical(q$contributions,loss[j])&&close(q$value,mean(loss[j])))
    check(identical(v$contributions,elapsed[j])&&close(v$value,mean(elapsed[j])))
}
# The penalty is not a clock cost and does not change scientific identity.
d0<-penalty(lambda='0')
check(identical(d$base_snapshot_id,d0$base_snapshot_id))
check(identical(d$plan_id,d0$plan_id)&&!identical(d$contract,d0$contract))
for(i in seq_along(d0$rows)){
    j<-2L*i-c(1L,0L)
    check(close(d0$rows[[i]]$value,mean(loss[j]-2*event[j])))
}
# An incomplete roster must not change either denominator.
dp<-penalty(ss=0L);tp<-runtime(ss=0L)
check(all(vapply(dp$rows,function(x)x$status=='Withheld'&&is.null(x$denominator),logical(1))))
check(all(vapply(tp$rows,function(x)x$status=='Withheld'&&is.null(x$denominator),logical(1))))
# Nonbinary exact reference unavailable: terminal failure still observed,
# completed timing still measured; missing valid coverage remains absent.
s<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',rawToChar(src),fixed=TRUE)))
fa<-failure(s,2:3);fb<-failure(s,2:3,'covers');pp<-penalty(s,2:3);tt<-runtime(s,2:3)
check(identical(fa$plan_id,pp$plan_id)&&identical(fa$plan_id,tt$plan_id))
for(i in 1:2){
    x<-fa$rows[[i]];y<-fb$rows[[i]];z<-tt$measurements[[i]]
    check(x$status=='RegisteredFailureEvidenceAdmitted'&&is.null(y$membership)&&y$status=='Withheld')
    check(identical(x$receipt_sha256,z$receipt_sha256)&&z$measurement$status=='Available')
    v<-pp$rows[[2L]]$contributions[i]
    check(if(x$failure_event==1L)identical(v,2.0)else is.na(v))
}
check(tt$rows[[2L]]$status=='Available'&&tt$rows[[2L]]$denominator==2L)
if(any(vapply(fa$rows,function(x)x$failure_event==0L,logical(1)))){
    check(pp$rows[[2L]]$status=='Withheld')
}else{
    check(pp$rows[[2L]]$status=='Available'&&pp$rows[[2L]]$value==2)
}
bad<-d;bad$contract$penalty_bits<-fn('sl_a4_hex')(99.0)
err(fn('sl_c7_registered_penalty_check_local')(bad,src,profile,'wave2','r1',slots,'2'))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('C7.6E8C SCOPED NATIVE INTEGRATED OPERATIONAL PERFORMANCE PASS; %d focused assertions; common unit custody, penalty/runtime separation, incomplete roster and missing reference controls; no general operational admission\n',k))
