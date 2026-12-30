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

duration<-fn('sl_c7_runtime_duration_local');reduce<-fn('sl_c7_runtime_reduce_local')
# Independent arithmetic: exact dyadic clock differences, incomplete
# attempts, reversed clocks, zero durations, fixed roster reduction.
for(a in c(0,0.5,2,100))for(b in c(0,0.5,2,100)){
    z<-duration(a,b,'Completed')
    if(b>=a)check(z$status=='Available'&&identical(z$value,b-a))
    else check(z$status=='Withheld'&&is.null(z$value)&&z$reason=='clock_reversal')
}
for(status in c('Interrupted','NotStarted','Diagnostic')){
    z<-duration(NULL,NULL,status);check(z$status=='Withheld'&&is.null(z$value))
    err(duration(0,1,status))
}
err(duration(0,Inf,'Completed'));err(duration(-1,0,'Completed'));err(duration(0,1,'Forged'))
for(a in c(NA_real_,0,0.5,4))for(b in c(NA_real_,0,0.5,4))for(d in c(NA_real_,0,0.5,4)){
    v<-c(a,b,d);z<-reduce(v,3L,3L)
    if(anyNA(v))check(z$status=='Withheld'&&is.null(z$denominator)&&is.null(z$value))
    else check(z$status=='Available'&&z$denominator==3L&&close(z$value,mean(v)))
}
err(reduce(c(1,2),2L,1L));err(reduce(c(1,-2),2L,2L))
static<-fn('sl_w2f1_contracts')(src,profile,'wave2','r1')
view<-function(slots=0:11,method=static$restricted,unit='seconds',cost='standalone_method_replay')
    fn('sl_c7_registered_runtime_local')(src,profile,'wave2','r1',slots,method,unit,cost)
r<-view()
check(length(r$measurements)==12L&&length(r$rows)==6L&&!r$timing_replayable&&!r$scientific_admission)
check(identical(r$contract$producer,static$restricted)&&!r$contract$schedule_invariant)
expected<-run(p,0:11)
for(i in seq_along(r$measurements)){
    m<-r$measurements[[i]];e<-expected[[i]]
    check(identical(m$unit,e$receipt$unit)&&identical(m$receipt_sha256,e$receipt_sha256))
    check(m$attempt=='Completed'&&m$method_replay_verified&&identical(m$scientific_method_status,e$receipt$restricted$status))
    check(m$measurement$status=='Available'&&is.finite(m$measurement$value)&&m$measurement$value>=0)
    check(identical(m$measurement$value,m$end-m$start))
}
check(any(vapply(r$measurements,function(x)x$scientific_method_status=='TerminalScientificFailure',logical(1))))
for(i in seq_along(r$rows)){
    z<-r$rows[[i]];v<-vapply(r$measurements[2L*i-c(1L,0L)],function(x)x$measurement$value,numeric(1))
    check(z$status=='Available'&&z$denominator==2L&&identical(z$contributions,v)&&close(z$value,mean(v)))
}
a<-view(0L,static$regular)
check(identical(a$contract$producer,static$regular)&&a$measurements[[1L]]$scientific_method_status=='Valid')
check(all(vapply(a$rows,function(x)x$status=='Withheld'&&is.null(x$denominator),logical(1))))
err(view(unit='milliseconds'));err(view(cost='shared'));err(view(cost='incremental'));err(view(slots=c(0L,0L)))
err(view(method=static$target))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('C7.6E8B SCOPED NATIVE OPERATIONAL RUNTIME PASS; %d focused assertions; explicit elapsed scope, actual standalone replay, terminal refusal cost, interruption and roster controls; no schedule invariance\n',k))
