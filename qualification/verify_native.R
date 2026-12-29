args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
compile<-function(s)fn('sl_w4d1_compile')(s,profile,'wave4','r1')
hash<-fn('sl_w1e4_hash');start<-fn('sl_w4d3_start');restore<-fn('sl_w4d3_restore');run<-fn('sl_w4d3_run')
recover<-fn('sl_w4d3_recover');append0<-fn('sl_w4d3_append_local');audit<-fn('sl_w4d3_audit');eventname<-fn('sl_w1g3_event_name_local')
cat('W4D3A TRUSTED LOCAL PERSISTENCE AND ORDERED EXECUTION\n');flush.console()
for(i in 1:2){
    s<-sl_read(file.path(root,'wave4',paste0(c('BootstrapMean','PrecisionStudy')[i],'.study.siml')))
    if(i==1L){txt<-rawToChar(s);Encoding(txt)<-'UTF-8';s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))}
    p<-compile(s);h<-p$identity;ctx<-fn('sl_w4d2_context_local')(p,s,profile,'wave4','r1')
    path<-tempfile('w4d3-');z<-start(path,p,s,profile,'wave4','r1')
    readstate<-function()restore(path,p,s,profile,'wave4','r1')
    do_run<-function(slots,retry=FALSE)run(path,p,s,profile,'wave4','r1',slots,retry)
    do_audit<-function(slots)audit(path,p,s,profile,'wave4','r1',slots)
    check(z$sequence==0L&&all(z$status=='Pending')&&identical(z,readstate()))
    check(identical(eventname(z$header,c(1L,999999L,1000000L,9600000L)),c('e-00000001.rds','e-00999999.rds','e-01000000.rds','e-09600000.rds')))
    check(identical(eventname(fn('sl_w1g3_header')(p),1L),'e-000001.rds'))
    err(start(path,p,s,profile,'wave4','r1'));err(do_run(c(0L,0L)));err(do_run(h$declared_units))
    if(i==2L){err(do_run(1L));err(do_run(c(0L,2L)));err(do_run(c(0L,100000L)));check(identical(z,readstate()))}
    slot<-if(i==1L)1L else 0L
    z<-append0(path,p,ctx,z,'begin',slot,1L,list(retry=FALSE))
    check(identical(z,readstate())&&identical(z$active,list(slot=slot,attempt=1L)))
    err(do_run(0L));z<-recover(path,p,s,profile,'wave4','r1','fixture_interruption')
    check(z$status[slot+1L]=='Interrupted'&&z$attempts[slot+1L]==1L&&is.null(z$active))
    err(do_run(slot));z<-do_run(slot,TRUE)
    if(z$status[slot+1L]!='Recorded')stop('retry interrupted: ',readRDS(file.path(path,eventname(z$header,z$sequence)))$record$detail$reason)
    other<-1L-slot;z<-do_run(other)
    if(z$status[other+1L]!='Recorded')stop('execution interrupted: ',readRDS(file.path(path,eventname(z$header,z$sequence)))$record$detail$reason)
    check(z$sequence==6L&&identical(z$status[1:2],rep('Recorded',2))&&identical(z,readstate()))
    check(z$attempts[slot+1L]==2L&&z$attempts[other+1L]==1L)
    err(do_run(0L));err(do_audit(2L));check(do_audit(0L))
    if(i==2L){
        m<-z$monitors[[1L]]
        check(m$recorded==2L&&m$resolved_prefix==2L&&m$next_look==1000L&&m$status=='AwaitingLook'&&length(m$history)==0L)
        check(m$covered==sum(vapply(z$terminal[1:2],function(q)q$record$evidence$membership,integer(1))))
        check(z$monitors[[2L]]$recorded==0L)
        err(do_run(3L));check(identical(z,readstate()))
    }else check(length(z$monitors)==0L)
    f<-file.path(path,eventname(z$header,6L));ev<-readRDS(f);bad<-ev
    bad$record$detail$record$evidence$membership<-1L-bad$record$detail$record$evidence$membership
    bad$record$detail$sha256<-hash(bad$record$detail$record);bad$sha256<-hash(bad$record)
    saveRDS(bad,f,version=3,compress=FALSE);err(readstate());saveRDS(ev,f,version=3,compress=FALSE)
    f2<-file.path(path,eventname(z$header,2L));old2<-readRDS(f2);unlink(f2);err(readstate());saveRDS(old2,f2,version=3,compress=FALSE)
    orphan<-file.path(path,'.simlang-w1g3-fixture');writeLines('partial',orphan)
    check(identical(readstate()$orphans,basename(orphan)));unlink(orphan);check(identical(z,readstate()))
    if(i==2L){
        f1<-file.path(path,eventname(z$header,1L));old1<-readRDS(f1);bad<-old1;bad$record$slot<-1L;bad$sha256<-hash(bad$record)
        saveRDS(bad,f1,version=3,compress=FALSE);err(readstate());saveRDS(old1,f1,version=3,compress=FALSE)
        check(identical(z,readstate()))
    }
    cat('W4D3A PROFILE:',h$capability,'2 recorded units; 3 attempts; events',z$sequence,'\n');flush.console()
    unlink(path,recursive=TRUE)
}
cat('W4D3A PURE MONITOR BOUNDARIES (NOT SCIENTIFIC RECEIPTS)\n');flush.console()
advance<-fn('sl_w4d3_monitor_advance_local');m0<-fn('sl_w4d3_monitor_initial_local')(p,h$scenario_order[[1L]])
d<-paste(rep('a',64),collapse='');m<-advance(m0,1L,'Covered',d)
check(m$recorded==1L&&m$covered==1L&&m$resolved_prefix==1L)
err(advance(m,3L,'Covered',d));err(advance(m,1L,'Covered',d))
u<-advance(m,2L,'Unresolved',d);check(u$status=='UncertaintyUnavailable'&&is.null(u$covered)&&u$resolved_prefix==1L&&is.null(u$next_look))
err(advance(u,3L,'Covered',d))
for(v in list(c(3000L,3000L),c(30000L,28760L),c(100000L,50000L),c(100000L,100000L))){
    N<-v[1];K<-v[2];m<-m0;m$recorded<-m$resolved_prefix<-N-1L;m$covered<-K-1L;m$next_look<-N
    a<-advance(m,N,'Covered',d);ref<-fn('sl_w4c2_counts_local')(N,K)
    check(identical(a$last_qualified_look,ref)&&a$covered==K&&a$recorded==N)
    check(a$status==if(ref$attained)'PrecisionAchieved'else'BudgetExhausted')
    check(is.null(a$next_look));err(advance(a,N+1L,'Covered',d))
}
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W4D3A INHERITED W3E3/W2G3 AND W4C3 REGRESSIONS\n');flush.console()
for(runner in c('w3e3-verify_native.R','w4c3-verify_native.R')){
    status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,runner)),shQuote(root),shQuote(normalizePath(args[2]))))
    check(identical(status,0L)||identical(status,0))
}
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4D3A SCOPED NATIVE PERSISTENT ORDERED LEDGER PASS; %d assertions; four actual recorded units, six attempts, recovery and audit, filename capacity, adaptive prefix guards and pure boundary controls; inherited ledger/controller regression; no actual full monitoring look or scalable production claim\n',k))
