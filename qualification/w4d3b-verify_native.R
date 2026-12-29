args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave4','PrecisionStudy.study.siml'))
p<-fn('sl_w4d1_compile')(s,profile,'wave4','r1');h<-p$identity
hash<-fn('sl_w1e4_hash');advance<-fn('sl_w4d3_monitor_advance_local');initial<-fn('sl_w4d3_monitor_initial_local')
reconcile<-fn('sl_w4d3b_reconcile_local');snapshot0<-fn('sl_w4d3b_snapshot_local')
cat('W4D3B FULL PURE MONITOR PATH PARITY (NO SYNTHETIC SCIENTIFIC RECEIPTS)\n');flush.console()
d<-paste(rep('a',64),collapse='');looks<-0L;transitions<-0L
ref<-function(N,K){
    j<-as.double(0:10000);m<-N/1000;dd<-10*as.double(K)-m*j
    good<-j[1000*(dd*dd-60*abs(dd))<=18*m*j*(10000-j)]
    c(max(0,min(good)-1),min(10000,max(good)+1))
}
for(i in 1:6){
    prob<-c(0,.05,.5,.95,1,28760/30000)[i];sid<-h$scenario_order[[i]]
    m<-initial(p,sid);st<-rep('Uncovered',100000L);Kprev<-0L
    t0<-proc.time()[['elapsed']]
    for(N in seq.int(1000L,100000L,1000L)){
        K<-as.integer(floor(prob*N+1e-9));inc<-K-Kprev
        ix<-seq.int(N-999L,N);if(inc>0L)st[ix[seq_len(inc)]]<-'Covered'
        for(j in ix)m<-advance(m,j,st[[j]],d)
        v<-ref(N,K);w<-v[2]-v[1];expected<-if(w<=100)'PrecisionAchieved'else if(N==100000L)'BudgetExhausted'else'AwaitingLook'
        check(m$recorded==N&&m$covered==K&&m$status==expected)
        z<-tail(m$history,1)[[1L]];check(z$set$lower_tick==v[1]&&z$set$upper_tick==v[2]&&z$disposition==expected)
        Kprev<-K;looks<-looks+1L
        if(expected!='AwaitingLook')break
    }
    states<-st[seq_len(N)];hashes<-rep(d,N);a<-reconcile(p,sid,states,hashes,m)
    check(a$status==expected&&a$point$denominator==N&&a$point$value==K/N&&a$mcse$status=='Withheld'&&a$current_prefix_has_look)
    check(a$precision_achieved== (w<=100)&&a$cap_reached==(N==100000L)&&!a$scientific_admission&&!a$stopping_authorized)
    bad<-m;bad$covered<-as.integer(K+1L);err(reconcile(p,sid,states,hashes,bad))
    err(advance(m,N+1L,'Covered',d))
    transitions<-transitions+N
    cat('W4D3B PURE PATH:',prob,'N',N,'K',K,'ticks',w,'status',expected,'elapsed',proc.time()[['elapsed']]-t0,'\n');flush.console()
}
sid<-h$scenario_order[[1L]]
for(j in c(1L,999L,1000L,1001L)){
    st<-rep('Covered',j);st[j]<-'Unresolved';m<-initial(p,sid)
    for(k0 in seq_len(j))m<-advance(m,k0,st[[k0]],d)
    a<-reconcile(p,sid,st,rep(d,j),m)
    check(a$status=='UncertaintyUnavailable'&&a$resolved_prefix==j-1L&&is.null(a$point$value)&&!a$current_prefix_has_look)
    check(a$first_unresolved$replicate==j&&is.null(a$next_look))
    err(reconcile(p,sid,c(st,'Covered'),rep(d,j+1L),m))
}
cat('W4D3B ACTUAL PERSISTENT PREFIX TIMING AND RECONCILIATION\n');flush.console()
path<-tempfile('w4d3b-');start<-fn('sl_w4d3_start');run<-fn('sl_w4d3_run');restore<-fn('sl_w4d3_restore')
z<-start(path,p,s,profile,'wave4','r1')
a<-snapshot0(z,p);check(all(vapply(a$rows,function(r)r$recorded==0L&&r$status=='AwaitingLook',logical(1))))
elapsed<-numeric()
for(slots in list(0:3,100000:100001,4:5)){
    t0<-proc.time()[['elapsed']];z<-run(path,p,s,profile,'wave4','r1',slots)
    dt<-proc.time()[['elapsed']]-t0;elapsed<-c(elapsed,dt)
    check(all(z$status[slots+1L]=='Recorded'))
    cat('W4D3B ACTUAL BATCH:',length(slots),'elapsed',dt,'\n');flush.console()
}
t0<-proc.time()[['elapsed']];restored<-restore(path,p,s,profile,'wave4','r1')
restore_seconds<-proc.time()[['elapsed']]-t0;check(identical(z,restored))
t0<-proc.time()[['elapsed']];a<-snapshot0(restored,p);reconcile_seconds<-proc.time()[['elapsed']]-t0
check(identical(a$snapshot_id,hash(a$identity))&&identical(a$identity$rows_sha256,hash(a$rows))&&a$identity$ledger_sequence==16L)
check(identical(vapply(a$rows,function(r)r$recorded,integer(1),USE.NAMES=FALSE),c(6L,2L,0L,0L,0L,0L)))
for(i in 1:2){
    n<-a$rows[[i]]$recorded;ix<-as.integer((i-1L)*100000L+seq_len(n))
    K<-sum(vapply(z$terminal[ix],function(q)q$record$evidence$membership,integer(1)))
    check(a$rows[[i]]$covered==K&&a$rows[[i]]$next_look==1000L&&a$rows[[i]]$point$status=='Withheld'&&a$rows[[i]]$mcse$status=='Withheld')
    check(!a$rows[[i]]$current_prefix_has_look&&a$rows[[i]]$next_attempt_status=='Pending')
}
bad<-restored;bad$monitors[[1L]]$covered<-0L;bad$monitors[[1L]]$prefix_tip<-d;err(snapshot0(bad,p))
bad<-restored;bad$status[2L]<-'Pending';err(snapshot0(bad,p))
bad<-restored;bad$terminal[1L]<-list(NULL);err(snapshot0(bad,p))
check(fn('sl_w4d3b_check')(a,path,p,s,profile,'wave4','r1'))
bad<-a;bad$rows[[1L]]$point$value<-0.95;err(fn('sl_w4d3b_check')(bad,path,p,s,profile,'wave4','r1'))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W4D3B TIMING:',sum(elapsed),'seconds for 8 actual units including batch restore; structural restore',restore_seconds,'snapshot reconciliation',reconcile_seconds,'seconds; no full-look estimate claimed\n')
unlink(path,recursive=TRUE)
cat(sprintf('W4D3B SCOPED NATIVE MONITOR RECONCILIATION PASS; %d assertions; %d pure transitions, %d pure registered looks, eight actual recorded units across two scenarios, persistent prefix parity and timing, no actual monitoring look or production adaptive execution\n',k,transitions,looks))
