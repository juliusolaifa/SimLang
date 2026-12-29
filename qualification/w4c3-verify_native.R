args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave4','PrecisionStudy.study.siml'))
sr<-read.delim(file.path(root,'wave4','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='PrecisionStudy'&sr$kind=='study']))
compile<-function(s)fn('sl_w4c2_contract')(s,profile,'wave4','r1')
p<-compile(s);pr<-fn('sl_w4c2_procedure')();hash<-fn('sl_w1e4_hash')
counts<-fn('sl_w4c2_counts_local')
open<-fn('sl_w4c3_open');append0<-fn('sl_w4c3_append_local');restore<-fn('sl_w4c3_restore_local');verify<-fn('sl_w4c3_check')
sid<-p$identity$rows[[1L]]$scenario
initial<-open(p,s,profile,'wave4','r1',sid)
check(initial$identity$status=='AwaitingLook'&&initial$identity$recorded==0L&&initial$identity$next_look==1000L&&length(initial$history)==0L)
check(identical(initial$state_id,hash(initial$identity))&&!initial$stopping_authorized&&!initial$scientific_admission&&!initial$dispatch_authorized)
add<-function(a,states,first=a$identity$recorded+1L,scenario=sid)append0(a,p,scenario,first,states)
# Independent whole-grid arithmetic for each declared look, no candidate solver.
ref<-function(N,K){
    j<-as.double(0:10000);m<-N/1000;d<-10*as.double(K)-m*j
    v<-j[1000*(d*d-60*abs(d))<=18*m*j*(10000-j)]
    c(max(0,min(v)-1),min(10000,max(v)+1))
}
cat('W4C3 ORDERED PREFIX, EXACT LOOKS AND RESTART CONTROLS\n');flush.console()
a<-add(initial,rep('Covered',400L))
check(a$identity$recorded==400L&&a$identity$next_look==1000L&&length(a$history)==0L&&is.null(a$last_qualified_look))
err(add(a,rep('Covered',601L)));err(add(a,'Covered',400L));err(add(a,'Covered',402L));err(add(a,'Pending'));err(add(a,NA_character_))
a<-add(a,rep('Covered',600L))
check(a$identity$recorded==1000L&&a$identity$next_look==2000L&&length(a$history)==1L&&a$history[[1L]]$K==1000L)
check(identical(a,restore(p,sid,a$blocks))&&verify(a,p,s,profile,'wave4','r1',sid))
# In-memory serialization/reconstruction is not a disk durability test.
a<-unserialize(serialize(a,NULL,version=3L));check(identical(a,restore(p,sid,a$blocks)))
a<-add(a,rep('Covered',1000L));check(a$identity$status=='AwaitingLook'&&a$identity$next_look==3000L)
a<-add(a,rep('Covered',1000L));check(a$identity$status=='PrecisionAchieved'&&a$identity$recorded==3000L&&a$precision_achieved&&!a$cap_reached)
check(a$point$value==1&&a$point$denominator==3000L&&a$mcse$status=='Withheld'&&is.null(a$mcse$value))
err(add(a,'Covered'));check(verify(a,p,s,profile,'wave4','r1',sid))
for(st in c('Unresolved','TerminalScientificFailure','ValidReferenceUnavailable')){
    a<-add(initial,c(rep('Covered',999L),st))
    check(a$identity$status=='UncertaintyUnavailable'&&a$identity$recorded==1000L&&a$identity$resolved_prefix==999L&&is.null(a$identity$covered))
    check(a$identity$first_unresolved$replicate==1000L&&a$identity$first_unresolved$state==st&&is.null(a$history[[1L]]$set)&&is.null(a$point$value))
    check(is.null(a$identity$next_look)&&!a$precision_achieved&&!a$cap_reached&&a$mcse$status=='Withheld')
    err(add(a,'Covered'));check(identical(a,restore(p,sid,a$blocks)))
}
a<-add(initial,c('Covered','Unresolved','Uncovered'));check(a$identity$status=='UncertaintyUnavailable'&&a$identity$resolved_prefix==1L&&length(a$history)==0L)
cat('W4C3 DETERMINISTIC WHOLE-SCHEDULE DECISION REFERENCES\n');flush.console()
paths<-c(0,.05,.5,.95,1,28760/30000)
for(i in seq_along(paths)){
    prob<-paths[i];scenario<-p$identity$rows[[i]]$scenario
    a<-open(p,s,profile,'wave4','r1',scenario);Kprev<-0L
    for(N in seq.int(1000L,100000L,1000L)){
        K<-as.integer(floor(prob*N+1e-9));inc<-K-Kprev
        st<-c(rep('Covered',inc),rep('Uncovered',1000L-inc))
        a<-append0(a,p,scenario,N-999L,st)
        v<-ref(N,K);w<-v[2]-v[1];expected<-if(w<=100)'PrecisionAchieved'else if(N==100000L)'BudgetExhausted'else'AwaitingLook'
        last<-tail(a$history,1)[[1L]]
        check(a$identity$recorded==N&&a$identity$covered==K&&a$identity$resolved_prefix==N)
        check(last$N==N&&last$K==K&&last$set$lower_tick==v[1]&&last$set$upper_tick==v[2]&&last$set$width_ticks==w)
        check(a$identity$status==expected&&last$disposition==expected&&identical(a$precision_achieved,w<=100))
        check(identical(a$state_id,hash(a$identity))&&identical(a$identity$history_sha256,hash(a$history)))
        Kprev<-K
        if(expected!='AwaitingLook')break
    }
    check(a$point$denominator==N&&a$point$value==K/N&&a$mcse$status=='Withheld'&&!a$point$unbiasedness_established)
    check(identical(a,restore(p,scenario,a$blocks))&&verify(a,p,s,profile,'wave4','r1',scenario))
    if(i==3L)check(N==100000L&&a$cap_reached&&!a$precision_achieved&&a$unmet_goal)
    if(i==6L)check(N==30000L&&K==28760L&&a$last_qualified_look$width_ticks==100L&&a$precision_achieved)
    err(append0(a,p,scenario,N+1L,'Covered'))
    cat('W4C3 PATH:',prob,'N',N,'K',K,'width ticks',w,'disposition',a$identity$status,'\n');flush.console()
}
# Explicit mutations: no implicit admission, rehashed gap or cross-scenario reuse.
b<-add(initial,rep('Covered',1000L));bad<-b;bad$identity$covered<-0L
err(add(bad,'Covered'));err(verify(bad,p,s,profile,'wave4','r1',sid))
bad<-b$blocks;bad[[1L]]$record$first<-2L;bad[[1L]]$sha256<-hash(bad[[1L]]$record);err(restore(p,sid,bad))
bad<-b$blocks;bad[[1L]]$record$states[1]<-'Uncovered';err(restore(p,sid,bad))
err(restore(p,p$identity$rows[[2L]]$scenario,b$blocks))
err(restore(p,sid,c(b$blocks,b$blocks)))
bad<-p;bad$identity$rows[[1L]]$procedure$width_goal_ticks<-200L;bad$contract_id<-hash(bad$identity)
err(open(bad,s,profile,'wave4','r1',sid))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4C3 SCOPED NATIVE ORDERED PREFIX CONTROLLER PASS; %d assertions; six deterministic paths, first attainment, exact equality, cap exhaustion, blocked dispositions, split look and restart replay, no admitted scientific evidence or adaptive execution\n',k))
