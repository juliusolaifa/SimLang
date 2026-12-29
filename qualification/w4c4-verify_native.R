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
compile<-function(s)fn('sl_w4c4_plan')(s,profile,'wave4','r1')
p<-compile(s);h<-p$identity;hash<-fn('sl_w1e4_hash');decode<-fn('sl_a4_unhex')
static<-fn('sl_w4c1_contracts')(s,profile,'wave4','r1')
check(h$declared_minimum==6000L&&h$declared_maximum==600000L&&h$declared_streams==600000L)
check(h$minimum==1000L&&h$maximum==100000L&&h$monitor_every==1000L)
check(identical(p$plan_id,hash(h))&&identical(h$generation_plan_id,p$generation$plan_id)&&identical(h$sequence_contract_id,p$sequence$contract_id))
check(p$generation$identity$config$capacity==600000L&&!p$scientific_admission&&!p$stopping_authorized&&!p$dispatch_authorized)
grid<-expand.grid(mu=c(0,1),n=c(20L,50L,100L),KEEP.OUT.ATTRS=FALSE)
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-10,check.attributes=FALSE))
cat('W4C4 INDEPENDENT ORIGINAL-ROSTER STUDENT REFERENCES\n');flush.console()
# Independent base R stream traversal, no sample generation for unselected slots.
reference<-function(){
    prior<-seed();kind<-RNGkind()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    out<-list()
    for(i in 1:6){
        for(j in 1:2){
            n<-grid$n[i];mu<-grid$mu[i];assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
            x<-mu+2*sqrt(-2*log(u[seq.int(1L,2L*n,2L)]))*cos(2*pi*u[seq.int(2L,2L*n,2L)])
            m<-mean(x);sd0<-sd(x);c0<-qt(.975,n-1L);ep<-m+c(-1,1)*c0*sd0/sqrt(n)
            out[[length(out)+1L]]<-list(x=x,m=m,sd=sd0,critical=c0,ep=ep,membership=as.integer(ep[1]<=mu&&mu<=ep[2]))
            state<-parallel::nextRNGStream(state)
        }
        if(i<6L)for(k0 in seq_len(99998L))state<-parallel::nextRNGStream(state)
    };out
}
ref<-reference();check(identical(before,seed())&&identical(kind,RNGkind()))
run<-function(sid,limit=2L,plan=p)fn('sl_w4c4_run')(plan,s,profile,'wave4','r1',sid,limit)
disp<-fn('sl_w4c4_disposition_local');results<-list()
cat('W4C4 BOUNDED ACTUAL SCIENTIFIC PREFIXES\n');flush.console()
for(i in 1:6){
    sid<-h$scenario_order[[i]];a<-run(sid);results[[i]]<-a;v<-a$controller
    check(identical(a$prefix_id,hash(a$identity))&&identical(a$identity$controller_state_id,v$state_id))
    check(a$identity$recorded==2L&&v$identity$recorded==2L&&v$identity$resolved_prefix==2L&&v$identity$next_look==1000L)
    check(v$identity$status=='AwaitingLook'&&length(v$history)==0L&&is.null(v$last_qualified_look)&&!v$precision_achieved&&!v$cap_reached)
    check(v$point$status=='Withheld'&&v$mcse$status=='Withheld'&&!a$scientific_admission&&!a$stopping_authorized)
    for(j in 1:2){
        q<-a$units[[j]];r<-q$receipt;w<-ref[[2L*(i-1L)+j]];slot<-as.integer((i-1L)*100000L+j-1L)
        check(q$slot==slot&&identical(q$receipt_sha256,hash(r))&&identical(a$identity$unit_hashes[[j]],q$receipt_sha256))
        check(r$sample$start$record$slot==slot&&r$sample$cursor$used==2L*grid$n[i]&&r$method$status=='Valid'&&r$method$estimate$status=='Available')
        x<-vapply(r$sample$payload$items,function(z)decode(z$bits),numeric(1),USE.NAMES=FALSE)
        check(close(x,w$x)&&close(decode(r$method$estimate$outcome$payload$items[[1L]]$bits),w$m))
        local<-function(k)decode(r$method$locals[[k]]$outcome$payload$items[[1L]]$bits)
        check(close(c(local('m'),local('s'),local('c')),c(w$m,w$sd,w$critical)))
        ep<-r$method$interval$outcome$payload
        check(close(c(decode(ep$lower_bits),decode(ep$upper_bits)),w$ep))
        check(r$membership$membership==w$membership&&decode(r$reference$outcome$payload$items[[1L]]$bits)==grid$mu[i])
        check(r$method$access$status=='authorized'&&!r$method$access$oracle&&r$reference$access$status=='authorized'&&!r$reference$access$oracle)
        check(identical(disp(p,static,q,sid,j),if(w$membership==1L)'Covered'else'Uncovered'))
    }
    K<-sum(vapply(ref[(2L*i-1L):(2L*i)],function(w)w$membership,integer(1)))
    check(v$identity$covered==K&&identical(v,fn('sl_w4c3_restore_local')(p$sequence,sid,v$blocks)))
    cat('W4C4 SCENARIO:',grid$n[i],grid$mu[i],'actual prefix',2L,'covered',K,'next look',1000L,'status',v$identity$status,'\n');flush.console()
}
a<-results[[1L]];sid<-h$scenario_order[[1L]]
check(fn('sl_w4c4_check')(a,p,s,profile,'wave4','r1',sid,2L))
bad<-a$units[[1L]];bad$receipt$state<-if(bad$receipt$state=='Covered')'Uncovered'else'Covered';bad$receipt_sha256<-hash(bad$receipt)
err(disp(p,static,bad,sid,1L));err(disp(p,static,a$units[[1L]],sid,2L));err(disp(p,static,a$units[[1L]],h$scenario_order[[2L]],1L))
bad<-p;bad$identity$maximum<-24L;bad$plan_id<-hash(bad$identity);err(run(sid,2L,bad))
err(run(sid,25L));err(run('unknown'))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4C4 SCOPED NATIVE ACTUAL STUDENT PREFIX PASS; %d assertions; 12 actual units, 6 scenarios, original 600000-slot roster, independent base R stream and Student references, ordered prefixes and selected replay; no actual monitoring look reached or adaptive stopping claim\n',k))
