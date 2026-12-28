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
reference<-function(){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);s<-get('.Random.seed',.GlobalEnv)
    grid<-expand.grid(mu=c(0,1),n=c(20,50,100),KEEP.OUT.ATTRS=FALSE);out<-vector('list',12L)
    for(i in seq_len(12L)){
        j<-(i-1L)%/%2L+1L;n<-grid$n[j];mu<-grid$mu[j]
        assign('.Random.seed',s,.GlobalEnv);u<-runif(2L*n)
        x<-mu+2*sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)])
        s<-parallel::nextRNGStream(s);a<-mean(x);b<-sd(x);q<-qt(.975,n-1)
        out[[i]]<-list(x=x,mean=a,sd=b,q=q,ci=a+c(-1,1)*q*b/sqrt(n))
    };out
}
ref<-reference();check(identical(prior,seed())&&identical(kind,RNGkind()))
static<-fn('sl_w2f1_contracts')(src,profile,'wave2','r1')
hex<-fn('sl_a4_hex');val<-function(a)fn('sl_c4_items')(a$outcome)[[1L]]
grid<-expand.grid(mu=c(0,1),n=c(20,50,100),KEEP.OUT.ATTRS=FALSE)
cat('W2F2 INDEPENDENT SHARED DATA AND REFUSAL REFERENCES\n');flush.console()
r<-run(p,0:11);success<-0L;failure<-0L
for(i in seq_along(r)){
    z<-r[[i]]$receipt;a<-ref[[i]];s<-static$scenarios[[(i-1L)%/%2L+1L]];mu<-grid$mu[(i-1L)%/%2L+1L]
    check(z$status=='RecordedMethodOutcomes'&&!z$aggregation_authorized&&!z$ideal_law_exactness)
    check(z$sample$start$record$slot==i-1L&&z$sample$primitive_steps==2L*length(a$x))
    check(close(vapply(z$sample$payload$items,function(q)decode(q$bits),numeric(1)),a$x))
    check(identical(z$regular$unit,z$unit)&&identical(z$restricted$unit,z$unit)&&identical(z$regular$observation_sha256,z$restricted$observation_sha256))
    check(identical(z$regular$role,s$regular)&&identical(z$restricted$role,s$restricted))
    check(close(val(z$regular$locals[[static$regular_spec$mean]]),a$mean)&&close(val(z$restricted$locals[[static$restricted_spec$mean]]),a$mean))
    check(close(val(z$regular$locals[[static$regular_spec$spread]]),a$sd)&&close(val(z$restricted$locals[[static$restricted_spec$spread]]),a$sd))
    check(close(val(z$regular$locals[[static$regular_spec$quantile]]),a$q)&&close(val(z$restricted$locals[[static$restricted_spec$quantile]]),a$q))
    check(close(val(z$regular$estimate),a$mean)&&z$regular$status=='Valid')
    ci<-z$regular$interval$outcome$payload;check(close(c(decode(ci$lower_bits),decode(ci$upper_bits)),a$ci))
    ci2<-z$restricted$candidate_interval$outcome$payload;check(close(c(decode(ci2$lower_bits),decode(ci2$upper_bits)),a$ci))
    covered<-as.integer(a$ci[1]<=mu&&mu<=a$ci[2])
    check(z$reference$status=='ExactRepresentedReference'&&decode(z$reference$outcome$payload$items[[1L]]$bits)==mu)
    check(z$memberships$regular$status=='Available'&&identical(z$memberships$regular$membership,covered))
    if(a$sd>=2){
        success<-success+1L
        check(z$restricted$status=='Valid'&&identical(z$restricted$interval,z$restricted$candidate_interval))
        check(z$memberships$restricted$status=='Available'&&identical(z$memberships$restricted$membership,covered))
    }else{
        failure<-failure+1L
        check(z$restricted$status=='TerminalScientificFailure'&&is.null(z$restricted$interval)&&z$restricted$reason=='sample_spread_below_minimum')
        check(z$memberships$restricted$status=='Withheld'&&is.null(z$memberships$restricted$membership))
    }
    check(z$regular$access$status=='authorized'&&z$restricted$access$status=='authorized'&&length(z$restricted$access$information$sources)==2L)
    check(identical(r[[i]]$receipt_sha256,hash(z)))
    cat('W2F2 REDUCED UNIT:',i-1L,grid$n[(i-1L)%/%2L+1L],mu,format(a$sd,digits=16),z$restricted$status,'\n')
}
check(success>0L&&failure>0L&&success+failure==12L)
cat('W2F2 REDUCED DISPOSITIONS:',success,'valid;',failure,'terminal refusals\n')
check(identical(run(p,c(11L,0L)),r[c(12,1)]))
check(fn('sl_w2f2_check')(r[1],p,src,profile,'wave2','r1',0L))
check(run(full,11999L,original)[[1]]$receipt$sample$start$record$slot==11999L)
err(run(p,c(0L,0L)));err(run(p,12L))
bad<-p;bad$identity$restricted$interval<-'μ';err(run(bad,0L))
bad<-r[1];bad[[1]]$receipt$restricted$status<-'Valid';bad[[1]]$receipt$restricted$reason<-'forged';bad[[1]]$receipt_sha256<-hash(bad[[1]]$receipt);err(fn('sl_w2f2_check')(bad,p,src,profile,'wave2','r1',0L))
cat('W2F2 GUARD BOUNDARY AND UNAVAILABLE EVIDENCE CONTROLS\n');flush.console()
z<-r[[1]]$receipt;s<-static$scenarios[[1]];guard<-fn('sl_w2f2_guard_local')
ci<-z$restricted$candidate_interval;spread<-z$restricted$locals[[static$restricted_spec$spread]]
# Synthetic boundary records exercise only the local adapter, never admission.
for(v in c(0,2-.Machine$double.eps,2,2+2*.Machine$double.eps)){
    a<-spread;a$outcome$payload$items[[1L]]$bits<-hex(v)
    q<-guard(ci,a,p$identity$restricted$guard)
    check(q$status==if(v<2)'TerminalScientificFailure'else'Valid')
    check(if(v<2)is.null(q$interval)else identical(q$interval,ci))
}
bad<-ci;bad$status<-'Unavailable';q<-guard(bad,spread,p$identity$restricted$guard)
check(q$status=='Unresolved'&&is.null(q$interval))
bad<-spread;bad$status<-'Unavailable';q<-guard(ci,bad,p$identity$restricted$guard)
check(q$status=='Unresolved'&&is.null(q$interval))
finish<-fn('sl_w2f2_finish_local');err(finish(static,s,p$identity,z$unit,r[[2]]$receipt$sample,profile))
bad<-z$sample;bad$status<-'Unavailable';q<-finish(static,s,p$identity,z$unit,bad,profile)
check(q$status=='GeneratorUnavailable'&&is.null(q$restricted)&&is.null(q$memberships))
# A constant observation vector produces a legitimate zero SD and explicit refusal.
q<-fn('sl_w2f2_method_local')(static,s,p$identity,z$unit,rep(2.0,s$count),'restricted',profile)
check(q$status=='TerminalScientificFailure'&&is.null(q$interval)&&val(q$locals[[static$restricted_spec$spread]])==0)
nonexact<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',rawToChar(src),fixed=TRUE)))
np<-make(nonexact);nr<-run(np,2:3,nonexact)
for(q in nr){
    a<-q$receipt;check(a$regular$status=='Valid'&&a$reference$status=='ReferenceUnavailable'&&is.null(a$memberships$regular$membership))
    check(a$restricted$status %in% c('Valid','TerminalScientificFailure')&&is.null(a$memberships$restricted$membership))
}
check(length(np$identity$laws[[2]]$source_mean_conversions)==1L)
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2F2 SCOPED NATIVE REGISTERED FAILURE OUTCOMES PASS; %d assertions; twelve actual reduced units, paired Student procedures, terminal refusal and equality boundary, missing reference and unresolved controls, strict unit replay; no cohort aggregation\n',k))
