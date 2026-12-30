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





ids<-p$identity$scenario_order;ref<-reference()
coupling<-'shared_normal_primitives_left_anchor_fixture'
marginal<-function(left=ids[1L],right=ids[2L],slots=0:3,metric='failure_rate')
    fn('sl_c7_scenario_difference_local')(src,profile,'wave2','r1',slots,left,right,metric)
shared<-function(left=ids[1L],right=ids[2L],replicates=1:2)
    fn('sl_c7_shared_normal_fixture_local')(src,profile,'wave2','r1',left,right,replicates,coupling)
# A shared-input fixture must not change the actual registered random inputs,
# marginal evaluation, scientific identity or allocation history.
before_run<-run(p,0:3)
a<-marginal();b<-shared()
after_run<-run(p,0:3)
check(identical(before_run,after_run)&&identical(a,marginal()))
check(identical(a$plan_id,b$plan_id)&&identical(a$source_sha256,b$source_sha256))
check(identical(a$left$target,b$left_target)&&identical(a$right$target,b$right_target))
# A role's port is recursively canonicalized; the fixture producer is a
# registry key in constructor order. Compare validated exact key tokens,
# including kind, qualified identity and revision, not list field order.
key_token<-fn('sl_key_token')
check(identical(key_token(a$left$contract$ports[[1L]]$producer),key_token(b$producer)))
check(identical(key_token(a$right$contract$ports[[1L]]$producer),key_token(b$producer)))
check(identical(a$left$contract$ports,a$right$contract$ports))
check(is.null(a$paired_contributions)&&is.null(a$covariance)&&is.null(a$mcse))
check(!b$right_registered_sample&&!b$registered_stochastic_admission&&!b$scientific_admission)
check(is.null(b$comparison$mcse)&&!b$comparison$uncertainty_authorized)
for(i in 1:2){
    r<-b$rows[[i]];l<-before_run[[i]];t<-before_run[[i+2L]]
    check(identical(r$anchor_receipt_sha256,l$receipt_sha256)&&identical(r$numerators,l$receipt$sample$numerators))
    check(identical(r$left_unit,l$receipt$unit)&&identical(r$right_unit,t$receipt$unit))
    check(!identical(r$numerators,t$receipt$sample$numerators))
    y<-vapply(r$right_observation_bits,decode,numeric(1),USE.NAMES=FALSE)
    check(close(y,ref[[i]]$x+1))
    check(!identical(r$right_observation_bits,vapply(t$receipt$sample$payload$items,function(x)x$bits,character(1),USE.NAMES=FALSE)))
}
x<-vapply(b$rows,function(r)r$left_event,integer(1));y<-vapply(b$rows,function(r)r$right_event,integer(1))
check(close(a$left$value,mean(x)))
check(close(b$comparison$value,mean(x-y)))
check(close(b$comparison$conditional_variance_preview,(var(x)+var(y)-2*cov(x,y))/2))
# Marginal reversal is algebraic; anchor reversal is a different fixture.
ar<-marginal(ids[2L],ids[1L]);br<-shared(ids[2L],ids[1L])
check(close(ar$value,-a$value)&&identical(ar$left,a$right)&&identical(ar$right,a$left))
check(identical(br$left,b$right)&&identical(br$right,b$left))
for(i in 1:2){
    r<-br$rows[[i]]
    check(identical(r$anchor_receipt_sha256,before_run[[i+2L]]$receipt_sha256))
    check(close(vapply(r$right_observation_bits,decode,numeric(1),USE.NAMES=FALSE),ref[[i+2L]]$x-1))
}
# Matching counts and indices do not make an incomplete cohort complete.
check(marginal(slots=0:2)$status=='Withheld')
check(shared(replicates=1L)$comparison$status=='Withheld')
err(shared(right=ids[3L]))
err(fn('sl_c7_scenario_difference_local')(src,profile,'wave2','r1',0:3,ids[1L],ids[2L],'failure_rate','paired_difference'))
bad<-b;bad$right_registered_sample<-TRUE
err(fn('sl_c7_shared_normal_fixture_check_local')(bad,src,profile,'wave2','r1',ids[1L],ids[2L],1:2,coupling))
bad<-a;bad$covariance<-b$comparison$sample_covariance
err(fn('sl_c7_scenario_difference_check_local')(bad,src,profile,'wave2','r1',0:3,ids[1L],ids[2L],'failure_rate'))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('C7.6E9C SCOPED NATIVE INTEGRATED CROSS SCENARIO PASS; %d focused assertions; marginal versus shared fixture separation, anchor custody, unchanged registered streams and conditional covariance only\n',k))
