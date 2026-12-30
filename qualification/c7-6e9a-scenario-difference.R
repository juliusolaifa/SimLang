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



ref<-reference();ids<-p$identity$scenario_order
view<-function(left=ids[1L],right=ids[2L],metric='failure_rate',slots=0:3,comparison='difference',s=src)
    fn('sl_c7_scenario_difference_local')(s,profile,'wave2','r1',slots,left,right,metric,comparison)
verify<-function(q,left=ids[1L],right=ids[2L],metric='failure_rate',slots=0:3,comparison='difference',s=src)
    fn('sl_c7_scenario_difference_check_local')(q,s,profile,'wave2','r1',slots,left,right,metric,comparison)
# Independently derived scientific contributions from native R RNG and qt.
expected<-function(i,metric){
    mu<-c(0,1)[(i-1L)%%2L+1L]
    mean(vapply(ref[2L*i-c(1L,0L)],function(a){
        if(metric=='failure_rate')return(as.double(a$sd<2))
        as.double(a$sd>=2&&a$ci[1L]<=mu&&mu<=a$ci[2L])
    },numeric(1)))
}
for(metric in c('failure_rate','joint_success_coverage')){
    for(pair in list(c(1L,2L),c(3L,6L),c(6L,3L))){
        i<-pair[1L];j<-pair[2L];ss<-as.integer(c(2L*i-c(2L,1L),2L*j-c(2L,1L)))
        q<-view(ids[i],ids[j],metric,ss)
        check(q$status=='Available'&&close(q$value,expected(i,metric)-expected(j,metric)))
        check(close(q$left$value,expected(i,metric))&&close(q$right$value,expected(j,metric)))
        check(q$left$denominator==2L&&q$right$denominator==2L&&is.null(q$common_denominator))
        check(identical(q$left$scenario,ids[i])&&identical(q$right$scenario,ids[j]))
        check(!identical(q$left$target,q$right$target)&&identical(q$orientation,'left_minus_right'))
        check(is.null(q$paired_contributions)&&is.null(q$covariance)&&is.null(q$mcse)&&!q$uncertainty_authorized)
    }
}
q<-view();check(identical(q,verify(q)))
a<-view(slots=0:2);check(a$status=='Withheld'&&is.null(a$value)&&a$left$status=='Available'&&a$right$status=='Withheld')
b<-view(slots=2:3);check(b$status=='Withheld'&&b$left$status=='Withheld'&&b$right$status=='Available')
err(view(left=ids[2L],right=ids[2L]));err(view(left='forged'))
err(view(metric='coverage'));err(view(comparison='paired_difference'))
err(view(slots=c(0L,0L)));err(verify(q,left=ids[2L],right=ids[1L]))
bad<-q;bad$covariance<-0;err(verify(bad))
bad<-q;bad$left$denominator<-4L;err(verify(bad))
bad<-q;bad$left$target<-q$right$target;err(verify(bad))
# Distinct source truth may be unavailable while the failure rate remains
# resolved. The joint event must withhold on any valid missing membership.
s<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',rawToChar(src),fixed=TRUE)))
pp<-make(s);ii<-pp$identity$scenario_order
f<-view(ii[1L],ii[2L],s=s);g<-view(ii[1L],ii[2L],metric='joint_success_coverage',s=s)
check(f$status=='Available'&&f$right$denominator==2L)
if(f$right$value<1){
    check(g$status=='Withheld'&&is.null(g$value))
}else{
    check(g$status=='Available'&&g$right$value==0)
}
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('C7.6E9A SCOPED NATIVE CROSS SCENARIO MARGINAL DIFFERENCE PASS; %d focused assertions; distinct target contexts, ordered contrasts, independent references, complete cohort and coupling refusal; no cross scenario covariance\n',k))
