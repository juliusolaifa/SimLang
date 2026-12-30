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
reduce<-fn('sl_c7_coupled_binary_local')
for(a in 0:7)for(b in 0:7){
    x<-as.integer(intToBits(a)[1:3]);y<-as.integer(intToBits(b)[1:3])
    z<-reduce(x,y,3L,3L)
    check(z$status=='FixtureDifferenceAvailable'&&close(z$value,mean(x-y)))
    check(close(z$sample_covariance,sum((x-mean(x))*(y-mean(y)))/2))
    check(close(z$conditional_variance_preview,sum((x-y-mean(x-y))^2)/6))
    check(is.null(z$mcse)&&!z$uncertainty_authorized)
}
check(reduce(0L,1L,1L,1L)$value==-1)
check(is.null(reduce(0L,1L,1L,1L)$sample_covariance))
check(reduce(c(0L,NA_integer_),c(1L,NA_integer_),2L,1L)$status=='Withheld')
err(reduce(c(0L,2L),c(1L,1L),2L,2L))
coupling<-'shared_normal_primitives_left_anchor_fixture'
view<-function(left=ids[1L],right=ids[2L],replicates=1:2,contract=coupling)
    fn('sl_c7_shared_normal_fixture_local')(src,profile,'wave2','r1',left,right,replicates,contract)
verify<-function(q,left=ids[1L],right=ids[2L],replicates=1:2,contract=coupling)
    fn('sl_c7_shared_normal_fixture_check_local')(q,src,profile,'wave2','r1',left,right,replicates,contract)
q<-view()
check(!q$right_registered_sample&&!q$registered_stochastic_admission&&!q$scientific_admission&&!q$independent_outer_law_established)
check(identical(q$left,ids[1L])&&identical(q$right,ids[2L])&&!identical(q$left_target,q$right_target))
for(i in 1:2){
    r<-q$rows[[i]];y<-vapply(r$right_observation_bits,decode,numeric(1),USE.NAMES=FALSE)
    check(close(y,ref[[i]]$x+1))
    check(identical(r$left_event,as.integer(ref[[i]]$sd<2))&&identical(r$right_event,as.integer(sd(y)<2)))
    check(r$left_unit$scenario==ids[1L]&&r$right_unit$scenario==ids[2L]&&r$anchor_slot==i-1L)
    check(length(r$numerators)==40L)
}
a<-vapply(q$rows,function(x)x$left_event,integer(1));b<-vapply(q$rows,function(x)x$right_event,integer(1))
check(close(q$comparison$value,mean(a-b))&&close(q$comparison$sample_covariance,cov(a,b)))
check(identical(q,verify(q)))
check(view(replicates=1L)$comparison$status=='Withheld')
err(view(right=ids[3L]));err(view(right=ids[1L]));err(view(contract='implicit'))
err(view(replicates=c(1L,1L)));err(view(replicates=3L))
bad<-q;bad$rows[[1L]]$right_event<-1L-bad$rows[[1L]]$right_event;err(verify(bad))
bad<-q;bad$right_registered_sample<-TRUE;err(verify(bad))
err(verify(q,left=ids[2L],right=ids[1L]))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('C7.6E9B SCOPED NATIVE SHARED NORMAL COUPLING FIXTURE PASS; %d focused assertions; replayed shared primitives, aligned binary covariance arithmetic, no registered right sample or scientific MCSE\n',k))
