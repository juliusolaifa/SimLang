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


ref<-reference()
reduce<-fn('sl_c7_penalty_reduce_local')
labels<-c('Pending','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable','Covered','Uncovered')
for(penalty in c(0,0.5,2,10))for(a in labels)for(b in labels)for(d in labels){
    states<-c(a,b,d)
    expected<-c(Pending=NA_real_,Unresolved=NA_real_,TerminalScientificFailure=penalty,
        ValidReferenceUnavailable=NA_real_,Covered=0,Uncovered=1)
    v<-unname(expected[states]);q<-reduce(states,3L,penalty)
    check(identical(q$contributions,v))
    if(anyNA(v))check(q$status=='Withheld'&&is.null(q$value)&&is.null(q$denominator))
    else check(q$status=='Available'&&close(q$value,mean(v))&&q$denominator==3L)
}
err(reduce(c('Covered','Uncovered'),2L,-1.0))
err(reduce('Forged',1L,1.0))
view<-function(s=src,slots=0:11,penalty='2')
    fn('sl_c7_registered_penalty_local')(s,profile,'wave2','r1',slots,penalty)
verify<-function(q,s=src,slots=0:11,penalty='2')
    fn('sl_c7_registered_penalty_check_local')(q,s,profile,'wave2','r1',slots,penalty)
r<-view();check(length(r$rows)==6L&&!r$source_penalty_declaration&&!r$dispatch_authorized&&!r$scientific_admission)
for(i in seq_along(r$rows)){
    z<-r$rows[[i]];mu<-c(0,1)[(i-1L)%%2L+1L]
    expected<-vapply(ref[2L*i-c(1L,0L)],function(a)
        if(a$sd<2)2.0 else as.double(!(a$ci[1L]<=mu&&mu<=a$ci[2L])),numeric(1))
    check(z$status=='Available'&&z$denominator==2L&&identical(z$contributions,expected)&&close(z$value,mean(expected)))
}
a<-view(slots=0L);check(all(vapply(a$rows,function(z)z$status=='Withheld'&&is.null(z$denominator),logical(1))))
check(identical(r,verify(r)))
err(verify(r,penalty='1'));err(verify(r,slots=11:0))
bad<-r;bad$rows[[1L]]$value<-99;err(verify(bad))
bad<-r;bad$contract$failure_event<-'missing_reference';err(verify(bad))
err(view(penalty='-1'));err(view(penalty='0.1'));err(view(penalty='Inf'))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('C7.6E8A SCOPED NATIVE EXPLICIT PENALTY PASS; %d focused assertions; exhaustive states, fixed eligible loss, registered replay, explicit failure penalty; evaluator fixture only\n',k))
