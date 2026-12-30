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

ref<-reference();static<-fn('sl_w2f1_contracts')(src,profile,'wave2','r1')
view<-function(s=src,slots=0:11,method=static$restricted,use='failure_evidence')
    fn('sl_c7_registered_failure_local')(s,profile,'wave2','r1',slots,method,use)
verify<-function(q,s=src,slots=0:11,method=static$restricted,use='failure_evidence')
    fn('sl_c7_registered_failure_check_local')(q,s,profile,'wave2','r1',slots,method,use)
r<-view();b<-view(use='covers')
check(length(r$rows)==12L&&length(b$rows)==12L)
check(!r$aggregation_authorized&&!r$dispatch_authorized)
events<-integer(12L)
for(i in seq_along(r$rows)){
    a<-r$rows[[i]];d<-b$rows[[i]];expected<-as.integer(ref[[i]]$sd<2)
    events[i]<-expected
    check(a$status=='RegisteredFailureEvidenceAdmitted'&&identical(a$failure_event,expected))
    check(identical(a$unit,d$unit)&&identical(a$port,d$port)&&identical(a$target,d$target))
    check(identical(a$receipt_sha256,d$receipt_sha256)&&is.null(a$membership)&&is.null(d$failure_event))
    check(is.null(a$denominator)&&is.null(a$penalty)&&!a$ideal_law_exactness)
    check(identical(a$access$status,'authorized')&&!a$access$oracle&&length(a$access$information$sources)==2L)
    if(expected==1L)check(d$status=='Withheld'&&is.null(d$membership)&&a$method_status=='TerminalScientificFailure')
    else {
        mu<-c(0,1)[((i-1L)%/%2L)%%2L+1L]
        expected_member<-as.integer(ref[[i]]$ci[1L]<=mu&&mu<=ref[[i]]$ci[2L])
        check(d$status=='RegisteredMembershipAdmitted'&&identical(d$membership,expected_member))
    }
}
check(any(events==0L)&&any(events==1L))
check(identical(r,verify(r)))
err(verify(r,use='covers'));err(verify(r,slots=11:0))
err(view(method=static$regular));err(view(method=static$regular,use='covers'))
err(view(use='penalty'));err(view(slots=c(0L,0L)))
bad<-r;bad$rows[[1L]]$failure_event<-1L-r$rows[[1L]]$failure_event;err(verify(bad))
bad<-r;bad$rows[[1L]]$denominator<-12L;err(verify(bad))
bad<-r;bad$rows[[1L]]$receipt_sha256<-'forged';err(verify(bad))
nonexact<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',rawToChar(src),fixed=TRUE)))
a<-view(s=nonexact,slots=2:3);d<-view(s=nonexact,slots=2:3,use='covers')
for(i in 1:2){
    check(a$rows[[i]]$status=='RegisteredFailureEvidenceAdmitted'&&a$rows[[i]]$failure_event %in% 0:1)
    check(d$rows[[i]]$status=='Withheld'&&is.null(d$rows[[i]]$membership))
}
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('C7.6E7D SCOPED NATIVE REGISTERED FAILURE ADMISSION PASS; %d focused assertions; declared refusal evidence, use isolation, exact stream replay and missing-reference controls; no aggregation\n',k))
