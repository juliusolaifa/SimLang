args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
original<-sl_read(file.path(root,'wave2','CustomMetric.study.siml'));txt<-rawToChar(original);Encoding(txt)<-'UTF-8'
src<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
make<-function(s=src)fn('sl_w2e2_plan')(s,profile,'wave2','r1')
run<-function(p,slots,s=src)fn('sl_w2e2_execute')(p,s,profile,'wave2','r1',slots)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
prior<-seed();kind<-RNGkind();decode<-fn('sl_a4_unhex');hex<-fn('sl_a4_hex');hash<-fn('sl_w1e4_hash')
close<-function(x,y)isTRUE(all.equal(x,y,tolerance=2e-12,check.attributes=FALSE))
full<-make(original);check(full$identity$declared_units==12000L&&full$identity$config$capacity==12000L)
p<-make();check(p$identity$declared_units==12L&&p$identity$config$capacity==12L&&!p$aggregation_authorized)
static<-fn('sl_w2e1_contracts')(src,profile,'wave2','r1')
grid<-expand.grid(mu=c(0,1),n=c(20,50,100),KEEP.OUT.ATTRS=FALSE)
reference<-function(){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);s<-get('.Random.seed',.GlobalEnv);out<-vector('list',12L)
    for(i in seq_len(12L)){
        j<-(i-1L)%/%2L+1L;n<-grid$n[j];mu<-grid$mu[j]
        assign('.Random.seed',s,.GlobalEnv);u<-runif(2L*n)
        x<-mu+2*sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)])
        s<-parallel::nextRNGStream(s);a<-mean(x)
        out[[i]]<-list(x=x,mean=a,truth=mu,error=a-mu,square=(a-mu)^2)
    };out
}
ref<-reference();check(identical(prior,seed())&&identical(kind,RNGkind()))
cat('W2E2 INDEPENDENT REGISTERED CONTRIBUTION REFERENCES\n');flush.console()
r<-run(p,0:11)
for(i in seq_along(r)){
    z<-r[[i]]$receipt;a<-ref[[i]]
    check(z$status=='RegisteredAdmitted'&&!z$aggregation_authorized&&!z$ideal_law_exactness)
    check(z$sample$start$record$slot==i-1L&&z$sample$primitive_steps==2L*length(a$x))
    check(close(vapply(z$sample$payload$items,function(q)decode(q$bits),numeric(1)),a$x))
    check(z$reference$status=='ExactRepresentedReference'&&decode(z$truth_bits)==a$truth)
    check(close(decode(z$estimate_bits),a$mean)&&close(decode(z$error_bits),a$error)&&close(decode(z$squared_error_bits),a$square))
    check(identical(z$role$identity,z$reference$role$identity)&&identical(z$estimate$unit,z$unit))
    check(identical(z$estimate_bits,z$estimate$result$outcome$payload$items[[1L]]$bits))
    check(identical(z$estimate$result_sha256,hash(z$estimate$result))&&identical(r[[i]]$receipt_sha256,hash(z)))
    check(z$estimate$access$status=='authorized'&&length(z$estimate$access$information$sources)==1L)
    check(z$evaluation_access$status=='authorized'&&length(z$evaluation_access$information$sources)==2L)
    check(identical(z$template,static$metric)&&identical(z$evaluation,static$evaluation))
}
check(identical(run(p,c(11L,0L)),r[c(12,1)]))
check(fn('sl_w2e2_check')(r[1],p,src,profile,'wave2','r1',0L))
check(run(full,11999L,original)[[1]]$receipt$sample$start$record$slot==11999L)
err(run(p,c(0L,0L)));err(run(p,12L))
bad<-p;bad$identity$estimate_source<-'μ';err(run(bad,0L))
bad<-r[1];bad[[1]]$receipt$squared_error_bits<-hex(0);bad[[1]]$receipt_sha256<-hash(bad[[1]]$receipt);err(fn('sl_w2e2_check')(bad,p,src,profile,'wave2','r1',0L))
cat('W2E2 CUSTODY AND UNAVAILABLE CONTRIBUTION CONTROLS\n');flush.console()
s<-static$scenarios[[1]];z<-r[[1]]$receipt
finish<-fn('sl_w2e2_finish_local');err(finish(static,s,p$identity,z$unit,r[[2]]$receipt$sample,profile))
bad<-s;bad$reference<-static$scenarios[[2]]$reference;err(fn('sl_w2e2_reference_local')(static,bad,p$identity))
bad<-z$sample;bad$status<-'Unavailable';q<-finish(static,s,p$identity,z$unit,bad,profile)
check(q$status=='GeneratorUnavailable'&&is.null(q$squared_error_bits))
access<-fn('sl_d_access')(p$identity$policy,static$method,fn('sl_d_information')(p$identity$policy,p$identity$truth_token))
check(access$status=='denied')
# A non-binary64-exact source truth may generate represented samples but cannot be admitted as exact truth.
nonexact<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',rawToChar(src),fixed=TRUE)))
np<-make(nonexact);nr<-run(np,2L,nonexact)[[1]]$receipt
check(nr$sample$status=='Available'&&nr$estimate$result$status=='Available')
check(nr$status=='ReferenceUnavailable'&&nr$reference$status=='ReferenceUnavailable'&&is.null(nr$truth_bits)&&is.null(nr$squared_error_bits))
check(length(np$identity$laws[[2]]$source_mean_conversions)==1L)
square<-fn('sl_w2e2_square_local')
q<-square(hex(2),hex(2));check(q$status=='RegisteredAdmitted'&&decode(q$squared_error_bits)==0)
q<-square(hex(-2),hex(1));check(decode(q$error_bits)==-3&&decode(q$squared_error_bits)==9)
q<-square(hex(1e200),hex(0));check(q$status=='ContributionUnavailable'&&is.null(q$squared_error_bits))
q<-square(hex(1e-200),hex(0));check(q$status=='ContributionUnavailable'&&is.null(q$squared_error_bits))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2E2 SCOPED NATIVE REGISTERED CONTRIBUTION PASS; %d assertions; twelve actual reduced units, independent Normal and squared-error references, complete prospective roster, explicit truth authorization, nonexact reference and numerical failure controls; no cohort aggregation or MCSE\n',k))
