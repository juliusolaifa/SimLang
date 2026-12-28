args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
original<-sl_read(file.path(root,'wave2','ComposedMean.study.siml'));txt<-rawToChar(original);Encoding(txt)<-'UTF-8'
src<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
make<-function(s=src)fn('sl_w2d2_plan')(s,profile,'wave2','r1')
run<-function(p,slots,s=src)fn('sl_w2d2_execute')(p,s,profile,'wave2','r1',slots)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
prior<-seed();kind<-RNGkind();decode<-fn('sl_a4_unhex');hash<-fn('sl_w1e4_hash')
close<-function(x,y)isTRUE(all.equal(x,y,tolerance=2e-12,check.attributes=FALSE))
full<-make(original);check(full$identity$declared_units==12000L&&full$identity$config$capacity==12000L)
p<-make();check(p$identity$declared_units==12L&&p$identity$config$capacity==12L)
check(!p$scientific_admission&&!p$dispatch_authorized)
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
cat('W2D2 INDEPENDENT COMPOSED INTERVAL REFERENCES\n');flush.console()
r<-run(p,0:11)
val<-function(a)fn('sl_c4_items')(a$outcome)[[1L]]
for(i in seq_along(r)){
    z<-r[[i]]$receipt;a<-ref[[i]]
    check(z$status=='ComposedIntervalPreviewAvailable'&&!z$scientific_admission&&!z$aggregation_authorized)
    check(z$sample$start$record$slot==i-1L&&z$sample$primitive_steps==2L*length(a$x))
    check(close(vapply(z$sample$payload$items,function(q)decode(q$bits),numeric(1)),a$x))
    check(identical(names(z$operation$ports),c('center','spread')))
    m<-z$operation$ports$center;s<-z$operation$ports$spread
    check(close(val(m$result),a$mean)&&close(val(s$result),a$sd))
    check(identical(m$type,fn('sl_c_type')('Real'))&&identical(s$type,fn('sl_c_type')('NonnegativeReal')))
    check(identical(z$method$aliases$m$result_sha256,m$result_sha256)&&identical(z$method$aliases$s$result_sha256,s$result_sha256))
    check(identical(z$method$operation_sha256,hash(z$operation))&&identical(m$unit,z$unit)&&identical(s$unit,z$unit))
    check(identical(s$result$outcome$payload$items[[1L]]$relation,'rounded_unbounded')&&!isTRUE(s$result$element_exactness[[1L]]))
    check(close(val(z$method$quantile),a$q))
    ci<-z$method$interval$outcome
    check(identical(ci$schema,'SimLang-W1C4-interval-preview-v0.1')&&close(c(decode(ci$payload$lower_bits),decode(ci$payload$upper_bits)),a$ci))
    check(identical(ci$payload$order_scope,'represented_binary64_only')&&!z$ideal_law_exactness)
    check(identical(z$method$role$identity$scope$scenario,z$unit$scenario))
}
check(identical(run(p,c(11L,0L)),r[c(12,1)]))
check(fn('sl_w2d2_check')(r[1],p,src,profile,'wave2','r1',0L))
err(run(p,c(0L,0L)));err(run(p,12L))
bad<-p;bad$identity$aliases$m<-'spread';err(run(bad,0L))
bad<-r[1];bad[[1]]$receipt$method$aliases$m$result_sha256<-'bad';err(fn('sl_w2d2_check')(bad,p,src,profile,'wave2','r1',0L))
cat('W2D2 SHARED RECORD AND FAILURE CONTROLS\n');flush.console()
static<-fn('sl_w2d1_contracts')(src,profile,'wave2','r1');s<-static$scenarios[[1]];z<-r[[1]]$receipt
method<-fn('sl_w2d2_method_local')
err(method(static,s,p$identity,z$unit,r[[2]]$receipt$operation,profile))
bad<-z$operation;bad$ports$center$result_sha256<-'bad';err(method(static,s,p$identity,z$unit,bad,profile))
# Synthetic unavailable operation exercises propagation, not external admission.
bad<-z$operation;bad$ports$spread$result$status<-'Unavailable';bad$ports$spread$result_sha256<-hash(bad$ports$spread$result)
fail<-method(static,s,p$identity,z$unit,bad,profile)
check(fail$status=='OperationUnavailable'&&is.null(fail$interval))
# Constant observed fixture: zero sample SD is legitimate.
ops<-fn('sl_w2d2_operations_local')(static,s,p$identity,z$unit,rep(2,s$count),profile)
check(val(ops$ports$spread$result)==0)
ci<-method(static,s,p$identity,z$unit,ops,profile)
check(ci$status=='ComposedIntervalPreviewAvailable'&&decode(ci$interval$outcome$payload$lower_bits)==2&&decode(ci$interval$outcome$payload$upper_bits)==2)
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2D2 SCOPED NATIVE SHARED OPERATION REALIZATION PASS; %d assertions; twelve actual reduced units, 24 shared port records, independent Student intervals, replay and failure controls; no scientific admission or aggregation\n',k))
