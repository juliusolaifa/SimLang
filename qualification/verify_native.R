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
performance<-function(p,slots,s=src)fn('sl_w2d3_run')(p,s,profile,'wave2','r1',slots)
cat('W2D3 REGISTERED COMPOSED COVERAGE REFERENCES\n');flush.console()
static0<-fn('sl_w2d1_contracts')(src,profile,'wave2','r1')
for(sc in static0$scenarios){
    raw_port<-fn('sl_d_port')(static0$registry,static0$method,'C')
    expected<-list(output='C',producer=list(id=static0$method$id,kind='method',revision=static0$method$revision))
    check(identical(fn('sl_i3_canonical')(raw_port),expected))
    check(identical(sc$role$qualifiers$port,expected))
    check(!identical(sc$role$qualifiers$port,raw_port))
    check(!identical(sc$role$qualifiers$port,fn('sl_i3_canonical')(fn('sl_d_port')(static0$registry,static0$method,'wrong'))))
}
r<-performance(p,11:0)
check(r$status=='PerformanceAvailable'&&r$declared==12L&&r$recorded==12L)
check(identical(r$identity$slots,0:11)&&!r$ideal_law_exactness&&!r$dispatch_authorized)
grid<-expand.grid(mu=c(0,1),n=c(20,50,100),KEEP.OUT.ATTRS=FALSE)
expected<-integer(12)
for(i in seq_len(12L)){
    j<-(i-1L)%/%2L+1L;mu<-grid$mu[j];a<-r$admitted[[i]];z<-r$receipts[[i]]$receipt
    expected[i]<-as.integer(ref[[i]]$ci[1]<=mu&&mu<=ref[[i]]$ci[2])
    check(a$status=='RegisteredAdmitted'&&identical(a$membership,expected[i]))
    check(identical(a$unit,z$unit)&&identical(a$role,z$method$role)&&identical(a$role$identity,a$truth$identity))
    check(identical(a$receipt_sha256,r$receipts[[i]]$receipt_sha256))
    check(decode(a$reference_outcome$payload$items[[1L]]$bits)==mu)
    check(close(c(decode(a$lower_bits),decode(a$upper_bits)),ref[[i]]$ci)&&!a$ideal_law_exactness)
}
for(i in seq_len(6L)){
    z<-r$rows[[i]];v<-expected[(2L*i-1L):(2L*i)]
    check(z$status=='Available'&&z$declared==2L&&z$recorded==2L&&z$available==2L&&z$denominator==2L)
    check(z$covered==sum(v)&&z$value==mean(v)&&z$operation=='coverage')
    check(z$model_reference$value==.95&&is.null(z$mcse))
    cat('W2D3 REDUCED SCENARIO:',grid$n[i],grid$mu[i],z$covered,z$denominator,z$value,'\n')
}
cat('W2D3 INCOMPLETE COHORT AND CUSTODY CONTROLS\n');flush.console()
z<-performance(p,c(2L,0L,1L))
check(z$status=='PerformanceIncomplete'&&z$recorded==3L)
check(z$rows[[1]]$status=='Available'&&z$rows[[1]]$value==r$rows[[1]]$value)
check(z$rows[[2]]$status=='Withheld'&&z$rows[[2]]$recorded==1L&&z$rows[[2]]$available==1L&&is.null(z$rows[[2]]$denominator)&&is.null(z$rows[[2]]$value))
check(all(vapply(z$rows[3:6],function(x)x$status=='Withheld'&&x$recorded==0L,logical(1))))
orig<-performance(full,0L,original)
check(orig$declared==12000L&&orig$recorded==1L&&orig$status=='PerformanceIncomplete')
check(all(vapply(orig$rows,function(x)x$declared==2000L&&is.null(x$denominator)&&is.null(x$value),logical(1))))
# Isolate the old serialization boundary without assuming ALTREP behavior.
# Compare equal-value sorted vectors and then the entire corrected snapshots.
a0<-sort(c(2L,0L,1L));b0<-sort(0:2)
check(identical(a0,b0))
cat('W2D3 SLOT DIAGNOSTIC: old sorted vector hashes',hash(a0),hash(b0),'equal',identical(hash(a0),hash(b0)),'\n')
old_a<-z$identity;old_b<-z$identity;old_a$slots<-a0;old_b$slots<-b0
cat('W2D3 SLOT DIAGNOSTIC: old identity hashes equal',identical(hash(old_a),hash(old_b)),'\n')
replayed<-performance(p,0:2)
for(n in names(z)){
    eq<-identical(z[[n]],replayed[[n]])
    cat('W2D3 REPLAY FIELD:',n,eq,'\n')
    if(!eq)cat('W2D3 REPLAY DIFFERENCE:',paste(all.equal(z[[n]],replayed[[n]]),collapse='; '),'\n')
    check(eq)
}
check(identical(z,replayed))
check(identical(z$snapshot_id,hash(z$identity)))
check(identical(replayed$snapshot_id,hash(replayed$identity)))
check(fn('sl_w2d3_check')(z,p,src,profile,'wave2','r1',0:2))
check(!identical(z$snapshot_id,orig$snapshot_id))
badid<-z;badid$identity$slots<-c(0L,1L,3L)
err(fn('sl_w2d3_check')(badid,p,src,profile,'wave2','r1',0:2))
bad<-z;bad$rows[[1]]$value<--1;err(fn('sl_w2d3_check')(bad,p,src,profile,'wave2','r1',0:2))
err(performance(p,c(0L,0L)));err(performance(p,12L))
bad<-p;bad$identity$replicates<-1L;err(performance(bad,0L))
static<-fn('sl_w2d1_contracts')(src,profile,'wave2','r1');admit<-fn('sl_w2d3_admit_local')
q<-r$receipts[[1]];q$receipt$method<-r$receipts[[2]]$receipt$method;q$receipt_sha256<-hash(q$receipt);err(admit(q,p,static))
q<-r$receipts[[1]];q$receipt$method$aliases$m$result_sha256<-'bad';q$receipt_sha256<-hash(q$receipt);err(admit(q,p,static))
q<-r$receipts[[1]];q$receipt$method$role<-static$scenarios[[2]]$role;q$receipt_sha256<-hash(q$receipt);err(admit(q,p,static))
q<-r$receipts[[1]];q$receipt$operation$observation_sha256<-'bad';q$receipt$method$operation_sha256<-hash(q$receipt$operation);q$receipt_sha256<-hash(q$receipt);err(admit(q,p,static))
# Synthetic unavailable receipt control, not external admission.
q<-r$receipts[[1]];q$receipt$status<-'OperationUnavailable';q$receipt$method$status<-'OperationUnavailable';q$receipt$method$interval<-NULL;q$receipt_sha256<-hash(q$receipt)
a<-admit(q,p,static);check(a$status=='Withheld'&&is.null(a$membership))
reduce<-fn('sl_w2d3_reduce_local')
for(B in c(1L,2L,7L,2000L)){
    v<-as.integer(seq_len(B)%%2L);a<-reduce(v,B,B)
    check(a$status=='Available'&&a$denominator==B&&a$covered==sum(v)&&a$value==sum(v)/B)
    v[1]<-NA_integer_;a<-reduce(v,B,B)
    check(a$status=='Withheld'&&is.null(a$value)&&is.null(a$denominator))
}
check(reduce(c(0L,0L),2L,2L)$value==0&&reduce(c(1L,1L),2L,2L)$value==1)
err(reduce(c(1L,2L),2L,2L));err(reduce(c(1,0),2L,2L));err(reduce(c(1L,0L),2L,1L))
member<-fn('sl_w1d3_membership');hex<-fn('sl_a4_hex')
check(member(hex(0),hex(1),hex(0))==1L&&member(hex(0),hex(1),hex(1))==1L)
check(member(hex(1),hex(1),hex(1))==1L&&member(hex(1),hex(1),hex(0))==0L)
err(member(hex(1),hex(0),hex(0)))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2D3 SCOPED NATIVE REGISTERED COMPOSED COVERAGE PASS; %d assertions; twelve actual reduced units, six coverage references, complete prospective plan, incomplete and custody controls; no full campaign, durable ledger or ideal-law qualification\n',k))
