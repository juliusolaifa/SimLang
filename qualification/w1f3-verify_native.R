args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang')); profile<-fn('sl_installed_profile')()
source<-sl_read(file.path(root,'NormalMean.study.siml'))
key<-function(kind,id,rev='r1')fn('sl_key')(kind,fn('sl_i3_path')('wave1','NormalMean',id),rev)
tab<-read.delim(file.path(root,'PROCEDURE_METADATA.tsv'),colClasses='character',check.names=FALSE)
stopifnot(nrow(tab)==2L,all(tab$namespace=='wave1'),all(tab$revision=='r1'),all(tab$study=='NormalMean'),length(unique(tab$source_sha256))==1L)
metadata<-list(schema='SimLang-W1D1-metadata-v0.1',source_sha256=tab$source_sha256[1],study=key('study','study'),entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key('method',tab$method[i]),output=tab$output[i]),target=key('target',tab$target[i]),level=tab$level[i],representation=tab$representation[i],basis=tab$basis[i])))
f<-fn('sl_w1d1_contracts'); verify<-fn('sl_w1d1_check')
check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L};k<-0L
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before <- seed()
text <- rawToChar(source); Encoding(text)<-'UTF-8'
# Separate declared reduced study, not a subset silently used as complete.
base <- sub('[20, 50, 100]','20',text,fixed=TRUE)
base <- sub('[0, 1]','0',base,fixed=TRUE)
proc <- fn('sl_w1f1_procedure'); contract <- fn('sl_w1f1_contracts'); audit <- fn('sl_w1f1_check')
checkerr <- function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
k0 <- proc()
check(identical(k0$id,'fixed_iid_paired_coverage_v1'))
check(identical(k0$minimum_replications,2L)&&!k0$fallback&&!k0$ideal_law_exactness)
check(identical(k0$sample_covariance_denominator,'B-1')&&identical(k0$mean_variance_denominator,'B'))
check(identical(k0$independence,'model_assumption_not_proved_by_pseudorandom_streams'))
checkerr(proc('fixed_iid_normal_mean_delta_v1'));checkerr(proc('bootstrap'));checkerr(proc(NULL))
setup <- function(txt,B,registered) {
    s <- charToRaw(enc2utf8(sub('replicates = 2000',paste0('replicates = ',B),txt,fixed=TRUE)))
    m <- metadata;m$source_sha256<-digest::digest(s,algo='sha256',serialize=FALSE)
    p <- fn('sl_w1d1_contracts')(s,profile,'wave1','r1',m)
    sid <- p$scenarios[[1L]]$id
    ss <- lapply(seq_len(registered),function(i)fn('sl_5e_selector')(sid,i))
    pl <- fn('sl_w1d4_plan')(s,profile,'wave1','r1',m,ss)
    rr <- lapply(pl$selectors,function(i)fn('sl_w1d4_core_validated')(pl,p,s,profile,i))
    list(src=s,metadata=m,selectors=ss,plan=pl,receipts=rr,sid=sid)
}
make <- function(a,rr=a$receipts,ss=a$selectors,procedure=k0$id)
    contract(a$plan,a$src,profile,'wave1','r1',a$metadata,ss,rr,procedure)
verify <- function(z,a)
    audit(z,a$plan,a$src,profile,'wave1','r1',a$metadata,a$selectors,a$receipts)
kernel <- fn('sl_w1f3_binary_mcse'); realize <- fn('sl_w1f3_mcse'); audit3 <- fn('sl_w1f3_check')
labels <- c('n00','n01','n10','n11')
counts <- function(v)as.list(setNames(as.integer(v),labels))
close <- function(a,b)isTRUE(all.equal(unname(a),unname(b),tolerance=1e-13,check.attributes=FALSE))
# Independent centered difference references for every feasible table B=2..24.
# Also compare the previously qualified covariance contrast, allowing binary64
# cancellation in the independent reference, never clipping the candidate.
cases <- 0L
for(B in 2:24)for(i in 0:B)for(j in 0:(B-i))for(l in 0:(B-i-j)) {
    v<-c(i,j,l,B-i-j-l); q<-kernel(counts(v))
    A<-rep(c(0,0,1,1),v);C<-rep(c(0,1,0,1),v);D<-A-C
    reference<-stats::sd(D)/sqrt(B)
    check(close(q$mcse,reference)&&close(q$estimated_mean_variance,stats::var(D)/B))
    check(close(q$difference_mean,mean(D))&&identical(q$n,as.integer(B)))
    check(identical(q$observed_zero_variation,length(unique(D))==1L)&&!q$population_zero_variance_established)
    S<-fn('sl_w1f2_binary_moments')(counts(v))$sample_covariance
    check(close(q$estimated_mean_variance,drop(c(1,-1)%*%S%*%c(1,-1))/B))
    cases<-cases+1L
}
q<-kernel(counts(c(1,2,3,4)));r<-kernel(counts(c(1,3,2,4)))
check(identical(q$mcse,r$mcse)&&identical(q$difference_mean,-r$difference_mean))
check(kernel(counts(c(12,0,0,12)))$mcse==0)
check(kernel(counts(c(0,0,24,0)))$mcse==0)
check(kernel(counts(c(0,12,12,0)))$mcse>0)
check(close(kernel(counts(c(1,1,2,0)))$estimated_mean_variance,11/48))
for(q in list(NULL,list(n00=2L),counts(c(1,0,0,0)),counts(c(25,0,0,0)),counts(c(-1,2,1,0)),
              list(n00=0.5,n01=1,n10=1,n11=0),list(n00=Inf,n01=1,n10=1,n11=0),
              list(n00=NA,n01=1,n10=1,n11=0),list(n00='2',n01=1,n10=1,n11=0),rev(counts(rep(1,4)))))
    checkerr(kernel(q))
cat('W1F3 INDEPENDENT MCSE REFERENCES PASS;',cases,'tables\n');flush.console()
make3<-function(a,rr=a$receipts,ss=a$selectors)
    realize(a$plan,a$src,profile,'wave1','r1',a$metadata,ss,rr)
verify3<-function(z,a)audit3(z,a$plan,a$src,profile,'wave1','r1',a$metadata,a$selectors,a$receipts)
a<-setup(base,2L,2L);z<-make3(a);u<-z$groups[[a$sid]]$U
D<-vapply(a$receipts,function(r)r$rows$Student$C$membership-r$rows$NormalApprox$C$membership,integer(1))
check(identical(z$schema,'SimLang-W1F3-numerical-mcse-v0.1')&&identical(u$status,'NumericalMCSEAvailable'))
check(close(u$mcse,stats::sd(D)/sqrt(length(D))))
check(identical(u$contract,z$moments$groups[[a$sid]]$U$contract))
check(identical(u$moments_sha256,fn('sl_w1e4_hash')(z$moments$groups[[a$sid]]$U$moments)))
check(z$numerical_mcse_realized&&!z$uncertainty_authorized&&!z$dispatch_authorized&&!u$uncertainty_admitted)
check(!u$population_zero_variance_established)
check(identical(z,make3(a,rev(a$receipts),rev(a$selectors))))
check(isTRUE(verify3(z,a)))
q<-z;q$groups[[a$sid]]$U$mcse<-u$mcse+1;checkerr(verify3(q,a))
q<-z;q$groups[[a$sid]]$U$numerical$variance_numerator<-999;checkerr(verify3(q,a))
q<-z;q$groups[[a$sid]]$U$uncertainty_admitted<-TRUE;checkerr(verify3(q,a))
q<-a$receipts;q[[1L]]$rows$Student$C$membership<-1L-q[[1L]]$rows$Student$C$membership;checkerr(make3(a,q))
m<-make3(a,a$receipts[-1L]);v<-m$groups[[a$sid]]$U
check(identical(v$status,'Withheld')&&is.null(v$mcse)&&is.null(v$numerical)&&!m$numerical_mcse_realized)
b<-setup(base,1L,1L);v<-make3(b)$groups[[b$sid]]$U
check(identical(v$status,'InsufficientReplications')&&is.null(v$mcse)&&is.null(v$numerical))
b<-setup(base,3L,1L);v<-make3(b)$groups[[b$sid]]$U
check(identical(v$status,'Withheld')&&is.null(v$mcse))
reversed<-sub('paired_difference(C₁, C₂)','paired_difference(C₂, C₁)',base,fixed=TRUE)
b<-setup(reversed,2L,2L);v<-make3(b)$groups[[b$sid]]$U
check(identical(v$mcse,u$mcse)&&close(v$contract$point,-u$contract$point))
failed<-sub('s = sd(X)','s = sd(1)',base,fixed=TRUE)
b<-setup(failed,2L,2L);v<-make3(b)$groups[[b$sid]]$U
check(identical(v$status,'Withheld')&&is.null(v$mcse)&&!v$uncertainty_admitted)
check(identical(before,seed()))
cat('W1F3 SCOPED NATIVE NUMERICAL MCSE PASS;',k,'assertions;',cases,'independent table references; no integrated admission or full study execution\n')
