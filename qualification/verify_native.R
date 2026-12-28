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
kernel <- fn('sl_w1f2_binary_moments'); moment <- fn('sl_w1f2_moments'); audit2 <- fn('sl_w1f2_check')
labels <- c('n00','n01','n10','n11')
counts <- function(v)as.list(setNames(as.integer(v),labels))
close <- function(a,b) isTRUE(all.equal(unname(a),unname(b),tolerance=1e-13,check.attributes=FALSE))
# Independent base R centered covariance references for every joint table
# of sizes 2 through 12, plus boundary cases at the registered cap.
cases <- 0L
for(B in 2:12)for(i in 0:B)for(j in 0:(B-i))for(l in 0:(B-i-j)) {
    v <- c(i,j,l,B-i-j-l); q <- kernel(counts(v))
    H <- cbind(rep(c(0,0,1,1),v),rep(c(0,1,0,1),v))
    check(close(q$mean,colMeans(H)))
    check(close(q$sample_covariance,stats::cov(H)))
    check(identical(q$joint_counts,counts(v))&&identical(q$n,as.integer(B)))
    cases <- cases+1L
}
for(v in list(c(24,0,0,0),c(0,24,0,0),c(0,0,24,0),c(0,0,0,24),c(12,0,0,12),c(0,12,12,0),c(21,1,1,1))) {
    q <- kernel(counts(v));H<-cbind(rep(c(0,0,1,1),v),rep(c(0,1,0,1),v))
    check(close(q$sample_covariance,stats::cov(H)))
    check(identical(unname(q$observed_zero_variation),apply(H,2,function(x)length(unique(x))==1L)))
    check(!q$population_zero_variance_established)
    cases <- cases+1L
}
q <- kernel(counts(c(1,2,3,4)));r <- kernel(counts(c(1,3,2,4)))
check(close(q$mean,rev(r$mean))&&close(q$sample_covariance,r$sample_covariance[2:1,2:1]))
check(kernel(counts(c(1,0,0,1)))$sample_covariance[1,2]>0)
check(kernel(counts(c(0,1,1,0)))$sample_covariance[1,2]<0)
check(kernel(counts(rep(1,4)))$sample_covariance[1,2]==0)
for(q in list(NULL,list(n00=2L),counts(c(1,0,0,0)),counts(c(25,0,0,0)),
              counts(c(-1,2,1,0)),list(n00=0.5,n01=1,n10=1,n11=0),
              list(n00=Inf,n01=1,n10=1,n11=0),list(n00=NA,n01=1,n10=1,n11=0),
              list(n00='2',n01=1,n10=1,n11=0),rev(counts(rep(1,4)))))
    checkerr(kernel(q))
cat('W1F2 INDEPENDENT TABLE REFERENCES PASS;',cases,'tables\n');flush.console()
make2 <- function(a,rr=a$receipts,ss=a$selectors)
    moment(a$plan,a$src,profile,'wave1','r1',a$metadata,ss,rr)
verify2 <- function(z,a)audit2(z,a$plan,a$src,profile,'wave1','r1',a$metadata,a$selectors,a$receipts)
a <- setup(base,2L,2L);z<-make2(a);u<-z$groups[[a$sid]]$U
H<-cbind(vapply(a$receipts,function(r)r$rows$Student$C$membership,integer(1)),
         vapply(a$receipts,function(r)r$rows$NormalApprox$C$membership,integer(1)))
check(identical(z$schema,'SimLang-W1F2-joint-moments-v0.1')&&identical(u$status,'MomentsAvailable'))
check(identical(u$contract,z$contracts$groups[[a$sid]]$U))
check(close(u$moments$mean,colMeans(H))&&close(u$moments$sample_covariance,stats::cov(H)))
check(is.null(u$mcse)&&!u$uncertainty_admitted&&!z$uncertainty_authorized&&!z$numerical_mcse_realized&&!z$dispatch_authorized)
check(identical(z,make2(a,rev(a$receipts),rev(a$selectors))))
check(isTRUE(verify2(z,a)))
q<-z;q$groups[[a$sid]]$U$moments$sample_covariance[1,2]<-123;checkerr(verify2(q,a))
q<-z;q$groups[[a$sid]]$U$moments$joint_counts$n00<-99L;checkerr(verify2(q,a))
q<-z;q$groups[[a$sid]]$U$contract$snapshot_id<-'forged';checkerr(verify2(q,a))
q<-a$receipts;q[[1L]]$rows$Student$C$membership<-1L-q[[1L]]$rows$Student$C$membership;checkerr(make2(a,q))
m<-make2(a,a$receipts[-1L])$groups[[a$sid]]$U
check(identical(m$status,'Withheld')&&is.null(m$moments)&&is.null(m$mcse))
b<-setup(base,1L,1L);m<-make2(b)$groups[[b$sid]]$U
check(identical(m$status,'InsufficientReplications')&&is.null(m$moments))
b<-setup(base,3L,1L);m<-make2(b)$groups[[b$sid]]$U
check(identical(m$status,'Withheld')&&is.null(m$moments))
reversed<-sub('paired_difference(C₁, C₂)','paired_difference(C₂, C₁)',base,fixed=TRUE)
b<-setup(reversed,2L,2L);m<-make2(b)$groups[[b$sid]]$U
check(close(m$moments$mean,rev(u$moments$mean))&&close(m$moments$sample_covariance,u$moments$sample_covariance[2:1,2:1]))
failed<-sub('s = sd(X)','s = sd(1)',base,fixed=TRUE)
b<-setup(failed,2L,2L);m<-make2(b)$groups[[b$sid]]$U
check(identical(m$status,'Withheld')&&is.null(m$moments)&&is.null(m$mcse))
check(identical(before,seed()))
cat('W1F2 SCOPED NATIVE JOINT MOMENTS PASS;',k,'assertions;',cases,'independent table references; no MCSE or full study execution\n')
