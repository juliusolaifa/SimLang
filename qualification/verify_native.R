args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
original<-sl_read(file.path(root,'wave4','BootstrapMean.study.siml'))
sr<-read.delim(file.path(root,'wave4','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(original),sr$sha256[sr$program=='BootstrapMean'&sr$kind=='study']))
txt<-rawToChar(original);Encoding(txt)<-'UTF-8'
s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
plan<-function(s)fn('sl_w4b2_plan')(s,profile,'wave4','r1')
p<-plan(s);full<-plan(original);h<-p$identity
static<-fn('sl_w4b1_contracts')(s,profile,'wave4','r1')
task<-fn('sl_w4b2_task_local');hash<-fn('sl_w1e4_hash');decode<-fn('sl_a4_unhex')
run<-function(slots,plan0=p)fn('sl_w4b2_execute')(plan0,s,profile,'wave4','r1',slots)
verify<-function(a,slots)fn('sl_w4b2_check')(a,p,s,profile,'wave4','r1',slots)
interval<-fn('sl_w4b3_interval_local');proc<-fn('sl_w4b1_procedure');reduce<-fn('sl_w4b3_reduce_local')
hex<-fn('sl_a4_hex');close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-12,check.attributes=FALSE))
cat('W4B3 EXACT MEAN AND EMPIRICAL QUANTILE REFERENCES\n');flush.console()
# Integer data give exact rational means before rounding, including ties.
for(n in c(2L,3L,20L,50L,100L)){
    pr<-proc(n);x<-as.double(seq_len(n)^2-3L*n)
    ix<-as.integer(1L+(seq_len(999L*n)*7L+rep(seq_len(999L),each=n))%%n)
    a<-interval(x,ix,pr);M<-matrix(ix,nrow=999L,byrow=TRUE)
    ref<-rowSums(matrix(x[M],nrow=999L))/n
    check(a$status=='Available'&&identical(a$inner$means,ref)&&a$inner$completed==999L)
    q<-as.double(stats::quantile(ref,c(.025,.975),type=1,names=FALSE))
    check(identical(c(decode(a$lower_bits),decode(a$upper_bits)),q))
    check(identical(a$ranks,list(25L,975L))&&!a$scientific_admission)
    for(j in c(1L,25L,499L,999L)){
        exact<-fn('sl_w3b2_sum')(x[M[j,]])
        z<-fn('sl_w3b2_round')(exact,mean(x[M[j,]]))
        check(identical(a$inner$means[j],z$value))
    }
}
a<-interval(rep(7.0,3),rep(1L,2997L),proc(3L))
check(a$status=='Available'&&decode(a$lower_bits)==7&&identical(a$lower_bits,a$upper_bits))
a<-interval(c(.Machine$double.xmax,-.Machine$double.xmax),rep(c(1L,2L),999L),proc(2L))
check(a$status=='Available'&&decode(a$lower_bits)==0&&identical(a$lower_bits,a$upper_bits))
a<-interval(c(2^-1074,0),rep(c(1L,2L),999L),proc(2L))
check(a$status=='Unresolved'&&a$code=='NONZERO_MEAN_UNDERFLOW'&&is.null(a$inner$means)&&is.null(a$lower_bits))
err(interval(c(1,2),rep(1L,1997),proc(2L)));err(interval(c(1,2),rep(3L,1998),proc(2L)))
cat('W4B3 OUTER COVERAGE FAILURE AND MCSE REFERENCES\n');flush.console()
labels<-c('Pending','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable','Covered','Uncovered')
G<-expand.grid(rep(list(labels),3),KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
for(i in seq_len(nrow(G))){
    st<-unname(as.character(unlist(G[i,],use.names=FALSE)));z<-reduce(st,3L);v<-z$results
    check(z$recorded==sum(st!='Pending')&&z$inner_replicates==999L&&!z$scientific_mcse_authorized)
    if(all(st %in% c('Covered','Uncovered'))){
        a<-as.double(st=='Covered')
        check(v$R$status=='Available'&&v$R$value==mean(a)&&v$R$denominator==3L)
        check(v$U$status=='NumericalMCSEAvailable'&&close(v$U$value,sd(a)/sqrt(3))&&v$U$denominator==3L&&!v$U$uncertainty_admitted)
    }else check(v$R$status=='Withheld'&&v$U$status=='Withheld'&&is.null(v$R$value)&&is.null(v$U$value))
    if(any(st %in% c('Pending','Unresolved')))check(v$F$status=='Withheld'&&is.null(v$F$value))
    else check(v$F$status=='Available'&&v$F$value==mean(st=='TerminalScientificFailure')&&v$F$denominator==3L)
}
for(B in 2:24)for(K in 0:B){
    a<-c(rep(1,K),rep(0,B-K));z<-reduce(ifelse(a==1,'Covered','Uncovered'),as.integer(B))$results$U
    check(close(z$value,sd(a)/sqrt(B))&&identical(z$observed_zero_variation,K==0||K==B)&&!z$population_zero_variance_established)
}
check(reduce('Covered',1L)$results$U$status=='InsufficientReplications')
cat('W4B3 REGISTERED FINITE INTERVAL REFERENCES\n');flush.console()
slots<-c(0L,4L,8L);execute<-function(slots)fn('sl_w4b3_execute')(p,s,profile,'wave4','r1',slots)
a<-execute(slots)
for(i in seq_along(a)){
    q<-a[[i]];g<-q$generation$receipt;z<-q$contribution;n<-g$resampling$shape[[2L]]
    x<-vapply(g$sample$payload$items,function(v)decode(v$bits),numeric(1),USE.NAMES=FALSE)
    M<-matrix(g$resampling$indices,nrow=999L,byrow=TRUE)
    ref<-apply(M,1,function(j)mean(x[j]));ep<-as.double(stats::quantile(ref,c(.025,.975),type=1,names=FALSE))
    check(identical(q$contribution_sha256,hash(z))&&identical(z$generation_sha256,q$generation$receipt_sha256))
    check(identical(z$observation_sha256,g$observation_sha256)&&identical(z$indices_sha256,g$resampling$indices_sha256))
    check(z$interval$status=='Available'&&close(z$interval$inner$means,ref)&&z$interval$inner$completed==999L)
    check(close(c(decode(z$interval$lower_bits),decode(z$interval$upper_bits)),ep))
    check(z$membership==as.integer(ep[1]<=0&&0<=ep[2])&&z$state==if(z$membership==1L)'Covered'else'Uncovered')
    check(decode(z$reference$bits)==0&&all(vapply(z$access,function(a)a$status=='authorized'&&!a$oracle,logical(1)))&&!z$scientific_admission)
    cat('W4B3 UNIT:',slots[i],'n',n,'999 means; endpoints',decode(z$interval$lower_bits),decode(z$interval$upper_bits),'state',z$state,'\n')
}
finish<-fn('sl_w4b3_finish_local');g<-a[[1]]$generation
bad<-g;bad$receipt$resampling$indices[1]<-21L;bad$receipt$resampling$indices_sha256<-hash(bad$receipt$resampling$indices);bad$receipt_sha256<-hash(bad$receipt);err(finish(bad,p,static))
bad<-g;bad$receipt$resampling$cursor$used<-0L;bad$receipt_sha256<-hash(bad$receipt);err(finish(bad,p,static))
# Synthetic failure-path receipt tests: not a claim of sampled exhaustion.
bad<-g;bad$receipt$status<-'ResamplingUnresolved';z<-bad$receipt$resampling;z$status<-'Unresolved';z$code<-'INDEX_REJECTION_EXHAUSTED';z$indices<-NULL;z$indices_sha256<-NULL
# Preserve named NULL fields for the structural branch.
z['indices']<-list(NULL);z['indices_sha256']<-list(NULL);z$failed_count<-1L;z$first_failed<-list(inner=1L,index=1L)
j<-which(z$accepted_attempt_counts>0L)[1];z$accepted_attempt_counts[j]<-z$accepted_attempt_counts[j]-1L
bad$receipt$resampling<-z;bad$receipt_sha256<-hash(bad$receipt);w<-finish(bad,p,static)
check(w$state=='Unresolved'&&is.null(w$interval)&&is.null(w$membership))
check(fn('sl_w4b3_check')(a[1],p,s,profile,'wave4','r1',0L))
err(execute(c(0L,0L)));err(execute(12L));check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4B3 SCOPED NATIVE FINITE BOOTSTRAP INTERVAL PASS; %d assertions; three registered units, 2997 inner means, exact dyadic rounding and percentile references, 216 outer state configurations, conditional binary numerical MCSE, strict replay; no full cohort campaign or unconditional uncertainty admission\n',k))
