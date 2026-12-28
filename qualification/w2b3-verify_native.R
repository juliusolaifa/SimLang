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
src<-sl_read(file.path(root,'wave2','MeanTests.study.siml'))
txt<-rawToChar(src);Encoding(txt)<-'UTF-8'
tab2<-read.delim(file.path(root,'wave2','MeanTests.nominal.tsv'),colClasses='character',check.names=FALSE)
key2<-function(kind,id,rev='r1',study='MeanTests')fn('sl_key')(kind,fn('sl_i3_path')('wave2',study,id),rev)
md<-list(schema='SimLang-W2B1-metadata-v0.1',source_sha256=tab2$source_sha256[1L],study=key2('study','study'),
    entries=lapply(seq_len(nrow(tab2)),function(i)list(port=list(producer=key2('method',tab2$method[i]),output=tab2$output[i]),
        target=key2('target',tab2$target[i]),level=tab2$level[i],rule=tab2$rule[i],boundary=tab2$boundary[i])))
make<-function(s=src,m=md,rev='r1')fn('sl_w2b1_contracts')(s,profile,'wave2',rev,m)
audit<-function(z,s=src,m=md)fn('sl_w2b1_check')(z,s,profile,'wave2','r1',m)
modify<-function(t,m=md){s<-charToRaw(enc2utf8(t));m$source_sha256<-digest::digest(s,algo='sha256',serialize=FALSE);list(s=s,m=m)}
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-12,check.attributes=FALSE))
decode<-fn('sl_a4_unhex');hex<-fn('sl_a4_hex')
planfun<-fn('sl_w2b3_plan');runfun<-fn('sl_w2b3_run')
plan<-function(s=src,m=md)planfun(s,profile,'wave2','r1',m)
run<-function(z,slots,s=src,m=md)runfun(z,s,profile,'wave2','r1',m,slots)
hash<-fn('sl_w1e4_hash')
cat('W2B3 EXACT INHERITED FULL PLAN AND TASK REGRESSION\n');flush.console()
old<-new.env(parent=asNamespace('SimLang'))
for(f in c('w1d-registered.R','w1g-plan.R','w1g-task.R'))sys.source(file.path(root,'w2b3-reference',f),envir=old)
# One small estimation scenario, identical manifest environment and operands.
w1txt<-sub('[0, 1]','0',base,fixed=TRUE)
w1txt<-sub('replicates = 2000','replicates = 2',w1txt,fixed=TRUE)
w1src<-charToRaw(enc2utf8(w1txt));w1md<-metadata
w1md$source_sha256<-digest::digest(w1src,algo='sha256',serialize=FALSE)
w1p<-fn('sl_w1d1_contracts')(w1src,profile,'wave1','r1',w1md)
w1a<-old$sl_w1g1_plan(w1src,profile,'wave1','r1',w1md)
w1b<-fn('sl_w1g1_plan')(w1src,profile,'wave1','r1',w1md)
check(identical(w1a,w1b))
check(identical(old$sl_w1g2_core_local(w1a,w1p,w1src,profile,0L),
                fn('sl_w1g2_core_local')(w1b,w1p,w1src,profile,0L)))
cat('W2B3 ORIGINAL PROSPECTIVE PLAN AND EXACT DECIMAL CONVERSION EVIDENCE\n');flush.console()
full<-plan()
check(full$identity$declared_units==12000L&&length(full$identity$blocks)==6L&&!full$registered_state_realized&&!full$scientific_admission)
ref<-expand.grid(mu=c(0,.2,.5),n=c(20,100),KEEP.OUT.ATTRS=FALSE)
for(i in 1:6) {
    b<-full$identity$blocks[[i]];l<-b$law;mu<-ref$mu[i]
    check(b$first_slot==(i-1L)*2000L&&b$last_slot==i*2000L-1L&&l$count==ref$n[i])
    check(identical(fn('sl_c4_items')(l$law$law$outcome$payload$parameters$mean)[[1L]],mu))
    if(mu==.2){
        a<-l$source_mean_conversions[['μ']]
        check(identical(a$exact_decimal,list(sign=1L,digits='2',exponent=-1L))&&!a$source_exactness)
        check(a$literal_outcome$payload$items[[1L]]$relation=='rounded_unbounded'&&identical(decode(a$represented_bits),mu))
    } else check(length(l$source_mean_conversions)==0L)
}
check(identical(before,seed()))
cat('W2B3 ACTUAL REDUCED REGISTERED STUDY AND INDEPENDENT R STREAMS\n');flush.console()
a<-modify(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE))
z<-plan(a$s,a$m)
r<-run(z,11:0,a$s,a$m)
check(r$declared==12L&&r$recorded==12L&&r$status=='PerformanceAvailable'&&!r$ideal_law_exactness&&!r$dispatch_authorized)
check(identical(r$identity$slots,0:11))
check(identical(before,seed()))
# Reference draws via base R's independent stream advancement, then direct
# statistics and Boolean decisions. No SimLang sampling or reduction helpers.
reference<-function() {
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);s<-get('.Random.seed',.GlobalEnv)
    out<-vector('list',12L)
    for(i in seq_len(12L)){
        j<-(i-1L)%/%2L+1L;n<-ref$n[j];mu<-ref$mu[j]
        assign('.Random.seed',s,.GlobalEnv);u<-runif(2L*n)
        x<-mu+sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)])
        out[[i]]<-list(x=x,u=u,decision=c(abs(sqrt(n)*mean(x)/sd(x))>qt(.975,n-1),
                                            abs(sqrt(n)*mean(x))>qnorm(.975)))
        s<-parallel::nextRNGStream(s)
    }
    out
}
rr<-reference()
for(i in seq_len(12L)) {
    q<-r$receipts[[i]];x<-q$receipt;v<-rr[[i]]
    check(identical(q$slot,as.integer(i-1L))&&identical(q$receipt_sha256,hash(x))&&x$status=='RegisteredAdmitted')
    check(close(x$sample$numerators*fn('sl_5b_norm'),v$u))
    obs<-vapply(x$sample$payload$items,function(t)decode(t$bits),numeric(1))
    check(close(obs,v$x)&&identical(x$methods$observation$bits,as.list(vapply(obs,hex,character(1),USE.NAMES=FALSE))))
    check(identical(x$hypothesis_truth,ref$mu[(i-1L)%/%2L+1L]==0))
    for(j in 1:2){
        o<-x$rows[[j]][['δ']]
        check(o$status=='RegisteredAdmitted'&&identical(o$decision,v$decision[j])&&!o$ideal_law_exactness)
        check(identical(o$decision,decode(o$statistic_bits)>decode(o$critical_bits)))
    }
}
for(i in 1:6) {
    j<-2L*i-1L
    A<-c(rr[[j]]$decision[1L],rr[[j+1L]]$decision[1L]);D<-c(rr[[j]]$decision[2L],rr[[j+1L]]$decision[2L])
    ev<-r$rows[[i]];truth<-ref$mu[i]==0
    check(identical(names(ev),c('R','S','P','Q','Δ')))
    check(ev$R$value==mean(A)&&ev$Q$value==mean(D)&&ev[['Δ']]$value==mean(as.integer(A)-as.integer(D)))
    good<-if(truth)ev$S else ev$P;empty<-if(truth)ev$P else ev$S
    check(good$status=='Available'&&good$value==mean(A)&&good$denominator==2L)
    check(empty$status=='EmptyEligibleCohort'&&empty$declared_eligible==0L&&empty$available==0L&&is.null(empty$value)&&is.null(empty$denominator))
    check(identical(ev[['Δ']]$joint_counts,list(n00=sum(!A&!D),n01=sum(!A&D),n10=sum(A&!D),n11=sum(A&D))))
    cat('W2B3 REDUCED SCENARIO:',ref$n[i],ref$mu[i],'Student',ev$R$value,'KnownVariance',ev$Q$value,'Difference',ev[['Δ']]$value,'\n')
}
check(identical(before,seed()))
cat('W2B3 INCOMPLETE COHORT AND FAILURE CONTROLS\n');flush.console()
# One original-plan slot must not masquerade as a complete denominator.
inc<-run(full,4000L)
check(inc$status=='PerformanceIncomplete'&&inc$recorded==1L&&inc$declared==12000L)
ev<-inc$rows[[3L]]
check(ev$R$status=='Withheld'&&ev$R$available==1L&&is.null(ev$R$value)&&is.null(ev$R$denominator))
check(ev$S$status=='EmptyEligibleCohort'&&ev$P$status=='Withheld'&&ev$P$declared_eligible==2000L)
# Force actual zero spread by an explicit changed source, not by replacing data.
failtxt<-sub('sd(X)','sd(X - X)',txt,fixed=TRUE)
failtxt<-sub('[20, 100]','20',failtxt,fixed=TRUE)
failtxt<-sub('[0, 0.2, 0.5]','0',failtxt,fixed=TRUE)
failtxt<-sub('replicates = 2000','replicates = 1',failtxt,fixed=TRUE)
check(!identical(failtxt,txt)&&grepl('sd(X - X)',failtxt,fixed=TRUE))
f0<-modify(failtxt);fp<-plan(f0$s,f0$m);fv<-run(fp,0L,f0$s,f0$m)
check(fv$declared==1L&&fv$recorded==1L&&fv$status=='PerformanceIncomplete')
check(fv$receipts[[1L]]$receipt$status=='PartiallyWithheld')
ev<-fv$rows[[1L]]
check(ev$R$status=='Withheld'&&ev$R$available==0L&&is.null(ev$R$value))
check(ev$S$status=='Withheld'&&ev$P$status=='EmptyEligibleCohort'&&ev$Q$status=='Available')
check(ev[['Δ']]$status=='Withheld'&&is.null(ev[['Δ']]$denominator))
# Check exact ordered pairing against independently enumerated short binary tables.
p<-make(a$s,a$m);sc<-p$scenarios[[1L]];ports<-lapply(sc$roles,function(m)m[['δ']]$qualifiers$port)
tables<-expand.grid(a1=0:1,a2=0:1,b1=0:1,b2=0:1,KEEP.OUT.ATTRS=FALSE)
for(i in 1:nrow(tables)){
    x<-as.double(unlist(tables[i,],use.names=FALSE));A<-x[1:2];D<-x[3:4]
    q<-fn('sl_w2b3_reduce_local')(sc$evaluations,cbind(A,D),unname(ports),2L,2L)
    check(q$R$value==mean(A)&&q$Q$value==mean(D)&&q[['Δ']]$value==mean(A-D))
}
checkerr(run(z,c(1L,1L),a$s,a$m));checkerr(run(z,12L,a$s,a$m))
bad<-z;bad$identity$config$seed<-2027L;bad$plan_id<-hash(bad$identity)
checkerr(run(bad,0L,a$s,a$m))
# Replay one incomplete batch and reject a tampered derived value without
# executing a second complete reduced campaign.
check(isTRUE(fn('sl_w2b3_check')(inc,full,src,profile,'wave2','r1',md,4000L)))
bad<-inc;bad$rows[[3L]]$R$value<-0
checkerr(fn('sl_w2b3_check')(bad,full,src,profile,'wave2','r1',md,4000L))
check(identical(before,seed()))
cat('W2B3 SCOPED NATIVE REGISTERED HYPOTHESIS PERFORMANCE PASS;',k,'assertions; twelve actual reduced units, 24 decisions, six scenarios, sixteen paired tables, original plan and selected incomplete unit, source failure; no durable ledger or full production campaign\n')
