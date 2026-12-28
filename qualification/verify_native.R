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
snap <- fn('sl_w1f4_snapshot'); audit4 <- fn('sl_w1f4_check'); hash <- fn('sl_w1e4_hash')
close <- function(a,b) isTRUE(all.equal(unname(a),unname(b),tolerance=5e-12,check.attributes=FALSE))
setup <- function(txt,B,registered,levels=c('0.95','0.95'),all_scenarios=TRUE) {
    s <- charToRaw(enc2utf8(sub('replicates = 2000',paste0('replicates = ',B),txt,fixed=TRUE)))
    m <- metadata;m$source_sha256<-digest::digest(s,algo='sha256',serialize=FALSE)
    for(i in seq_along(m$entries))m$entries[[i]]$level<-levels[i]
    p <- fn('sl_w1d1_contracts')(s,profile,'wave1','r1',m)
    scs <- p$static$semantic$scenarios
    ids <- vapply(scs,function(x)x$id,character(1))
    if(!all_scenarios)ids<-ids[1L]
    ss <- unlist(lapply(ids,function(sid)lapply(seq_len(registered),function(i)fn('sl_5e_selector')(sid,i))),recursive=FALSE,use.names=FALSE)
    pl <- fn('sl_w1d4_plan')(s,profile,'wave1','r1',m,ss)
    rr <- lapply(pl$selectors,function(i)fn('sl_w1d4_core_validated')(pl,p,s,profile,i))
    list(src=s,metadata=m,selectors=ss,plan=pl,receipts=rr,scenarios=scs,sid=ids[1L])
}
make4 <- function(a,rr=a$receipts,ss=a$selectors,procedure=k0$id)
    snap(a$plan,a$src,profile,'wave1','r1',a$metadata,ss,rr,procedure)
verify4 <- function(z,a,rr=a$receipts)
    audit4(z,a$plan,a$src,profile,'wave1','r1',a$metadata,a$selectors,rr)
errcode <- function(expr,code) {
    e<-tryCatch(force(expr),error=function(e)e)
    check(inherits(e,'simlang_w1b_error')&&identical(e$code,code))
}
parent <- function(z)z$numerical_preview$moments$contracts$snapshot
refs <- function(a,s,pA=.975,pB=.975) {
    rr<-Filter(function(r)identical(r$unit$scenario,s$id),a$receipts)
    mu<-as.double(s$design[['μ']]$literal);n<-s$draw$count
    x<-lapply(rr,function(r)vapply(r$sample$payload$items,function(t)fn('sl_a4_unhex')(t$bits),numeric(1)))
    mm<-vapply(x,mean,numeric(1));ss<-vapply(x,sd,numeric(1))
    member<-function(c0)as.integer(mm-c0*ss/sqrt(n)<=mu & mu<=mm+c0*ss/sqrt(n))
    av<-member(qt(pA,n-1));bv<-member(qnorm(pB));d<-av-bv
    list(R=sqrt(mean((mm-mu)^2)),A=mean(av),B=mean(bv),D=mean(d),
         U=if(length(d)>1L)sd(d)/sqrt(length(d))else NULL,d=d)
}
cat('W1F4 ORIGINAL SIX-SCENARIO REDUCED STUDY\n');flush.console()
a<-setup(text,2L,2L);z<-make4(a);p<-parent(z)
check(identical(z$schema,'SimLang-W1F4-integrated-snapshot-v0.1'))
check(z$status=='PerformanceAvailable'&&z$point_status=='PointPerformanceAvailable')
check(z$uncertainty_requested==6L&&z$uncertainty_admitted==6L&&z$uncertainty_authorized&&!z$dispatch_authorized)
check(identical(z$snapshot_id,hash(z$identity))&&!identical(z$snapshot_id,p$snapshot_id))
check(identical(z$identity$point_snapshot_id,p$snapshot_id)&&identical(z$identity$point_identity,p$identity))
check(identical(z$identity$rows_sha256,hash(z$rows))&&identical(z$identity$numerical_preview_sha256,hash(z$numerical_preview)))
check(length(p$identity$receipt_versions)==12L)
for(s in a$scenarios) {
    r<-z$rows[[s$id]];pr<-p$rows[[s$id]];u<-r$U;v<-refs(a,s)
    check(identical(names(r),c('R','C₁','C₂','Δ','U')))
    check(identical(r[-5L],pr[-5L])&&pr$U$status=='UncertaintyPending'&&is.null(pr$U$value))
    expected<-c(v$R,v$A,v$B,v$D,v$U)
    for(i in seq_along(r)) {
        check(r[[i]]$status=='Available'&&r[[i]]$denominator==2L&&r[[i]]$available==2L&&close(r[[i]]$value,expected[i]))
    }
    c1<-u$uncertainty
    check(c1$admitted&&identical(c1$procedure,k0)&&identical(c1$point_evaluation,r[['Δ']]$key))
    check(identical(c1$target,u$target)&&identical(c1$point_value,r[['Δ']]$value)&&identical(c1$point_snapshot_id,p$snapshot_id))
    check(identical(c1$cohort,p$performance$contracts$cohorts[[s$id]])&&!c1$population_zero_variance_established)
    check(identical(c1$observed_zero_variation,v$U==0)&&identical(c1$numerical_sha256,hash(z$numerical_preview$groups[[s$id]]$U$numerical)))
}
cat('W1F4 PARTIAL COHORT AND SCENARIO ISOLATION\n');flush.console()
missing<-make4(a,a$receipts[-1L]);sid<-a$sid
check(missing$status=='PerformanceIncomplete'&&missing$uncertainty_requested==6L&&missing$uncertainty_admitted==5L)
u<-missing$rows[[sid]]$U
check(u$status=='Withheld'&&u$available==1L&&is.null(u$value)&&is.null(u$denominator)&&!u$uncertainty$admitted)
check(!identical(missing$snapshot_id,z$snapshot_id))
for(s in setdiff(names(z$rows),sid)) {
    check(identical(missing$rows[[s]][-5L],z$rows[[s]][-5L]))
    check(identical(missing$rows[[s]]$U$value,z$rows[[s]]$U$value)&&missing$rows[[s]]$U$uncertainty$admitted)
}
cat('W1F4 INDEPENDENT ALTERNATIVE LEVELS AND MULTIPLE REQUESTS\n');flush.console()
# Predeclared distinct nominal levels; fixture only, not a new science campaign.
alt<-sub('StudentT(n - 1), 0.975','StudentT(n - 1), 0.75',base,fixed=TRUE)
alt<-sub('Normal(0, 1), 0.975','Normal(0, 1), 0.51',alt,fixed=TRUE)
alt<-sub('U = mcse(Δ)',paste('U = mcse(Δ)','Alias = mcse(Δ)','Reverse = paired_difference(C₂, C₁)','V = mcse(Reverse)','Self = paired_difference(C₁, C₁)','W = mcse(Self)',sep='\n        '),alt,fixed=TRUE)
b<-setup(alt,8L,8L,levels=c('0.5','0.02'));q<-make4(b);r<-q$rows[[b$sid]]
v<-refs(b,b$scenarios[[1L]],.75,.51)
check(q$uncertainty_requested==4L&&q$uncertainty_admitted==4L&&q$status=='PerformanceAvailable')
check(close(r$U$value,v$U)&&close(r[['Δ']]$value,v$D)&&close(r$Alias$value,v$U))
check(close(r$V$value,v$U)&&close(r$Reverse$value,-v$D)&&r$W$value==0&&r$Self$value==0)
check(!identical(r$U$key,r$Alias$key)&&identical(r$U$uncertainty$point_evaluation,r$Alias$uncertainty$point_evaluation))
check(identical(r$V$uncertainty$ordered_operands,rev(r$U$uncertainty$ordered_operands)))
check(r$W$uncertainty$observed_zero_variation&&!r$W$uncertainty$population_zero_variance_established)
cat('W1F4 ALTERNATIVE FIXTURE MCSE:',format(v$U,digits=17),'; paired differences:',paste(v$d,collapse=','),'\n')
cat('W1F4 REPLAY, REFUSALS AND BOUNDARIES\n');flush.console()
b<-setup(base,2L,2L);q<-make4(b);sid<-b$sid
check(identical(q,make4(b,rev(b$receipts),rev(b$selectors))))
check(isTRUE(verify4(q,b)))
bad<-q;bad$rows[[sid]]$U$value<-q$rows[[sid]]$U$value+1
errcode(verify4(bad,b),'INTEGRATED_UNCERTAINTY_REPLAY')
bad<-q;bad$rows[[sid]]$U$uncertainty$point_evaluation<-q$rows[[sid]]$R$key
errcode(verify4(bad,b),'INTEGRATED_UNCERTAINTY_REPLAY')
bad<-q;bad$identity$rows_sha256<-'forged';errcode(verify4(bad,b),'INTEGRATED_UNCERTAINTY_REPLAY')
bad<-b$receipts;bad[[1L]]$rows$Student$C$membership<-1L-bad[[1L]]$rows$Student$C$membership
errcode(make4(b,bad),'RECEIPT_REPLAY')
errcode(make4(b,c(b$receipts,b$receipts[1L])),'RECEIPT_DUPLICATE')
errcode(make4(b,procedure='unregistered'),'MCSE_PROCEDURE')
b<-setup(base,1L,1L);q<-make4(b);r<-q$rows[[b$sid]]
check(q$status=='PerformanceIncomplete'&&q$point_status=='PointPerformanceAvailable'&&q$uncertainty_admitted==0L&&!q$uncertainty_authorized)
check(r$U$status=='InsufficientReplications'&&is.null(r$U$value)&&is.null(r$U$denominator)&&!r$U$uncertainty$admitted)
b<-setup(base,2000L,1L);q<-make4(b);r<-q$rows[[b$sid]]
check(r$U$status=='Withheld'&&r$U$declared==2000L&&r$U$registered==1L&&is.null(r$U$value))
failed<-sub('s = sd(X)','s = sd(1)',base,fixed=TRUE)
b<-setup(failed,2L,2L);q<-make4(b);r<-q$rows[[b$sid]]
check(r[['C₁']]$status=='Withheld'&&r[['C₂']]$status=='Available'&&r[['Δ']]$status=='Withheld')
check(r$U$status=='Withheld'&&!r$U$uncertainty$admitted&&is.null(r$U$value)&&q$uncertainty_admitted==0L)
none<-sub('        U = mcse(Δ)\n','',base,fixed=TRUE)
b<-setup(none,2L,2L);q<-make4(b)
check(q$status=='PointPerformanceAvailableNoUncertaintyRequested'&&q$uncertainty_requested==0L&&q$uncertainty_admitted==0L&&!q$uncertainty_authorized)
check(identical(q$rows,parent(q)$rows))
check(identical(before,seed()))
cat('W1F4 SCOPED NATIVE INTEGRATED UNCERTAINTY PASS;',k,'assertions; six reduced original scenarios, alternative levels, incomplete evidence; no full study execution\n')
