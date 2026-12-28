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
before<-seed(); p<-fn('sl_w1d1_contracts')(source,profile,'wave1','r1',metadata)
scs<-p$static$semantic$scenarios
checkerr<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
sel<-fn('sl_5e_selector'); planfun<-fn('sl_w1d4_plan'); exec<-fn('sl_w1d4_execute'); verify<-fn('sl_w1d4_check')
roster<-unlist(lapply(scs,function(s)lapply(1:2,function(r)sel(s$id,r))),recursive=FALSE,use.names=FALSE)
# Separately declared reduced study; do not treat the original partial roster as complete.
text<-rawToChar(source);Encoding(text)<-'UTF-8'
src<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',text,fixed=TRUE)))
md<-metadata;md$source_sha256<-digest::digest(src,algo='sha256',serialize=FALSE)
pl<-planfun(src,profile,'wave1','r1',md,roster)
core<-fn('sl_w1d4_core'); reduce<-fn('sl_w1e3_reduce'); validate3<-fn('sl_w1e3_check')
run<-function(s)core(pl,src,profile,'wave1','r1',md,s)
receipts<-lapply(pl$selectors,run)
calc<-function(rr=receipts)reduce(pl,src,profile,'wave1','r1',md,roster,rr)
z<-calc();check(length(z$results)==6L);check(!z$uncertainty_authorized&&!z$dispatch_authorized)
check(identical(z$schema,'SimLang-W1E3-performance-v0.1'))
# Independent reference: compute membership directly on each represented sample.
hex<-fn('sl_a4_unhex'); old<-fn('sl_w1e2_reduce')(pl,src,profile,'wave1','r1',md,roster,receipts)
for(s in scs){
    rr<-Filter(function(r)identical(r$unit$scenario,s$id),receipts)
    mu<-as.double(s$design[['μ']]$literal); n<-s$draw$count
    x<-lapply(rr,function(r)vapply(r$sample$payload$items,function(a)hex(a$bits),numeric(1)))
    mm<-vapply(x,mean,numeric(1)); ss<-vapply(x,sd,numeric(1))
    member<-function(c0)as.integer(mm-c0*ss/sqrt(n)<=mu & mu<=mm+c0*ss/sqrt(n))
    av<-member(qt(.975,n-1)); bv<-member(qnorm(.975))
    a<-z$results[[s$id]]; d<-a[['Δ']]
    for(nm in c('R','C₁','C₂','U'))check(identical(a[[nm]],old$results[[s$id]][[nm]]))
    check(d$status=='Available'&&d$denominator==2L&&d$available==2L&&d$declared==2L)
    check(d$value==mean(av-bv));check(d$value==a[['C₁']]$value-a[['C₂']]$value)
    check(identical(vapply(d$contributions,function(r)r$left$value,integer(1)),av))
    check(identical(vapply(d$contributions,function(r)r$right$value,integer(1)),bv))
    check(identical(vapply(d$contributions,function(r)r$value,integer(1)),av-bv))
    check(identical(lapply(d$contributions,function(r)r$selector),d$contract$cohort$registered_units))
    check(identical(d$joint_counts,list(n00=sum(av==0L&bv==0L),n01=sum(av==0L&bv==1L),n10=sum(av==1L&bv==0L),n11=sum(av==1L&bv==1L))))
    check(a$U$status=='UncertaintyPending'&&is.null(a$U$value))
}
check(identical(z,calc(rev(receipts))))
# Mathematical-only helper controls, not evidence admission: exercise every joint
# cell and shuffled row identities. Both rows in each test have identical bits.
pair<-fn('sl_w1e3_pair_rows'); a<-z$results[[1L]]; e<-a[['Δ']]$contract
for(i in 0:1)for(j in 0:1){
    l<-a[['C₁']]; r<-a[['C₂']]
    l$contributions<-lapply(l$contributions,function(t){t$value<-i;t})
    r$contributions<-lapply(r$contributions,function(t){t$value<-j;t})
    l$value<-as.double(i);r$value<-as.double(j)
    d<-pair(e,l,r);check(d$value==i-j)
    nm<-paste0('n',i,j);check(d$joint_counts[[nm]]==2L&&sum(unlist(d$joint_counts))==2L)
    r$contributions<-rev(r$contributions);check(identical(d,pair(e,l,r)))
}
l<-a[['C₁']];r<-a[['C₂']];r$contributions[[2L]]<-r$contributions[[1L]];checkerr(pair(e,l,r))
checkerr(pair(e,a[['C₂']],a[['C₁']]))
checkerr(pair(e,l,z$results[[2L]][['C₂']]))
r<-a[['C₂']];r$contributions[[1L]]$value<-2L;checkerr(pair(e,l,r))
# The full source has incomplete declared roster even when its one receipt is valid.
small<-list(roster[[1L]]);sp<-planfun(source,profile,'wave1','r1',metadata,small)
r<-core(sp,source,profile,'wave1','r1',metadata,small[[1L]])
f<-function(rr)reduce(sp,source,profile,'wave1','r1',metadata,small,rr)
a<-f(list(r));d<-a$results[[small[[1L]]$scenario]][['Δ']]
check(d$status=='Withheld'&&is.null(d$value)&&is.null(d$denominator)&&is.null(d$joint_counts)&&d$reason=='incomplete_declared_roster')
check(all(vapply(a$results,function(b)b[['Δ']]$status=='Withheld',logical(1))))
checkerr(f(list(r,r)));q<-r;q$rows$Student$C$membership<-1L-q$rows$Student$C$membership;checkerr(f(list(q)))
checkerr(f(list(receipts[[1L]])))
check(isTRUE(validate3(a,sp,source,profile,'wave1','r1',metadata,small,list(r))))
q<-a;q$results[[small[[1L]]$scenario]][['Δ']]$denominator<-1L;checkerr(validate3(q,sp,source,profile,'wave1','r1',metadata,small,list(r)))
# Complete registered two-unit scenario but one missing receipt: withhold pairing.
two<-roster[1:2];tp<-planfun(src,profile,'wave1','r1',md,two)
tr<-core(tp,src,profile,'wave1','r1',md,two[[1L]])
b<-reduce(tp,src,profile,'wave1','r1',md,two,list(tr))$results[[two[[1L]]$scenario]][['Δ']]
check(b$status=='Withheld'&&b$available==1L&&is.null(b$joint_counts)&&is.null(b$value)&&is.null(b$denominator)&&b$reason=='incomplete_paired_operands')
# Complete one-unit scenario, deliberate failure in one method.
single<-sub('replicates = 2000','replicates = 1',text,fixed=TRUE)
failed<-sub('s = sd(X)','s = sd(1)',single,fixed=TRUE)
fs<-charToRaw(enc2utf8(failed)); fm<-metadata;fm$source_sha256<-digest::digest(fs,algo='sha256',serialize=FALSE)
fp<-planfun(fs,profile,'wave1','r1',fm,small);fr<-core(fp,fs,profile,'wave1','r1',fm,small[[1L]])
b<-reduce(fp,fs,profile,'wave1','r1',fm,small,list(fr))$results[[small[[1L]]$scenario]]
check(b[['C₁']]$status=='Withheld'&&b[['C₂']]$status=='Available')
d<-b[['Δ']];check(d$status=='Withheld'&&is.null(d$denominator)&&is.null(d$joint_counts)&&is.null(d$value))
check(d$contributions[[1L]]$left$status=='Withheld'&&d$contributions[[1L]]$right$status=='Available')
# Source-defined discordant procedures, negative and positive differences and self pairing.
expr<-'interval(m - c × s / sqrt(n), m + c × s / sqrt(n))'
negative<-sub(expr,'interval(2, 3)',single,fixed=TRUE)
negative<-sub(expr,'interval(0, 1)',negative,fixed=TRUE)
negative<-sub('U = mcse(Δ)','U = mcse(Δ)\n        Reverse = paired_difference(C₂, C₁)\n        Self = paired_difference(C₁, C₁)',negative,fixed=TRUE)
ns<-charToRaw(enc2utf8(negative)); nm<-metadata;nm$source_sha256<-digest::digest(ns,algo='sha256',serialize=FALSE)
np<-planfun(ns,profile,'wave1','r1',nm,small); nr<-core(np,ns,profile,'wave1','r1',nm,small[[1L]])
zz<-reduce(np,ns,profile,'wave1','r1',nm,small,list(nr)); b<-zz$results[[small[[1L]]$scenario]]
check(b[['C₁']]$value==0&&b[['C₂']]$value==1)
check(b[['Δ']]$status=='Available'&&b[['Δ']]$value==-1&&b[['Δ']]$joint_counts$n01==1L)
check(b$Reverse$status=='Available'&&b$Reverse$value==1&&b$Reverse$joint_counts$n10==1L)
check(b$Self$status=='Available'&&b$Self$value==0&&b$Self$joint_counts$n00==1L)
check(identical(b$Reverse$contract$ports,rev(b[['Δ']]$contract$ports)))
check(identical(b$Reverse$contributions[[1L]]$selector,b[['Δ']]$contributions[[1L]]$selector))
q<-zz;q$results[[small[[1L]]$scenario]][['Δ']]$joint_counts$n01<-0L
checkerr(validate3(q,np,ns,profile,'wave1','r1',nm,small,list(nr)))
check(identical(before,seed()))
cat('W1E3 SCOPED NATIVE PAIRED PERFORMANCE PASS;',k,'assertions; 12 registered reduced-study units; no MCSE or full study execution\n')
