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
snap<-fn('sl_w1e4_snapshot'); audit<-fn('sl_w1e4_check')
make<-function(rr=receipts,ss=roster)snap(pl,src,profile,'wave1','r1',md,ss,rr)
z<-make(); old<-calc()
check(identical(z$schema,'SimLang-W1E4-snapshot-v0.1'))
check(identical(z$performance,old));check(z$status=='PointPerformanceAvailable')
check(!z$dispatch_authorized&&!z$uncertainty_authorized)
check(identical(z$identity$source_sha256,md$source_sha256))
check(identical(z$identity$software_manifest_sha256,digest::digest(file=fn('sl_installed_manifest')(),algo='sha256',serialize=FALSE)))
check(length(z$identity$receipt_versions)==12L)
check(all(vapply(z$identity$receipt_versions,function(v)v$status=='VerifiedReceipt'&&grepl('^[0-9a-f]{64}$',v$sha256),logical(1))))
check(identical(lapply(z$identity$receipt_versions,function(v)v$selector),pl$selectors))
check(identical(z$snapshot_id,fn('sl_w1e4_hash')(z$identity)))
hex<-fn('sl_a4_unhex')
for(s in scs) {
    rr<-Filter(function(r)identical(r$unit$scenario,s$id),receipts)
    mu<-as.double(s$design[['μ']]$literal);n<-s$draw$count
    x<-lapply(rr,function(r)vapply(r$sample$payload$items,function(a)hex(a$bits),numeric(1)))
    mm<-vapply(x,mean,numeric(1));ss<-vapply(x,sd,numeric(1))
    member<-function(c0)as.integer(mm-c0*ss/sqrt(n)<=mu & mu<=mm+c0*ss/sqrt(n))
    av<-member(qt(.975,n-1));bv<-member(qnorm(.975))
    a<-z$rows[[s$id]];p0<-z$performance$results[[s$id]]
    check(identical(names(a),names(p0)))
    check(identical(names(a),c('R','C₁','C₂','Δ','U')))
    expected<-c(sqrt(mean((mm-mu)^2)),mean(av),mean(bv),mean(av-bv))
    for(i in seq_along(expected)) {
        q<-a[[i]];check(q$status=='Available'&&q$declared==2L&&q$registered==2L&&q$available==2L&&q$denominator==2L)
        check(abs(q$value-expected[i])<=5e-12*max(1,abs(expected[i])))
        check(identical(q$key,p0[[i]]$contract$key)&&identical(q$target,p0[[i]]$contract$identity))
    }
    check(a$U$status=='UncertaintyPending'&&is.null(a$U$value)&&is.null(a$U$denominator)&&is.null(a$U$available))
    check(identical(a$U$dependencies,list(a[['Δ']]$key)))
    check(identical(vapply(p0[['Δ']]$contributions,function(r)r$value,integer(1)),av-bv))
}
check(identical(z,make(rev(receipts),rev(roster))))
# Missing receipt: seal incomplete evidence, do not alter unaffected scenario.
missing<-make(receipts[-1L]);sid<-pl$selectors[[1L]]$scenario
check(missing$status=='PointPerformanceIncomplete'&&!identical(missing$snapshot_id,z$snapshot_id))
check(missing$identity$receipt_versions[[1L]]$status=='MissingReceipt'&&is.null(missing$identity$receipt_versions[[1L]]$sha256))
for(n in c('R','C₁','C₂','Δ')) {
    a<-missing$rows[[sid]][[n]];check(a$status=='Withheld'&&is.null(a$value)&&is.null(a$denominator)&&a$declared==2L&&a$available==1L)
}
other<-setdiff(names(z$rows),sid);check(identical(missing$rows[other],z$rows[other]))
check(is.null(missing$performance$results[[sid]][['Δ']]$joint_counts))
# Original full study, separately registered one-unit subset: never complete.
small<-list(roster[[1L]]);sp<-planfun(source,profile,'wave1','r1',metadata,small)
r<-core(sp,source,profile,'wave1','r1',metadata,small[[1L]])
f<-function(rr)snap(sp,source,profile,'wave1','r1',metadata,small,rr)
s0<-f(list(r));check(s0$status=='PointPerformanceIncomplete')
check(s0$rows[[sid]]$R$declared==2000L&&s0$rows[[sid]]$R$registered==1L&&is.null(s0$rows[[sid]]$R$denominator))
check(isTRUE(audit(s0,sp,source,profile,'wave1','r1',metadata,small,list(r))))
checkerr(f(list(r,r)));q<-r;q$rows$Student$C$membership<-1L-q$rows$Student$C$membership;checkerr(f(list(q)))
checkerr(f(list(receipts[[1L]])))
verify0<-function(x)audit(x,sp,source,profile,'wave1','r1',metadata,small,list(r))
q<-s0;q$snapshot_id<-paste0('0',substring(q$snapshot_id,2));if(identical(q$snapshot_id,s0$snapshot_id))q$snapshot_id<-'bad';checkerr(verify0(q))
q<-s0;q$rows[[sid]]$R$value<-0;checkerr(verify0(q))
q<-s0;q$identity$receipt_versions[[1L]]$sha256<-'forged';checkerr(verify0(q))
q<-s0;q$performance$results[[sid]][['Δ']]$contributions[[1L]]$value<-42L;checkerr(verify0(q))
q<-s0;q$rows[[sid]]$U$status<-'Available';q$rows[[sid]]$U$value<-0;checkerr(verify0(q))
# Complete one-unit scenario with source-defined method failure.
single<-sub('replicates = 2000','replicates = 1',text,fixed=TRUE)
failed<-sub('s = sd(X)','s = sd(1)',single,fixed=TRUE)
fs<-charToRaw(enc2utf8(failed));fm<-metadata;fm$source_sha256<-digest::digest(fs,algo='sha256',serialize=FALSE)
fp<-planfun(fs,profile,'wave1','r1',fm,small);fr<-core(fp,fs,profile,'wave1','r1',fm,small[[1L]])
a<-snap(fp,fs,profile,'wave1','r1',fm,small,list(fr))$rows[[sid]]
check(a[['C₁']]$status=='Withheld'&&a[['C₂']]$status=='Available'&&a[['Δ']]$status=='Withheld')
check(identical(before,seed()))
cat('W1E4 SCOPED NATIVE INTEGRATED PERFORMANCE PASS;',k,'assertions; 12 registered reduced-study units; no MCSE or full study execution\n')
