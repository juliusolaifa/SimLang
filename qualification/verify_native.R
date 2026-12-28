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
plan<-planfun(source,profile,'wave1','r1',metadata,roster)
build<-function(pl=plan,rr=roster,src=source,md=metadata)fn('sl_w1e1_contracts')(pl,src,profile,'wave1','r1',md,rr)
validate<-function(z)fn('sl_w1e1_check')(z,plan,source,profile,'wave1','r1',metadata,roster)
# Separately declared reduced study; do not treat the original partial roster as complete.
text<-rawToChar(source);Encoding(text)<-'UTF-8'
src<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',text,fixed=TRUE)))
md<-metadata;md$source_sha256<-digest::digest(src,algo='sha256',serialize=FALSE)
pl<-planfun(src,profile,'wave1','r1',md,roster)
core<-fn('sl_w1d4_core'); reduce<-fn('sl_w1e2_reduce'); validate2<-fn('sl_w1e2_check')
run<-function(s)core(pl,src,profile,'wave1','r1',md,s)
receipts<-lapply(pl$selectors,run)
calc<-function(rr=receipts)reduce(pl,src,profile,'wave1','r1',md,roster,rr)
z<-calc();check(length(z$results)==6L);check(!z$uncertainty_authorized&&!z$dispatch_authorized)
# Independently reduce base-R estimates and interval membership from the represented observations.
hex<-fn('sl_a4_unhex')
for(s in scs){
    rr<-Filter(function(r)identical(r$unit$scenario,s$id),receipts)
    mu<-as.double(s$design[['μ']]$literal); n<-s$draw$count
    x<-lapply(rr,function(r)vapply(r$sample$payload$items,function(a)hex(a$bits),numeric(1)))
    mm<-vapply(x,mean,numeric(1)); ss<-vapply(x,sd,numeric(1))
    member<-function(c0)as.integer(mm-c0*ss/sqrt(n)<=mu & mu<=mm+c0*ss/sqrt(n))
    a<-z$results[[s$id]]
    check(abs(a$R$value-sqrt(mean((mm-mu)^2)))<=5e-11*max(1,abs(mu),abs(mm)))
    check(a[['C₁']]$value==mean(member(qt(.975,n-1))))
    check(a[['C₂']]$value==mean(member(qnorm(.975))))
    for(k0 in c('R','C₁','C₂')){
        check(a[[k0]]$status=='Available'&&a[[k0]]$denominator==2L&&a[[k0]]$available==2L)
        check(length(a[[k0]]$contributions)==2L)
    }
    check(a[['Δ']]$status=='PairingPending'&&a$U$status=='UncertaintyPending')
}
check(identical(z,calc(rev(receipts))))
# Cheap negative and partial controls use one registered unit, not the full roster.
small<-list(roster[[1L]])
sp<-planfun(source,profile,'wave1','r1',metadata,small)
r<-core(sp,source,profile,'wave1','r1',metadata,small[[1L]])
f<-function(rr)reduce(sp,source,profile,'wave1','r1',metadata,small,rr)
a<-f(list(r));check(all(vapply(a$results,function(b)b$R$status=='Withheld'&&is.null(b$R$denominator),logical(1))))
checkerr(f(list(r,r)))
q<-r;q$rows$Student$C$membership<-1L-q$rows$Student$C$membership;checkerr(f(list(q)))
checkerr(f(list(receipts[[1L]])))
check(isTRUE(validate2(a,sp,source,profile,'wave1','r1',metadata,small,list(r))))
q<-a;q$results[[1L]]$R$denominator<-1L;checkerr(validate2(q,sp,source,profile,'wave1','r1',metadata,small,list(r)))
# Complete one-unit scenario with a failed method and a successful peer.
single<-sub('replicates = 2000','replicates = 1',text,fixed=TRUE)
single<-sub('s = sd(X)','s = sd(1)',single,fixed=TRUE)
fs<-charToRaw(enc2utf8(single)); fm<-metadata;fm$source_sha256<-digest::digest(fs,algo='sha256',serialize=FALSE)
fp<-planfun(fs,profile,'wave1','r1',fm,small);fr<-core(fp,fs,profile,'wave1','r1',fm,small[[1L]])
b<-reduce(fp,fs,profile,'wave1','r1',fm,small,list(fr))$results[[small[[1L]]$scenario]]
check(b[['C₁']]$status=='Withheld'&&is.null(b[['C₁']]$value))
check(b[['C₂']]$status=='Available'&&b[['C₂']]$denominator==1L)
b<-reduce(fp,fs,profile,'wave1','r1',fm,small,list())$results[[small[[1L]]$scenario]]
check(b[['C₂']]$status=='Withheld'&&is.null(b[['C₂']]$denominator))
check(identical(before,seed()))
cat('W1E2 SCOPED NATIVE RMSE COVERAGE PASS;',k,'assertions; 12 registered reduced-study units; no paired aggregation or full study execution\n')
