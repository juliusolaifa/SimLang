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
check(length(plan$tasks)==12L);check(length(plan$registry$records)==12L)
check(identical(plan,planfun(source,profile,'wave1','r1',metadata,rev(roster))))
checkerr(planfun(source,profile,'wave1','r1',metadata,c(roster,list(roster[[1L]]))))
checkerr(planfun(source,profile,'wave1','r1',metadata,list(sel(scs[[1L]]$id,2001L))))
run<-function(s,pl=plan)exec(pl,source,profile,'wave1','r1',metadata,roster,s)
valid<-function(r,s,pl=plan)verify(r,pl,source,profile,'wave1','r1',metadata,roster,s)
# Independent R RNG stream reference; isolate host state in a local scope.
ref<-(function(){
    kind<-RNGkind(); old<-seed(); had<-exists('.Random.seed',.GlobalEnv,inherits=FALSE)
    on.exit({do.call(RNGkind,as.list(kind));if(had)assign('.Random.seed',old,.GlobalEnv)else if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)})
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L); stream<-get('.Random.seed',.GlobalEnv)
    lapply(plan$tasks,function(t){
        assign('.Random.seed',stream,.GlobalEnv)
        stream<<-parallel::nextRNGStream(stream)
        sc<-scs[[match(t$selector$scenario,vapply(scs,function(s)s$id,character(1)))]]
        n<-sc$draw$count; u<-runif(2L*n); j<-seq.int(1L,2L*n,by=2L)
        # Independent base R Normal transform and statistical references.
        mu<-as.double(sc$design[['μ']]$literal); sigma<-as.double(sc$design[['σ']]$literal)
        x<-mu+sigma*sqrt(-2*log(u[j]))*cos(2*pi*u[j+1L])
        list(x=x,mu=mu,n=n)
    })
})()
check(identical(before,seed()))
hex<-fn('sl_a4_unhex'); close<-function(x,y)all(abs(x-y)<=5e-11*pmax(1,abs(y)))
receipts<-vector('list',length(roster))
for(i in seq_along(roster)){
    cat('REGISTERED UNIT:',i,'of',length(roster),'\n')
    r<-run(roster[[i]]);receipts[[i]]<-r; f<-ref[[i]]
    check(r$status=='RegisteredAdmitted'&&!r$aggregation_authorized&&!r$dispatch_authorized)
    check(r$sample$evidence=='binary64_transform_unbounded');check(r$sample$primitive_steps==2L*f$n)
    x<-vapply(r$sample$payload$items,function(a)hex(a$bits),numeric(1));check(close(x,f$x))
    check(identical(r$methods$observation$bits,r$fixture$observation$bits))
    for(m in c('Student','NormalApprox')){
        rr<-r$rows[[m]]; o<-r$methods$methods[[m]]$outputs
        check(length(rr)==2L&&all(vapply(rr,function(a)a$status=='RegisteredAdmitted'&&!a$ideal_law_exactness,logical(1))))
        est<-o[[which(vapply(o,function(a)a$role$role=='Estimate',logical(1)))]]
        check(close(hex(est$result$outcome$payload$items[[1L]]$bits),mean(f$x)))
        c0<-if(m=='Student')qt(.975,f$n-1)else qnorm(.975)
        ci<-mean(f$x)+c(-1,1)*c0*sd(f$x)/sqrt(f$n)
        z<-o$C$result$outcome$payload
        check(close(c(hex(z$lower_bits),hex(z$upper_bits)),ci))
        check(rr$C$membership==as.integer(ci[1]<=f$mu&&f$mu<=ci[2]))
        check(identical(rr$C$unit,r$unit))
    }
}
check(isTRUE(valid(receipts[[1L]],roster[[1L]])))
check(identical(receipts[[12L]],run(roster[[12L]])))
check(identical(receipts[[1L]],run(roster[[1L]])))
checkerr(valid(receipts[[1L]],roster[[2L]]))
q<-receipts[[1L]];q$sample$payload$items[[1L]]$bits<-fn('sl_a4_hex')(0);checkerr(valid(q,roster[[1L]]))
q<-receipts[[1L]];q$rows$Student$C$membership<-1L-q$rows$Student$C$membership;checkerr(valid(q,roster[[1L]]))
q<-plan;q$registry$records[[1L]]$slot<-1L;checkerr(run(roster[[1L]],q))
checkerr(run(sel(scs[[1L]]$id,3L)))
# A failed method must not be counted as noncoverage or invalidate its peer.
text<-rawToChar(source);Encoding(text)<-'UTF-8'
src<-charToRaw(enc2utf8(sub('s = sd(X)','s = sd(1)',text,fixed=TRUE)))
md<-metadata;md$source_sha256<-digest::digest(src,algo='sha256',serialize=FALSE)
small<-list(roster[[1L]])
failplan<-planfun(src,profile,'wave1','r1',md,small)
failreceipt<-exec(failplan,src,profile,'wave1','r1',md,small,small[[1L]])
check(failreceipt$status=='PartiallyWithheld')
check(failreceipt$rows$Student$C$status=='Blocked'&&is.null(failreceipt$rows$Student$C$membership))
check(failreceipt$rows$NormalApprox$C$status=='RegisteredAdmitted')
checkerr(exec(plan,src,profile,'wave1','r1',md,roster,roster[[1L]]))
check(identical(before,seed()))
cat('W1D4 SCOPED NATIVE REGISTERED PROCEDURE PASS;',k,'assertions; 12 registered units; no aggregation or full study execution\n')
