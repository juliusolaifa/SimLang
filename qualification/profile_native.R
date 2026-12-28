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
# Source-independent timing is not claimed: compare the frozen pre-refactor code
# and candidate on the same runner and exact same represented receipts.
ref <- new.env(parent=asNamespace('SimLang'))
for(n in c('w1d-methods.R','w1d-admission.R','w1d-registered.R')) {
    f <- file.path(root,'ci1-reference',n)
    stopifnot(file.exists(f))
    sys.source(f,envir=ref)
}
timed <- function(label,expr) {
    cat('BENCH START',label,'\n'); flush.console()
    t <- system.time(value <- force(expr))
    cat('BENCH END',label,'elapsed_seconds',unname(t[['elapsed']]),'\n'); flush.console()
    list(value=value,elapsed=unname(t[['elapsed']]))
}
pl <- planfun(src,profile,'wave1','r1',md,roster)
core <- fn('sl_w1d4_core'); ctx <- fn('sl_w1d1_contracts')(src,profile,'wave1','r1',md)
fast <- fn('sl_w1d4_core_validated')
check(identical(pl,ref$sl_w1d4_plan(src,profile,'wave1','r1',md,roster)))
sizes <- vapply(pl$selectors,function(s)pl$laws[[s$scenario]]$count,integer(1))
a <- b <- numeric()
for(i in match(sort(unique(sizes)),sizes)) {
    s <- pl$selectors[[i]]; n <- sizes[[i]]
    old <- timed(paste0('original-n',n),ref$sl_w1d4_core(pl,src,profile,'wave1','r1',md,s))
    new <- timed(paste0('candidate-n',n),core(pl,src,profile,'wave1','r1',md,s))
    batch <- timed(paste0('context-n',n),fast(pl,ctx,src,profile,s))
    check(identical(old$value,new$value));check(identical(old$value,batch$value))
    check(identical(new$value$status,'RegisteredAdmitted'))
    a <- c(a,old$elapsed);b <- c(b,new$elapsed)
}
# Preserve the external receipt boundary and fixture admission replay.
s <- pl$selectors[[1L]]; r <- fast(pl,ctx,src,profile,s)
check(isTRUE(fn('sl_w1d4_check')(r,pl,src,profile,'wave1','r1',md,roster,s)))
q <- r;q$rows$Student$C$membership <- 1L-q$rows$Student$C$membership
checkerr(fn('sl_w1d4_check')(q,pl,src,profile,'wave1','r1',md,roster,s))
x <- vapply(r$sample$payload$items,function(a)fn('sl_a4_unhex')(a$bits),numeric(1),USE.NAMES=FALSE)
q <- r$methods;q$observation$bits[[1L]] <- 'forged'
checkerr(fn('sl_w1d3_admit')(q,src,profile,'wave1','r1',md,s$scenario,s$replicate,x))
# Source-defined method failure, with no caller-supplied admission shortcut.
failed <- sub('s = sd(X)','s = sd(1)',sub('replicates = 2000','replicates = 1',text,fixed=TRUE),fixed=TRUE)
fs <- charToRaw(enc2utf8(failed));fm <- metadata;fm$source_sha256 <- digest::digest(fs,algo='sha256',serialize=FALSE)
fp <- planfun(fs,profile,'wave1','r1',fm,list(s))
old <- ref$sl_w1d4_core(fp,fs,profile,'wave1','r1',fm,s)
new <- core(fp,fs,profile,'wave1','r1',fm,s)
check(identical(old,new));check(new$status=='PartiallyWithheld')
check(identical(before,seed()))
cat('BENCH TOTAL original_seconds',sum(a),'candidate_seconds',sum(b),'speedup',sum(a)/sum(b),'\n')
# A modest pilot budget gate, not a statistical performance guarantee.
check(sum(b)<0.8*sum(a))
cat('CI1 REPLAY EQUIVALENCE AND TIMING PASS;',k,'assertions; no full qualification claimed\n')
