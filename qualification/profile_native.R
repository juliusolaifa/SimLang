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
# Diagnostic only: same registered W1E4 plan, two sampled core replays.
# No scientific qualification or assertion count is claimed.
timed <- function(label, expr) {
    cat("PROFILE START", label, format(Sys.time(), tz="UTC"), "\n"); flush.console()
    file <- paste0("profile-",label,".out")
    Rprof(file, interval=0.02)
    t <- system.time(value <- tryCatch(force(expr), finally=Rprof(NULL)))
    cat("PROFILE END",label,"elapsed_seconds",unname(t[["elapsed"]]),"cpu_seconds",unname(t[["user.self"]]+t[["sys.self"]]),"\n")
    p <- summaryRprof(file)
    print(head(p$by.total,20L)); print(head(p$by.self,20L))
    flush.console()
    value
}
pl <- timed("plan",planfun(src,profile,'wave1','r1',md,roster))
core <- fn("sl_w1d4_core")
# Same allocation and sample sizes as the qualified suite.
sizes <- vapply(pl$selectors,function(s)pl$laws[[s$scenario]]$count,integer(1))
for(i in unique(c(which.min(sizes),which.max(sizes)))) {
    s <- pl$selectors[[i]]
    r <- timed(paste0("core-n",sizes[[i]]),core(pl,src,profile,'wave1','r1',md,s))
    stopifnot(identical(r$unit$scenario,s$scenario),identical(r$unit$replicate,s$replicate))
    cat("PROFILE RECEIPT",r$status,"n",sizes[[i]],"\n");flush.console()
}
cat("DIAGNOSTIC COMPLETE; no native qualification claimed\n")
