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
a <- setup(base,2L,2L); cat('W1F1 FIXTURE complete two-unit scenario\n');flush.console()
z <- make(a); u <- z$groups[[a$sid]]$U; sn <- z$snapshot
e <- sn$performance$results[[a$sid]]
check(identical(z$schema,'SimLang-W1F1-uncertainty-contracts-v0.1')&&identical(z$procedure,k0))
check(!z$numerical_mcse_realized&&!z$dispatch_authorized&&!z$uncertainty_authorized)
check(identical(z$replication$policy,'fixed')&&identical(z$replication$scope,'per_scenario'))
check(identical(u$applicability,'ApplicableUnderRegisteredModelAssumption'))
check(identical(u$status,'ReadyForMoments')&&u$moments_ready&&!u$uncertainty_admitted&&is.null(u$mcse))
check(identical(u$denominator,2L)&&u$paired_available==2L&&u$registered==2L&&u$declared==2L)
check(identical(u$evaluation,e$U$contract$key)&&identical(u$point_evaluation,e[['Δ']]$contract$key))
check(identical(u$ordered_operands,list(e[['C₁']]$contract$key,e[['C₂']]$contract$key)))
check(identical(u$ports,e[['Δ']]$contract$ports)&&identical(u$roles,e[['Δ']]$contract$roles)&&identical(u$target,e[['Δ']]$contract$identity))
check(identical(u$cohort,e[['Δ']]$contract$cohort)&&identical(u$snapshot_id,sn$snapshot_id))
check(identical(u$contribution_sha256,fn('sl_w1e4_hash')(e[['Δ']]$contributions)))
av <- vapply(a$receipts,function(r)r$rows$Student$C$membership,integer(1))
bv <- vapply(a$receipts,function(r)r$rows$NormalApprox$C$membership,integer(1))
check(identical(u$point,mean(av-bv)))
check(identical(vapply(e[['Δ']]$contributions,function(r)r$value,integer(1)),av-bv))
check(identical(sn$rows[[a$sid]]$U$status,'UncertaintyPending')&&is.null(sn$rows[[a$sid]]$U$value))
check(identical(z,make(a,rev(a$receipts),rev(a$selectors))))
check(isTRUE(verify(z,a)))
cat('W1F1 FIXTURE missing paired evidence and mutation controls\n');flush.console()
missing <- make(a,a$receipts[-1L]);m <- missing$groups[[a$sid]]$U
check(identical(m$applicability,u$applicability)&&identical(m$status,'Withheld')&&!m$moments_ready)
check(m$paired_available==1L&&is.null(m$mcse)&&is.null(m$denominator)&&is.null(m$point))
check(!identical(m$snapshot_id,u$snapshot_id))
q <- z;q$groups[[a$sid]]$U$mcse<-0;checkerr(verify(q,a))
q <- z;q$groups[[a$sid]]$U$ordered_operands<-rev(u$ordered_operands);checkerr(verify(q,a))
q <- a$receipts;q[[1L]]$rows$Student$C$membership<-1L-q[[1L]]$rows$Student$C$membership;checkerr(make(a,q))
checkerr(make(a,c(a$receipts,a$receipts[1L])))
checkerr(make(a,procedure='unregistered'))
cat('W1F1 FIXTURE insufficient and partial populations\n');flush.console()
b <- setup(base,1L,1L); v <- make(b)$groups[[b$sid]]$U
check(identical(v$point_status,'Available')&&identical(v$status,'InsufficientReplications'))
check(!v$moments_ready&&is.null(v$denominator)&&is.null(v$mcse)&&v$paired_available==1L)
c <- setup(base,3L,1L); v <- make(c)$groups[[c$sid]]$U
check(identical(v$status,'Withheld')&&identical(v$reason,'incomplete_declared_roster'))
check(v$declared==3L&&v$registered==1L&&is.null(v$denominator)&&is.null(v$mcse))
# Reverse the contrast and rename its MCSE evaluation. Identity is source-derived.
reversed <- sub('paired_difference(C₁, C₂)','paired_difference(C₂, C₁)',base,fixed=TRUE)
reversed <- sub('U = mcse(Δ)','Precision = mcse(Δ)',reversed,fixed=TRUE)
d <- setup(reversed,2L,2L);zz <- make(d);v <- zz$groups[[d$sid]]$Precision
ee <- zz$snapshot$performance$results[[d$sid]]
check(identical(names(zz$groups[[d$sid]]),'Precision')&&identical(v$ordered_operands,list(ee[['C₂']]$contract$key,ee[['C₁']]$contract$key)))
check(identical(v$point,-u$point)&&v$moments_ready&&is.null(v$mcse))
# Statically valid source-defined method failure does not convert failure to zero.
failed <- sub('s = sd(X)','s = sd(1)',base,fixed=TRUE)
f <- setup(failed,2L,2L);v <- make(f)$groups[[f$sid]]$U
check(identical(v$status,'Withheld')&&v$paired_available==0L&&is.null(v$mcse)&&!v$moments_ready)
check(identical(before,seed()))
cat('W1F1 SCOPED NATIVE UNCERTAINTY CONTRACT PASS;',k,'assertions; no moments, MCSE or full study execution\n')
