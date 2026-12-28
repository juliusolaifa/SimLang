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
planfun<-fn('sl_w1g1_plan'); execute<-fn('sl_w1g2_execute'); audit<-fn('sl_w1g2_check'); hash<-fn('sl_w1e4_hash')
make<-function(s=source,m=metadata)planfun(s,profile,'wave1','r1',m)
run<-function(z,slots,s=source,m=metadata)execute(z,s,profile,'wave1','r1',m,slots)
verify<-function(r,z,slots,s=source,m=metadata)audit(r,z,s,profile,'wave1','r1',m,slots)
modify<-function(txt){s<-charToRaw(enc2utf8(txt));m<-metadata;m$source_sha256<-digest::digest(s,algo='sha256',serialize=FALSE);list(s=s,m=m)}
close<-function(a,b)isTRUE(all.equal(unname(a),unname(b),tolerance=5e-12,check.attributes=FALSE))
# Archived exact previous implementation; no new algorithm in the reference.
ref<-new.env(parent=asNamespace('SimLang'))
for(file in c('backend.R','sampling.R','w1d-registered.R'))sys.source(file.path(root,'w1g2-reference',file),envir=ref)
cat('W1G2 LEGACY COMPLETE ROSTER EXACT REPLAY\n');flush.console()
a<-modify(sub('replicates = 2000','replicates = 2',sub('[20, 50, 100]','20',text,fixed=TRUE),fixed=TRUE))
z<-make(a$s,a$m);p<-fn('sl_w1d1_contracts')(a$s,profile,'wave1','r1',a$m)
roster<-unlist(lapply(z$identity$scenario_order,function(id)lapply(1:2,function(i)fn('sl_5e_selector')(id,i))),recursive=FALSE,use.names=FALSE)
old<-ref$sl_w1d4_plan(a$s,profile,'wave1','r1',a$m,roster)
t0<-proc.time()[['elapsed']]
r<-run(z,0:3,a$s,a$m);tnew<-proc.time()[['elapsed']]-t0
t0<-proc.time()[['elapsed']]
legacy<-lapply(old$selectors,function(s)ref$sl_w1d4_core_validated(old,p,a$s,profile,s))
told<-proc.time()[['elapsed']]-t0
check(identical(lapply(r,function(x)x$receipt),legacy))
# Current inherited checked route must remain bit-identical to archive too.
current<-lapply(old$selectors,function(s)fn('sl_w1d4_core_validated')(old,p,a$s,profile,s))
check(identical(current,legacy))
for(i in seq_along(r)){
    q<-r[[i]];x<-q$receipt
    check(identical(q$plan_id,z$plan_id)&&identical(q$slot,as.integer(i-1L))&&identical(q$receipt_sha256,hash(x)))
    check(identical(q$selector,old$selectors[[i]])&&x$status=='RegisteredAdmitted'&&!q$aggregation_authorized&&!q$dispatch_authorized&&!q$ideal_law_exactness)
    check(x$sample$start$used==0L&&x$sample$cursor$used==40L&&length(x$sample$numerators)==40L)
    check(identical(x$methods$observation$bits,as.list(vapply(x$sample$payload$items,function(t)t$bits,character(1),USE.NAMES=FALSE))))
}
cat('W1G2 TIMING (one fixture, unlike setup included): new batch',tnew,'seconds; archived local core',told,'seconds\n')
check(identical(r[c(4L,1L)],run(z,c(3L,0L),a$s,a$m)))
check(identical(before,seed()))
cat('W1G2 FULL PLAN HIGH SLOTS AND INDEPENDENT R STREAMS\n');flush.console()
full<-make();slots<-c(11999L,0L,2000L,1999L)
q<-run(full,slots);check(identical(before,seed()))
# R's parallel::nextRNGStream gives independent reference states without
# relying on SimLang jump matrices. Restore the test process RNG on exit.
reference<-function(slots,counts,master){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(master);s<-get('.Random.seed',.GlobalEnv)
    out<-vector('list',length(slots))
    for(i in 0:max(slots)){
        j<-match(i,slots)
        if(!is.na(j)){
            assign('.Random.seed',s,.GlobalEnv)
            u<-runif(2L*counts[j]);out[[j]]<-list(start=s,uniforms=u,end=get('.Random.seed',.GlobalEnv))
        }
        if(i<max(slots))s<-parallel::nextRNGStream(s)
    }
    out
}
counts<-vapply(q,function(x)x$receipt$sample$count,integer(1))
rr<-reference(slots,counts,2026L)
unsigned<-function(x){v<-as.double(x[-1L]);v[is.na(v)]<-2147483648;v[v<0]<-v[v<0]+4294967296;v}
for(i in seq_along(q)){
    x<-q[[i]];s<-x$receipt$sample;y<-rr[[i]]
    check(identical(x$slot,slots[i])&&identical(s$start$record$slot,slots[i]))
    check(identical(s$start$state,unsigned(y$start))&&identical(s$cursor$state,unsigned(y$end)))
    check(close(s$numerators*fn('sl_5b_norm'),y$uniforms))
    block<-full$identity$blocks[[x$selector$scenario]]
    law<-block$law$law$law$outcome$payload
    mu<-fn('sl_c4_items')(law$parameters$mean)[[1L]]
    var<-fn('sl_c4_items')(law$parameters$variance)[[1L]]
    u<-y$uniforms;obs<-mu+sqrt(var)*sqrt(-2*log(u[seq(1,length(u),2)]))*cos(2*pi*u[seq(2,length(u),2)])
    # Numerical tolerance for independently grouped base R transform.
    actual<-vapply(s$payload$items,function(t)fn('sl_a4_unhex')(t$bits),numeric(1))
    check(close(actual,obs))
    m<-mean(obs);sd0<-sd(obs);n<-length(obs)
    av<-as.integer(m-qt(.975,n-1)*sd0/sqrt(n)<=mu&&mu<=m+qt(.975,n-1)*sd0/sqrt(n))
    bv<-as.integer(m-qnorm(.975)*sd0/sqrt(n)<=mu&&mu<=m+qnorm(.975)*sd0/sqrt(n))
    check(identical(x$receipt$rows$Student$C$membership,av)&&identical(x$receipt$rows$NormalApprox$C$membership,bv))
    check(x$receipt$status=='RegisteredAdmitted'&&s$primitive_steps==2L*n)
}
check(identical(before,seed()))
cat('W1G2 REPLAY AND NEGATIVE CONTROLS\n');flush.console()
check(isTRUE(verify(r[1L],z,0L,a$s,a$m)))
bad<-r[1L];bad[[1L]]$receipt$sample$numerators[1L]<-0;bad[[1L]]$receipt_sha256<-hash(bad[[1L]]$receipt)
checkerr(verify(bad,z,0L,a$s,a$m))
bad<-r[1L];bad[[1L]]$plan_id<-'forged';checkerr(verify(bad,z,0L,a$s,a$m))
bad<-z;bad$identity$config$seed<-2027L;bad$plan_id<-hash(bad$identity);checkerr(run(bad,0L,a$s,a$m))
checkerr(run(z,c(1L,1L),a$s,a$m));checkerr(run(z,4L,a$s,a$m));checkerr(run(z,0,a$s,a$m))
check(identical(before,seed()))
cat('W1G2 SCOPED NATIVE TASK REALIZATION PASS;',k,'assertions; four exact legacy receipts, four original-plan stream references; no full study execution\n')
