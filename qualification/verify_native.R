args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind();hash<-fn('sl_w5d1_hash');decode<-fn('sl_a4_unhex')
run_script<-function(s){
    cat('W5E REPLAY INHERITED SUITE:',s,'\n');flush.console()
    status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,s)),shQuote(root),shQuote(lib)))
    check(identical(status,0L))
}
# Rerun selected high-value regressions on this exact installed build.
for(s in c('w5a-verify_native.R','w5b1-verify_native.R','w5c2-verify_native.R'))run_script(s)
src<-lapply(c('ExtensionBase','ExtensionNext'),function(n)sl_read(file.path(root,'wave5',paste0(n,'.study.siml'))))
compile<-function(a,b,ns='wave5-integrated')fn('sl_w5b2_plan')(a,b,profile,ns,'r1','r2')
cat('W5E ORIGINAL COMPLETE PROSPECTIVE ROSTER\n');flush.console()
p<-compile(src[[1]],src[[2]]);h<-p$identity
check(h$origin_units==4000L&&h$destination_units==9000L&&h$allocated_units==9000L)
check(identical(unname(lapply(h$rows,function(r)r$slots)),list(c(0:1999,4000:4999),c(2000:3999,5000:5999),6000:8999)))
check(sum(vapply(h$rows,function(r)r$overlap,integer(1)))==4000L)
check(h$destination_units-sum(vapply(h$rows,function(r)r$overlap,integer(1)))==5000L&&2L*h$destination_units-4000L==14000L)
check(!p$reuse_authorized&&!p$dispatch_authorized&&!p$scientific_admission&&!p$state_realized)
reduce<-function(s,a,b){t<-rawToChar(s);Encoding(t)<-'UTF-8';stopifnot(grepl(a,t,fixed=TRUE));charToRaw(enc2utf8(sub(a,b,t,fixed=TRUE)))}
a<-reduce(src[[1]],'replicates = 2000','replicates = 1')
b<-reduce(src[[2]],'replicates = 3000','replicates = 2')
p<-compile(a,b);h<-p$identity
check(h$origin_units==2L&&h$destination_units==6L&&h$allocated_units==6L)
check(identical(unname(lapply(h$rows,function(r)r$slots)),list(c(0L,2L),c(1L,3L),4:5)))
path<-tempfile();out<-tempfile();bad<-tempfile()
cat('W5E TWO ORIGIN UNITS AND COMPLETE REDUCED DESTINATION ACROSS PROCESSES\n');flush.console()
anchor<-fn('sl_w5d2_publish')(path,a,b,profile,'wave5-integrated','r1','r2',1:0)
check(identical(anchor$sha256,digest::digest(file=path,algo='sha256',serialize=FALSE)))
check(identical(unname(anchor$production_counts),c(2L,2L,0L,0L,0L,0L,0L)))
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w5e-resume-child.R')),shQuote(root),shQuote(lib),shQuote(path),anchor$sha256,shQuote(out)))
check(identical(status,0L)&&file.exists(out))
z<-readRDS(out);e<-z$execution
check(!z$origin_replayed&&!z$scientific_admission&&!z$dispatch_authorized)
check(identical(e$identity$destination_slots,0:5)&&identical(e$identity$origin_slots,0:1))
check(identical(unname(e$identity$counts),c(0L,0L,4L,10L,2L,2L,0L)))
check(identical(z$producer_counts,anchor$production_counts)&&identical(e$identity$origin_sha256,anchor$origin_sha256))
check(identical(e$identity$origin_sha256,hash(e$origin))&&identical(e$identity$destination_sha256,hash(e$destination))&&identical(e$execution_id,hash(e$identity)))
check(!e$scientific_admission&&!e$aggregation_authorized&&!e$dispatch_authorized)
# Independent native R stream oracle. No generated SimLang observations used.
reference<-local({
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(before)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',before,.GlobalEnv)})
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    ans<-list()
    for(i in 0:5){
        n<-c(20L,50L,20L,50L,100L,100L)[i+1L]
        assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
        x<-2*sqrt(-2*log(u[seq.int(1L,2L*n,2L)]))*cos(2*pi*u[seq.int(2L,2L*n,2L)])
        m<-mean(x);se<-sd(x)/sqrt(n)
        ans[[i+1L]]<-list(x=x,m=m,Student=m+c(-1,1)*qt(.975,n-1L)*se,NormalApprox=m+c(-1,1)*qnorm(.975)*se)
        if(i<5L)state<-parallel::nextRNGStream(state)
    }
    ans
})
expected_slots<-c(0L,2L,1L,3L,4L,5L)
metrics<-matrix(NA_real_,nrow=6L,ncol=3L);ref_metrics<-metrics
cat('W5E INDEPENDENT SIX-UNIT OBSERVATION AND TWELVE-METHOD ORACLE\n');flush.console()
for(i in 1:6){
    r<-e$destination[[i]];rec<-r$task$identity$allocation_record;ref<-reference[[expected_slots[[i]]+1L]]
    check(identical(rec$slot,expected_slots[[i]])&&r$status=='CompletePreview')
    check(identical(r$unit$scenario,names(h$rows)[[(i-1L)%/%2L+1L]])&&identical(r$unit$replicate,as.integer((i-1L)%%2L+1L)))
    reused<-i %in% c(1L,3L)
    check(identical(r$data_status,if(reused)'ReusedOrigin'else'NewObservation'))
    check(identical(r$methods$Student$status,if(reused)'ReusedMethod'else'NewMethod')&&r$methods$NormalApprox$status=='NewMethod')
    check(identical(is.null(r$methods$Student$local_candidate),reused))
    if(reused){
        old<-e$origin[[as.character(rec$slot)]]
        check(identical(old$observation,r$observation)&&identical(old$projections$Student,r$methods$Student$projection))
        check(!identical(lapply(old$candidate$methods$Student$outputs,function(q)q$role),r$methods$Student$roles))
    }
    x<-vapply(r$observation$sample$payload$items,function(y)decode(y$bits),numeric(1))
    check(length(x)==length(ref$x)&&max(abs(x-ref$x))<1e-12)
    for(m in names(r$methods)){
        q<-unname(r$methods[[m]]$projection)
        check(all(vapply(q,function(v)v$status=='Available',logical(1))))
        est<-decode(q[[1L]]$value$bits);ends<-c(decode(q[[2L]]$value$lower_bits),decode(q[[2L]]$value$upper_bits))
        check(abs(est-ref$m)<1e-12&&max(abs(ends-ref[[m]]))<1e-12)
        j<-if(m=='Student')2L else 3L
        metrics[i,j]<-fn('sl_w1d3_membership')(q[[2L]]$value$lower_bits,q[[2L]]$value$upper_bits,fn('sl_a4_hex')(0.0))
        ref_metrics[i,j]<-as.integer(ref[[m]][1L]<=0&&0<=ref[[m]][2L])
        if(m=='Student'){metrics[i,1L]<-est^2;ref_metrics[i,1L]<-ref$m^2}
    }
}
# Test-only descriptive reductions, not a public report or inferential admission.
for(i in 1:3){
    ix<-2L*i-c(1L,0L)
    check(all(is.finite(metrics[ix,]))&&length(ix)==2L)
    check(abs(sqrt(mean(metrics[ix,1L]))-sqrt(mean(ref_metrics[ix,1L])))<1e-12)
    check(identical(colMeans(metrics[ix,2:3,drop=FALSE]),colMeans(ref_metrics[ix,2:3,drop=FALSE])))
}
cat('W5E ORIGIN AUDIT AND CHECKPOINT CORRUPTION REFUSAL\n');flush.console()
check(fn('sl_w5d2_audit')(path,anchor$sha256,a,b,profile,'wave5-integrated','r1','r2'))
ctx<-fn('sl_w5d2_context')(a,b,profile,'wave5-integrated','r1','r2')
bytes<-readBin(path,'raw',n=file.info(path)$size);bytes[length(bytes)]<-as.raw(bitwXor(as.integer(tail(bytes,1L)),1L));writeBin(bytes,bad)
err(fn('sl_w5d2_restore_local')(bad,anchor$sha256,ctx))
check(identical(before,seed())&&identical(kind,RNGkind()))
unlink(c(path,out,bad))
cat(sprintf('W5E SCOPED NATIVE INTEGRATED QUALIFICATION PASS; %d focused assertions; inherited W5A 60, W5B1 74, W5C2 33 assertions rerun; complete six-unit reduced destination, two retained data and methods, four new data and ten new methods, twelve independent numerical method references, three test-only cohort reductions; 9000 original prospective units; no full campaign, scientific admission, native execute/report dispatch, parallel or cross-build reuse\n',k))
