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
make<-function(s,m)fn('sl_w1g1_plan')(s,profile,'wave1','r1',m)
modify<-function(txt,levels=c('0.95','0.95')){
    s<-charToRaw(enc2utf8(txt));m<-metadata;m$source_sha256<-digest::digest(s,algo='sha256',serialize=FALSE)
    for(i in seq_along(m$entries))m$entries[[i]]$level<-levels[i]
    list(s=s,m=m)
}
hash<-fn('sl_w1e4_hash')
close<-function(a,b)isTRUE(all.equal(unname(a),unname(b),tolerance=5e-12,check.attributes=FALSE))
errcode<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,'simlang_w1b_error')&&identical(e$code,code))}
cat('W1G4 SCALED JOINT MOMENT REFERENCES (SYNTHETIC NUMERICAL INPUTS)\n');flush.console()
joint<-fn('sl_w1g4_joint');cases<-0L
for(B in c(1L,2L,3L,24L,25L,100L,2000L,12000L)) {
    for(v in list(c(B,0,0,0),c(0,B,0,0),c(0,0,B,0),c(0,0,0,B),
                  c(B-1L,0,1L,0),c(0,B%/%2L,B-B%/%2L,0),
                  c(B%/%2L,0,0,B-B%/%2L),c(B%/%4L,B%/%4L,B%/%4L,B-3L*(B%/%4L)))) {
        A<-rep(c(0,0,1,1),v);C<-rep(c(0,1,0,1),v);D<-A-C;q<-joint(A,C)
        check(close(q$difference,mean(D))&&close(q$mean,c(mean(A),mean(C)))&&q$n==B)
        check(identical(unname(unlist(q$joint_counts)),as.integer(v))&&!q$population_zero_variance_established)
        if(B>1L) {
            check(close(q$sample_covariance,cov(cbind(A,C)))&&close(q$mcse,sd(D)/sqrt(B)))
            check(identical(q$observed_zero_variation,length(unique(D))==1L)&&q$variance_numerator>=0&&q$variance_denominator<2^53)
            check(identical(q$mcse,joint(C,A)$mcse))
        } else check(is.null(q$mcse)&&is.null(q$sample_covariance))
        cases<-cases+1L
    }
}
checkerr(joint(c(0,NA),c(0,1)));checkerr(joint(c(0,2),c(0,1)))
checkerr(joint(numeric(),numeric()));checkerr(joint(0,1:2));checkerr(joint(rep(0,12001),rep(0,12001)))
cat('W1G4 SCALED REFERENCES PASS;',cases,'tables through 12000 units; no stochastic execution in this block\n')
cat('W1G4 INTEGRATED TWO-SCENARIO DECLARED REDUCED STUDY\n');flush.console()
# Different interval levels are predeclared, to exercise nonzero paired MCSE.
txt<-sub('[20, 50, 100]','20',text,fixed=TRUE)
txt<-sub('StudentT(n - 1), 0.975','StudentT(n - 1), 0.75',txt,fixed=TRUE)
txt<-sub('Normal(0, 1), 0.975','Normal(0, 1), 0.51',txt,fixed=TRUE)
txt<-sub('U = mcse(Δ)',paste('U = mcse(Δ)','Alias = mcse(Δ)','Reverse = paired_difference(C₂, C₁)','V = mcse(Reverse)','Self = paired_difference(C₁, C₁)','W = mcse(Self)',sep='\n        '),txt,fixed=TRUE)
a<-modify(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE),c('0.5','0.02'))
z<-make(a$s,a$m);path<-tempfile('simlang-w1g4-')
start<-function(path,z,a)fn('sl_w1g3_start')(path,z,a$s,profile,'wave1','r1',a$m)
run<-function(path,z,a,slots,retry=FALSE)fn('sl_w1g3_run')(path,z,a$s,profile,'wave1','r1',a$m,slots,retry)
snap<-function(path,z,a)fn('sl_w1g4_snapshot')(path,z,a$s,profile,'wave1','r1',a$m)
audit<-function(q,path,z,a)fn('sl_w1g4_check')(q,path,z,a$s,profile,'wave1','r1',a$m)
invisible(start(path,z,a))
s<-run(path,z,a,1L)
q<-snap(path,z,a)
ids<-z$identity$scenario_order;first<-ids[1L];second<-ids[2L]
check(q$declared==4L&&q$recorded==1L&&q$status=='PerformanceIncomplete')
check(q$rows[[first]]$U$available==1L&&is.null(q$rows[[first]]$U$value)&&q$rows[[second]]$U$available==0L)
check(all(vapply(q$rows[[first]],function(r)is.null(r$denominator),logical(1))))
s<-run(path,z,a,0L);mid<-snap(path,z,a)
check(mid$rows[[first]]$U$status=='Available'&&mid$rows[[second]]$U$status=='Withheld')
check(mid$status=='PerformanceIncomplete'&&mid$recorded==2L)
# Explicitly interrupt then retry same scientific slot.
s<-fn('sl_w1g3_append_local')(path,z,s,'begin',3L,1L,list(retry=FALSE))
s<-fn('sl_w1g3_recover')(path,z,a$s,profile,'wave1','r1',a$m,'qualification_interruption')
s<-run(path,z,a,3L,TRUE);s<-run(path,z,a,2L)
out<-snap(path,z,a)
check(out$status=='PerformanceAvailable'&&out$recorded==4L&&out$attempts==5L)
check(identical(out$snapshot_id,hash(out$identity))&&identical(out$identity$rows_sha256,hash(out$rows)))
check(!out$dispatch_authorized&&!out$ideal_law_exactness&&out$evidence_assurance=='structural_restore_not_independent_scientific_replay')
check(identical(mid$rows[[first]],out$rows[[first]]))
check(!identical(q$snapshot_id,out$snapshot_id))
for(i in seq_along(ids)) {
    rows<-out$rows[[ids[i]]];rec<-s$terminal[(2L*i-1L):(2L*i)]
    truth<-vapply(rec,function(x)fn('sl_a4_unhex')(x$truth_bits),numeric(1))
    est<-vapply(rec,function(x)fn('sl_a4_unhex')(x$rows[[1L]]$estimate_bits),numeric(1))
    member<-function(x,j){
        b<-vapply(x$rows[[j]]$interval_bits,fn('sl_a4_unhex'),numeric(1));t<-fn('sl_a4_unhex')(x$truth_bits)
        as.integer(b[1L]<=t&&t<=b[2L])
    }
    A<-vapply(rec,member,integer(1),j=2L);C<-vapply(rec,member,integer(1),j=4L);D<-A-C
    expected<-setNames(c(sqrt(mean((est-truth)^2)),mean(A),mean(C),mean(D),sd(D)/sqrt(2),
                        sd(D)/sqrt(2),-mean(D),sd(D)/sqrt(2),0,0),
                      c('R','C₁','C₂','Δ','U','Alias','Reverse','V','Self','W'))
    for(n in names(expected))check(rows[[n]]$status=='Available'&&rows[[n]]$denominator==2L&&close(rows[[n]]$value,expected[[n]]))
    check(identical(rows$U$uncertainty$point_evaluation,rows[['Δ']]$contract$key))
    check(!identical(rows$U$contract$key,rows$Alias$contract$key))
    check(identical(rows$V$uncertainty$ordered_operands,rev(rows$U$uncertainty$ordered_operands)))
    check(rows$W$uncertainty$observed_zero_variation&&!rows$W$uncertainty$population_zero_variance_established)
    check(rows[['Δ']]$joint$n==2L&&close(rows[['Δ']]$joint$sample_covariance,cov(cbind(A,C))))
}
check(out$rows[[first]]$U$value>0)
cat('W1G4 ACTUAL REDUCED STUDY MCSE:',format(out$rows[[first]]$U$value,digits=17),'\n')
cat('W1G4 EXACT LEGACY CONTRACT REGRESSION AND BOUNDED SNAPSHOT CROSSCHECK\n');flush.console()
p<-fn('sl_w1d1_contracts')(a$s,profile,'wave1','r1',a$m)
roster<-unlist(lapply(ids,function(id)lapply(1:2,function(i)fn('sl_5e_selector')(id,i))),recursive=FALSE,use.names=FALSE)
pl<-fn('sl_w1d4_plan')(a$s,profile,'wave1','r1',a$m,roster)
env<-new.env(parent=asNamespace('SimLang'));sys.source(file.path(root,'w1g4-reference','w1e-contracts.R'),envir=env)
check(identical(env$sl_w1e1_contracts(pl,a$s,profile,'wave1','r1',a$m,roster),
                fn('sl_w1e1_contracts')(pl,a$s,profile,'wave1','r1',a$m,roster)))
full<-fn('sl_w1g2_execute')(z,a$s,profile,'wave1','r1',a$m,0:3)
legacy<-fn('sl_w1f4_snapshot')(pl,a$s,profile,'wave1','r1',a$m,roster,lapply(full,function(x)x$receipt))
for(sid in ids)for(n in names(legacy$rows[[sid]])){
    r<-out$rows[[sid]][[n]];v<-legacy$rows[[sid]][[n]]
    check(identical(r$status,v$status)&&identical(r$denominator,v$denominator)&&close(r$value,v$value))
}
check(isTRUE(audit(out,path,z,a)))
bad<-out;bad$rows[[first]]$U$value<-99;errcode(audit(bad,path,z,a),'FULL_REDUCTION_REPLAY')
errcode(audit(q,path,z,a),'FULL_REDUCTION_REPLAY')
# A structurally consistent rehash of an incorrect role is not authenticated;
# source-bound reduction nevertheless rejects it.
last<-file.path(path,sprintf('e-%06d.rds',s$sequence));saved<-readRDS(last)
bad<-saved;bad$record$detail$rows[[1L]]$role_sha256<-paste(rep('0',64),collapse='')
bad$sha256<-hash(bad$record);saveRDS(bad,last,version=3,compress=FALSE)
errcode(snap(path,z,a),'FULL_REDUCTION_PORT');saveRDS(saved,last,version=3,compress=FALSE)
check(identical(out,snap(path,z,a)))
cat('W1G4 INSUFFICIENT AND SOURCE-DEFINED FAILURE CONTROLS\n');flush.console()
b<-modify(sub('replicates = 2000','replicates = 1',base,fixed=TRUE));bp<-make(b$s,b$m);d2<-tempfile('simlang-w1g4-one-')
invisible(start(d2,bp,b));invisible(run(d2,bp,b,0L));r<-snap(d2,bp,b)$rows[[bp$identity$scenario_order[1L]]]
check(r[['Δ']]$status=='Available'&&r$U$status=='InsufficientReplications'&&is.null(r$U$value))
c0<-modify(sub('s = sd(X)','s = sd(1)',rawToChar(b$s),fixed=TRUE));cp<-make(c0$s,c0$m);d3<-tempfile('simlang-w1g4-fail-')
invisible(start(d3,cp,c0));invisible(run(d3,cp,c0,0L));f<-snap(d3,cp,c0);r<-f$rows[[cp$identity$scenario_order[1L]]]
check(f$recorded==1L&&f$status=='PerformanceIncomplete'&&r[['C₁']]$status=='Withheld'&&r[['C₂']]$status=='Available')
check(r[['Δ']]$status=='Withheld'&&r$U$status=='Withheld'&&!r$U$uncertainty$admitted)
check(identical(before,seed()))
unlink(c(path,d2,d3),recursive=TRUE)
cat('W1G4 SCOPED NATIVE INTEGRATED EXECUTION PASS;',k,'assertions;',cases,'synthetic joint references through 12000; four reduced-study units plus two boundary units; no full production campaign\n')
