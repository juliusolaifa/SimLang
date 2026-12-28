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
cat('W2B1 INHERITED W1 EXACT STATIC REGRESSION\n');flush.console()
old<-new.env(parent=asNamespace('SimLang'))
for(f in c('w1b-structure.R','w1b-semantics.R','w1b-ir.R'))sys.source(file.path(root,'w2b1-reference',f),envir=old)
check(identical(old$sl_w1b_ir(source,profile,'wave1','r1'),fn('sl_w1b_ir')(source,profile,'wave1','r1')))
src<-sl_read(file.path(root,'wave2','MeanTests.study.siml'))
txt<-rawToChar(src);Encoding(txt)<-'UTF-8'
tab2<-read.delim(file.path(root,'wave2','MeanTests.nominal.tsv'),colClasses='character',check.names=FALSE)
key2<-function(kind,id,rev='r1',study='MeanTests')fn('sl_key')(kind,fn('sl_i3_path')('wave2',study,id),rev)
md<-list(schema='SimLang-W2B1-metadata-v0.1',source_sha256=tab2$source_sha256[1L],study=key2('study','study'),
    entries=lapply(seq_len(nrow(tab2)),function(i)list(port=list(producer=key2('method',tab2$method[i]),output=tab2$output[i]),
        target=key2('target',tab2$target[i]),level=tab2$level[i],rule=tab2$rule[i],boundary=tab2$boundary[i])))
make<-function(s=src,m=md,rev='r1')fn('sl_w2b1_contracts')(s,profile,'wave2',rev,m)
audit<-function(z,s=src,m=md)fn('sl_w2b1_check')(z,s,profile,'wave2','r1',m)
modify<-function(t,m=md){s<-charToRaw(enc2utf8(t));m$source_sha256<-digest::digest(s,algo='sha256',serialize=FALSE);list(s=s,m=m)}
cat('W2B1 SOURCE-BOUND HYPOTHESIS AND BOOLEAN DECISION CONTRACTS\n');flush.console()
z<-make()
check(z$schema=='SimLang-W2B1-hypothesis-contracts-v0.1'&&!z$runnable&&!z$dispatch_authorized&&!z$decision_admission)
check(z$calibration=='not_established'&&z$static$gate$status=='blocked')
check(length(z$scenarios)==6L&&z$static$semantic$replication$replicates==2000L)
check(z$static$semantic$target_contract$class=='hypothesis'&&z$static$semantic$target_contract$carrier$domain=='Boolean')
check(identical(z$static$semantic$structure$public,list('n')))
# Test canonicalization separately: equal representations pass, changed
# exact digits, exponent or sign do not. No floating-point coercion.
canon_level<-fn('sl_i3_canonical')
raw_level<-fn('sl_d_level')('0.05')
level_ref<-list(digits='5',exponent=-2L,sign=1L)
check(!identical(raw_level,level_ref)&&identical(canon_level(raw_level),level_ref))
check(identical(canon_level(rev(raw_level)),level_ref))
for(field in names(level_ref)){
    changed<-level_ref
    changed[[field]]<-switch(field,digits='6',exponent=-3L,sign=-1L)
    check(!identical(canon_level(changed),level_ref))
}
ref<-expand.grid(mu=c(0,.2,.5),n=c(20,100),KEEP.OUT.ATTRS=FALSE)
for(i in seq_along(z$scenarios)) {
    s<-z$scenarios[[i]]; design<-z$static$semantic$scenarios[[i]]$design
    truth<-ref$mu[i]==0
    check(as.double(design[['μ']]$literal)==ref$mu[i]&&as.double(design$n$literal)==ref$n[i])
    check(identical(s$hypothesis_truth$value,truth)&&s$hypothesis_truth$authorized_for=='scientific_evaluation_only')
    for(m in names(s$roles)){
        d<-s$roles[[m]][['δ']]
        check(d$role=='TestDecision'&&d$carrier$domain=='Boolean'&&identical(d$identity,s$target))
        check(identical(d$qualifiers$test,d$qualifiers$port$producer)&&d$qualifiers$boundary=='retain_on_equality')
        # Independent canonical decimal for 5 x 10^(-2), not a tolerance.
        check(identical(d$qualifiers$level,list(digits='5',exponent=-2L,sign=1L)))
        check(identical(d$qualifiers$level,fn('sl_i3_canonical')(fn('sl_d_level')('0.05'))))
        check(s$method_contracts[[m]][['δ']]$type$domain=='Boolean')
        check(isTRUE(tryCatch({fn('sl_d_role_check')(z$static$ir$rho,d);TRUE},error=function(e)FALSE)))
    }
    ev<-s$evaluations
    check(identical(names(ev),c('R','S','P','Q','Δ')))
    check(ev$S$population=='null'&&identical(ev$S$eligible,truth)&&ev$S$declared_eligible==if(truth)2000L else 0L)
    check(ev$P$population=='alternative'&&identical(ev$P$eligible,!truth)&&ev$P$declared_eligible==if(truth)0L else 2000L)
    check(ev$S$status==if(truth)'PendingAdmission'else'EmptyEligibleCohort')
    check(ev$P$status==if(truth)'EmptyEligibleCohort'else'PendingAdmission')
    check(all(vapply(ev,function(x)is.null(x$value)&&is.null(x$denominator),logical(1))))
    # Structural key field order is not part of scientific identity.
    canon<-fn('sl_i3_canonical')
    rawport<-z$static$semantic$evaluations$R$operands[[1L]]
    check(!identical(rawport,rev(rawport))&&identical(canon(rawport),canon(rev(rawport))))
    check(identical(ev$R$ports[[1L]],canon(rawport))&&identical(ev$R$ports[[1L]],ev$R$roles[[1L]]$qualifiers$port))
    check(identical(ev$Q$ports[[1L]],ev$Q$roles[[1L]]$qualifiers$port)&&!identical(ev$R$ports[[1L]],ev$Q$ports[[1L]]))
    check(identical(ev[['Δ']]$ports,c(ev$R$ports,ev$Q$ports))&&identical(ev[['Δ']]$roles,c(ev$R$roles,ev$Q$roles)))
    check(identical(ev[['Δ']]$dependencies,list(ev$R$key,ev$Q$key))&&ev[['Δ']]$eligible)
}
check(sum(vapply(z$scenarios,function(s)s$hypothesis_truth$value,logical(1)))==2L)
check(isTRUE(audit(z)))
cat('W2B1 EXACT TRUTH, AUTHORIZATION AND METADATA NEGATIVE CONTROLS\n');flush.console()
# Shift the null to an exact non-binary decimal; equality is not floating point tolerance.
a<-modify(sub('μ == 0','μ == 0.20',txt,fixed=TRUE))
q<-make(a$s,a$m)
check(identical(unname(vapply(q$scenarios,function(s)s$hypothesis_truth$value,logical(1))),ref$mu==.2))
check(!identical(q$source_sha256,z$source_sha256))
# Renaming a method and study must not select a different implementation.
ren<-gsub('MeanTests','RenamedStudy',gsub('KnownVariance','OtherTest',txt,fixed=TRUE),fixed=TRUE)
m<-md;m$study<-key2('study','study',study='RenamedStudy')
for(i in seq_along(m$entries)){e<-m$entries[[i]];e$target<-key2('target','H₀',study='RenamedStudy');e$port$producer<-key2('method',if(i==1L)'Student'else'OtherTest',study='RenamedStudy');m$entries[[i]]<-e}
a<-modify(ren,m);q<-make(a$s,a$m);check(length(q$scenarios)==6L&&all(vapply(q$scenarios,function(s)'OtherTest' %in% names(s$roles),logical(1))))
for(t in c(sub('public(n)','public(n, μ)',txt,fixed=TRUE),
           sub('mean(X) / sd(X)','(mean(X) + μ) / sd(X)',txt,fixed=TRUE),
           sub('sqrt(n) × mean(X)\n        output','sqrt(n) × H₀\n        output',txt,fixed=TRUE),
           sub('abs(t) >','abs(t) >=',txt,fixed=TRUE),
           sub('abs(t) > quantile(StudentT(n - 1), 0.975)','mean(X)',txt,fixed=TRUE),
           sub('0.975','0.95',txt,fixed=TRUE),
           sub('paired_difference(R, Q)','paired_difference(S, Q)',txt,fixed=TRUE),
           sub('μ == 0','μ > 0',txt,fixed=TRUE))){
    check(!identical(t,txt));a<-modify(t);checkerr(make(a$s,a$m))
}
m<-md;m$entries[[1L]]$boundary<-'reject_on_equality';checkerr(make(src,m))
m<-md;m$entries[[1L]]$level<-'0.1';checkerr(make(src,m))
m<-md;m$entries<-m$entries[1L];checkerr(make(src,m))
m<-md;m$entries[[2L]]<-m$entries[[1L]];checkerr(make(src,m))
m<-md;m$source_sha256<-'forged';checkerr(make(src,m))
bad<-z;bad$scenarios[[1L]]$hypothesis_truth$value<-FALSE;checkerr(audit(bad))
checkerr(fn('sl_w1b_ir')(src,profile,'wave2','r1'))
checkerr(fn('sl_w1b_ir')(source,profile,'wave1','r1','hypothesis'))
check(identical(before,seed()))
cat('W2B1 SCOPED NATIVE HYPOTHESIS CONTRACT PASS;',k,'assertions; six scenarios, twelve Boolean decision roles; no numerical decisions, calibration, admission or execution\n')
