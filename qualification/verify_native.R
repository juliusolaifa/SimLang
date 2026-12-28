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
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-12,check.attributes=FALSE))
decode<-fn('sl_a4_unhex');hex<-fn('sl_a4_hex')
cat('W2B2 EXACT INHERITED METHOD REGRESSION\n');flush.console()
old<-new.env(parent=asNamespace('SimLang'))
for(f in c('w1c-composition.R','w1d-methods.R'))sys.source(file.path(root,'w2b2-reference',f),envir=old)
p0<-fn('sl_w1d1_contracts')(source,profile,'wave1','r1',metadata)
sid0<-p0$scenarios[[1L]]$id
x0<-as.double(seq_len(p0$static$semantic$scenarios[[1L]]$draw$count))/10
check(identical(old$sl_w1d2_realize_validated(p0,source,profile,sid0,1L,x0),
                fn('sl_w1d2_realize_validated')(p0,source,profile,sid0,1L,x0)))
cat('W2B2 REPRESENTED STRICT COMPARISON BOUNDARIES\n');flush.console()
cmp<-fn('sl_w2b2_compare_bits')
# Exactly adjacent positive binary64 values around 2.
for(a in c(2-2^-52,2,2+2^-51)){
    v<-cmp(hex(a),hex(2))
    check(identical(v$decision,a>2)&&identical(v$equality,a==2)&&!v$ideal_comparison_certified)
}
checkerr(cmp(hex(-1),hex(2)));checkerr(cmp(hex(1),hex(0)))
checkerr(cmp(hex(Inf),hex(2)));checkerr(cmp(hex(NaN),hex(2)))
# The input inventory is an exact set contract, independent of locale.
exact_inputs<-function(x)is.character(x)&&length(x)==2L&&!anyNA(x)&&
    !anyDuplicated(x)&&setequal(x,c('X','n'))
check(exact_inputs(c('X','n'))&&exact_inputs(c('n','X')))
for(bad in list(c('X','n','μ'),c('X','X'),c('X','H₀'),c('X'),c('X',NA_character_)))check(!exact_inputs(bad))
# The ordinary mathematical comparison remains unavailable when an operand
# has no exactness witness. The scientific preview is a separate operation.
check(identical(fn('sl_c4_primitive')('binary','>',list(2,1.96),c(TRUE,FALSE))$code,'UNRESOLVED_COMPARISON'))
cat('W2B2 SIX SCENARIOS, TWELVE SUPPLIED OBSERVATION FIXTURES\n');flush.console()
p<-make()
realize<-function(sid,x,r=1L)fn('sl_w1d2_realize_validated')(p,src,profile,sid,r,x)
ids<-names(p$scenarios);counts<-integer(2L);first<-NULL;firstx<-NULL
for(i in seq_along(ids)) {
    sid<-ids[i];n<-p$static$semantic$scenarios[[i]]$draw$count
    for(shift in c(0,1)) {
        x<-as.double(seq(-1,1,length.out=n)+shift)
        v<-realize(sid,x,as.integer(shift)+1L)
        check(v$schema=='SimLang-W2B2-method-candidate-v0.1'&&v$admission=='not_established'&&!v$dispatch_authorized)
        check(identical(v$observation$bits,as.list(vapply(x,hex,character(1),USE.NAMES=FALSE))))
        refs<-c(abs(sqrt(n)*mean(x)/sd(x)),abs(sqrt(n)*mean(x)))
        crit<-c(qt(.975,n-1),qnorm(.975))
        for(j in seq_along(v$methods)){
            m<-v$methods[[j]];o<-m$outputs[['δ']];r<-o$result
            check(o$status=='Available'&&r$status=='Available'&&o$admission=='not_established')
            check(exact_inputs(names(m$session$base$inputs)))
            check(exact_inputs(names(m$session$base$env)))
            check(identical(names(m$session$base$inputs),c('X','n'))&&
                  identical(names(m$session$base$env),c('X','n')))
            check(identical(o$role,p$scenarios[[sid]]$roles[[j]][['δ']])&&identical(o$unit,v$unit))
            check(close(decode(r$statistic_bits),refs[j])&&close(decode(r$critical_bits),crit[j]))
            check(identical(r$decision,refs[j]>crit[j])&&r$decision==(shift==1))
            check(identical(r$decision,decode(r$statistic_bits)>decode(r$critical_bits))&&!r$ideal_comparison_certified)
            check(r$operands$statistic$status=='Available'&&r$operands$critical$status=='Available')
            check(identical(r$comparison$boundary,'retain_on_equality')&&r$scientific_admission=='not_established')
            counts[as.integer(r$decision)+1L]<-counts[as.integer(r$decision)+1L]+1L
        }
        # Compare identical observed data across null and alternative scenarios.
        if(i==1L&&shift==1){first<-v;firstx<-x}
        if(i==2L&&shift==1){
            check(identical(lapply(v$methods,function(m)m$outputs[['δ']]$result),
                            lapply(first$methods,function(m)m$outputs[['δ']]$result)))
            check(!identical(v$methods[[1L]]$outputs[['δ']]$role$identity,first$methods[[1L]]$outputs[['δ']]$role$identity))
        }
    }
}
check(identical(counts,c(12L,12L)))
cat('W2B2 DOMAIN, REPLAY AND SOURCE-DRIVEN CONTROLS\n');flush.console()
v<-realize(ids[1L],rep(1,p$static$semantic$scenarios[[1L]]$draw$count))
a<-v$methods$Student$outputs[['δ']];b<-v$methods$KnownVariance$outputs[['δ']]
check(a$status %in% c('Unavailable','Blocked','Diagnostic')&&is.null(a$result$decision))
check(b$status=='Available'&&b$result$decision)
checkerr(realize(ids[1L],c(firstx,1)))
checkerr(realize(ids[1L],replace(firstx,1L,NA_real_)))
checkerr(realize(ids[1L],as.integer(firstx)))
checkerr(realize('unregistered',firstx))
checkerr(realize(ids[1L],firstx,0L))
check(isTRUE(fn('sl_w2b2_check')(first,src,profile,'wave2','r1',md,ids[1L],2L,firstx)))
bad<-first;bad$methods$Student$outputs[['δ']]$result$decision<-FALSE
checkerr(fn('sl_w2b2_check')(bad,src,profile,'wave2','r1',md,ids[1L],2L,firstx))
# Source-driven changed statistic: not dispatch by procedure name.
changed<-sub('z = sqrt(n) × mean(X)','z = mean(X)',txt,fixed=TRUE)
check(!identical(changed,txt))
a<-modify(changed)
q<-make(a$s,a$m)
v<-fn('sl_w1d2_realize_validated')(q,a$s,profile,names(q$scenarios)[1L],2L,firstx)
r<-v$methods$KnownVariance$outputs[['δ']]$result
check(r$status=='Available'&&!r$decision&&close(decode(r$statistic_bits),abs(mean(firstx))))
check(identical(before,seed()))
cat('W2B2 SCOPED NATIVE NUMERICAL DECISION PASS;',k,'assertions; twelve supplied observation fixtures, twenty-four decisions, strict represented ties and unavailable statistic; no generator custody, calibration or admission\n')
