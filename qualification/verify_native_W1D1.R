args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang')); profile<-fn('sl_installed_profile')()
source<-sl_read(file.path(root,'NormalMean.study.siml'))
key<-function(kind,id,rev='r1')fn('sl_key')(kind,fn('sl_i3_path')('wave1','NormalMean',id),rev)
tab<-read.delim(file.path(root,'PROCEDURE_METADATA.tsv'),colClasses='character',check.names=FALSE)
stopifnot(nrow(tab)==2L,all(tab$namespace=='wave1'),all(tab$revision=='r1'),all(tab$study=='NormalMean'),length(unique(tab$source_sha256))==1L)
metadata<-list(schema='SimLang-W1D1-metadata-v0.1',source_sha256=tab$source_sha256[1],study=key('study','study'),entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key('method',tab$method[i]),output=tab$output[i]),target=key('target',tab$target[i]),level=tab$level[i],representation=tab$representation[i],basis=tab$basis[i])))
f<-fn('sl_w1d1_contracts'); verify<-fn('sl_w1d1_check')
run<-function(m=metadata,s=source,rev='r1')f(s,profile,'wave1',rev,m)
n<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',n+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);n<<-n+1L}
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();check(identical(fn('sl_i3_canonical')(fn('sl_d_level')('0.95')),list(digits='95',exponent=-2L,sign=1L)));p<-run();check(!p$runnable&&!p$dispatch_authorized&&p$static$gate$status=='blocked');check(p$calibration=='not_established'&&p$admission=='not_established');check(length(p$metadata)==2L);check(length(p$scenarios)==6L)
check(isTRUE(verify(p,source,profile,'wave1','r1',metadata)))
for(sc in p$scenarios){
 a<-sc$roles$Student$C;b<-sc$roles$NormalApprox$C
 check(a$role=='ConfidenceSet'&&b$role=='ConfidenceSet');check(identical(a$identity,b$identity));check(!identical(a$qualifiers$procedure,b$qualifiers$procedure));check(!identical(a$qualifiers$port,b$qualifiers$port));check(identical(a$qualifiers$level,fn('sl_i3_canonical')(fn('sl_d_level')('0.95'))));check(identical(a$qualifiers$level,b$qualifiers$level));check(a$qualifiers$representation=='closed_interval');check(!a$runnable&&!b$runnable)
 for(m in sc$roles)for(o in m)check(isTRUE(fn('sl_d_role_check')(p$static$ir$rho,o)))
}
q<-metadata;q$entries<-rev(q$entries);check(identical(p,run(q)))
q<-metadata;q$entries[[2]]$level<-'0.90';b<-run(q);check(identical(p$scenarios[[1]]$roles$Student$C$identity,b$scenarios[[1]]$roles$NormalApprox$C$identity));check(!identical(b$scenarios[[1]]$roles$Student$C$qualifiers$level,b$scenarios[[1]]$roles$NormalApprox$C$qualifiers$level));check(!b$runnable)
reject<-function(m=metadata,s=source,rev='r1')check(inherits(tryCatch(run(m,s,rev),error=function(e)e),'error'))
q<-metadata;q$entries<-q$entries[-1L];reject(q)
q<-metadata;q$entries[[2]]<-q$entries[[1]];reject(q)
q<-metadata;q$entries[[1]]$port$output<-'missing';reject(q)
q<-metadata;q$entries[[1]]$target<-key('target','wrong');reject(q)
q<-metadata;q$entries[[1]]$representation<-'finite_set';reject(q)
for(v in c('0','1','-0.1','1.1')){q<-metadata;q$entries[[1]]$level<-v;reject(q)}
q<-metadata;q$entries[[1]]$level<-0.95;reject(q)
reject(rev='r2');reject(s=c(source,charToRaw('\n')))
q<-p;q$runnable<-TRUE;check(inherits(tryCatch(verify(q,source,profile,'wave1','r1',metadata),error=function(e)e),'error'))
q<-p;q$scenarios[[1]]$roles$Student$C<-p$scenarios[[2]]$roles$Student$C;check(inherits(tryCatch(verify(q,source,profile,'wave1','r1',metadata),error=function(e)e),'error'))
check(identical(before,seed()));cat('W1D1 SCOPED NATIVE PROCEDURE CONTRACT PASS;',n,'assertions; no admission or scientific execution\n')
