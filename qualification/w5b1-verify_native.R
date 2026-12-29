args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
hash<-fn('sl_w1e4_hash')
src<-lapply(c('ExtensionBase','ExtensionNext'),function(n)sl_read(file.path(root,'wave5',paste0(n,'.study.siml'))))
compile<-function(s,r)fn('sl_w5b1_contracts')(s,profile,'wave5',r)
compare<-function(a,b,s0=src[[1L]],s1=src[[2L]])fn('sl_w5b1_compare')(a,b,s0,s1,profile,'wave5','r1','r2')
a<-compile(src[[1]],'r1');b<-compile(src[[2]],'r2')
cat('W5B1 SOURCE-BOUND ROLE AND COHORT CONTRACTS\n');flush.console()
for(p in list(a,b)){
    h<-p$identity
    check(identical(p$contract_id,hash(h))&&identical(h$rows_sha256,hash(p$rows))&&identical(h$metadata_sha256,hash(p$metadata)))
    check(!p$reuse_authorized&&!p$scientific_admission&&!p$dispatch_authorized)
    for(r in p$rows){
        check(identical(r$data_sha256,hash(r$data_signature))&&r$count %in% c(20L,50L,100L))
        for(m in r$methods){
            check(identical(m$sha256,hash(m$signature))&&length(m$roles)==2L)
            for(role in m$roles){fn('sl_d_role_check')(p$procedures$static$ir$rho,role);check(role$role %in% c('Estimate','ConfidenceSet'))}
        }
        for(e in r$evaluations)check(e$cohort$declared==h$replication$replicates&&e$status=='ContractCandidate'&&is.null(e$value))
    }
}
check(length(a$rows)==2L&&length(b$rows)==3L&&length(a$specs)==1L&&length(b$specs)==2L)
check(identical(vapply(b$specs,function(x)x$critical_family,character(1),USE.NAMES=FALSE),c('StudentT','Normal')))
z<-compare(a,b);h<-z$identity
check(identical(z$comparison_id,hash(h))&&h$seed_match&&h$data_candidates==4000L&&h$method_candidates==4000L)
check(h$allocation_status=='NotCompared'&&h$receipt_status=='NotVerified'&&!z$reuse_authorized)
for(i in 1:3){
    r<-h$rows[[i]];check(r$overlap==if(i<=2L)2000L else 0L)
    check(r$data_status==if(i<=2L)'ScientificCandidate'else'NewDataRequired')
    check(r$methods[[1L]]$status==if(i<=2L)'ScientificCandidate'else'NewMethodRequired')
    check(r$methods[[2L]]$status=='NewMethodRequired')
    if(i<=2L)check(identical(a$rows[[i]]$data_signature,b$rows[[i]]$data_signature)&&
        identical(a$rows[[i]]$methods[[1L]]$signature,b$rows[[i]]$methods[[1L]]$signature)&&
        !identical(a$rows[[i]]$methods[[1L]]$roles,b$rows[[i]]$methods[[1L]]$roles))
}
mutate<-function(s,x,y){t<-rawToChar(s);Encoding(t)<-'UTF-8';charToRaw(enc2utf8(sub(x,y,t,fixed=TRUE)))}
cat('W5B1 CROSS-REVISION NEGATIVE AND INVARIANCE CONTROLS\n');flush.console()
for(v in list(c('σ : ℝ₊ = 2','σ : ℝ₊ = 3'),c('μ : ℝ = 0','μ : ℝ = 1'))){
    s<-mutate(src[[2]],v[1],v[2]);bb<-compile(s,'r2');q<-compare(a,bb,src[[1]],s)
    check(q$identity$data_candidates==0L&&q$identity$method_candidates==0L&&!q$reuse_authorized)
}
s<-mutate(src[[2]],'seed = 2026','seed = 2027');bb<-compile(s,'r2');q<-compare(a,bb,src[[1]],s)
check(!q$identity$seed_match&&q$identity$data_candidates==4000L&&!q$reuse_authorized)
s<-mutate(src[[2]],'[20, 50, 100]','[100, 50, 20]');bb<-compile(s,'r2');q<-compare(a,bb,src[[1]],s)
check(q$identity$data_candidates==4000L&&identical(vapply(q$identity$rows,function(r)r$overlap,integer(1),USE.NAMES=FALSE),c(0L,2000L,2000L)))
s<-mutate(src[[2]],'replicates = 3000','replicates = 1000');bb<-compile(s,'r2');q<-compare(a,bb,src[[1]],s)
check(q$identity$data_candidates==2000L&&q$identity$method_candidates==2000L)
err(compile(mutate(src[[2]],'0.975','0.95'),'r2'))
err(compile(mutate(src[[2]],'m = mean(X)','m = mean(X) + μ'),'r2'))
err(compile(mutate(src[[2]],'public(n)','public(n, μ)'),'r2'))
bad<-b;bad$rows[[1L]]$methods[[1L]]$sha256<-paste(rep('a',64),collapse='');err(compare(a,bad))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W5B1 SCOPED NATIVE SCIENTIFIC COMPATIBILITY CANDIDATES PASS; %d assertions; two source-bound contracts, five scenarios, 4000 data and 4000 Student candidates; seed and allocation separate, role identities not transplanted; no actual reuse or execution\n',k))
