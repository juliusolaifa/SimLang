args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave3','RegressionComparison.study.siml'))
sr<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='RegressionComparison'&sr$kind=='study']))
p<-fn('sl_w3d1_contracts')(s,profile,'wave3','r1')
registry<-fn('sl_w3d3_registry')();hash<-fn('sl_w1e4_hash');decode<-fn('sl_a4_unhex');hex<-fn('sl_a4_hex')
check(identical(registry$registry_id,hash(registry$identity))&&!registry$identity$dispatch_authorized)
check(identical(vapply(registry$identity$entries,function(a)a$id,character(1)),c('stats::lm','MASS::rlm')))
for(a in registry$identity$entries){
    check(a$version==as.character(utils::packageVersion(a$package))&&all(nchar(unlist(a$implementation))==64L))
    cat('W3D3 DEPENDENCY:',a$package,a$version,'fingerprint',hash(a),'\n')
}
realize<-function(i,j,x,y,reg=registry)fn('sl_w3d3_realize')(s,profile,'wave3','r1',reg,p$scenarios[[i]]$id,j,x,y)
verify<-function(q,i,j,x,y)fn('sl_w3d3_check')(q,s,profile,'wave3','r1',registry,p$scenarios[[i]]$id,j,x,y)
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=1e-10,check.attributes=FALSE))
cat('W3D3 SUPPLIED OBSERVATION ADAPTER REFERENCES\n');flush.console()
for(i in seq_along(p$scenarios)){
    sc<-p$scenarios[[i]];n<-sc$count
    # Fixed non-random data; varied slopes and deterministic outliers.
    x<-seq(-2,2,length.out=n);beta<-as.double(sc$design[['β']]$literal)
    e<-sin(seq_len(n)*1.71)+.15*cos(seq_len(n)*.23)
    if(sc$error_law$kind=='StudentT3')e[c(2L,n-1L)]<-c(7,-5)
    y<-beta*x+e
    q<-realize(i,1L,x,y);r<-q$record
    check(r$status=='PairAvailable'&&!r$scientific_admission&&!r$dispatch_authorized)
    check(identical(q$sha256,hash(r))&&identical(r$observation_sha256,hash(r$observation))&&identical(r$registry_id,registry$registry_id))
    left<-r$methods[[1L]];right<-r$methods[[2L]]
    d<-data.frame(x=x,y=y);lf<-stats::lm(y~x,data=d);rf<-MASS::rlm(y~x,data=d)
    independent<-sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2)
    check(close(decode(left$fit$estimate_bits),independent)&&close(decode(left$fit$estimate_bits),unname(coef(lf)['x'])))
    check(isTRUE(rf$converged)&&close(decode(right$fit$estimate_bits),unname(coef(rf)['x'])))
    check(close(decode(right$fit$diagnostics$scale_bits),rf$s)&&right$fit$diagnostics$converged&&right$fit$diagnostics$iterations==length(rf$conv))
    for(j in 1:2){
        a<-r$methods[[j]]
        check(identical(a$role,sc$roles[[j]])&&identical(a$port,a$role$qualifiers$port)&&identical(a$unit,r$unit))
        check(identical(a$observation_sha256,r$observation_sha256)&&a$access$status=='authorized'&&!a$access$oracle)
        check(identical(a$fit_sha256,hash(a$fit))&&a$fit$diagnostics$fit_rank==2L&&is.null(a$fit$reason))
        check(identical(a$fit$entry_sha256,hash(registry$identity$entries[[j]]))&&length(a$fit$diagnostics$warnings)==0L)
    }
    if(i==1L){
        check(verify(q,i,1L,x,y))
        bad<-q;bad$record$methods[[2]]$fit$estimate_bits<-hex(99);bad$record$methods[[2]]$fit_sha256<-hash(bad$record$methods[[2]]$fit);bad$sha256<-hash(bad$record)
        err(verify(bad,i,1L,x,y));err(verify(q,i,1L,x,y+1))
        bad<-registry;bad$identity$entries[[2]]$version<-'unknown';bad$registry_id<-hash(bad$identity);err(realize(i,1L,x,y,bad))
    }
    cat('W3D3 FIXTURE:',i,'OLS',decode(left$fit$estimate_bits),'robust',decode(right$fit$estimate_bits),'iterations',right$fit$diagnostics$iterations,'\n')
}
cat('W3D3 FAILURE AND CONVERGENCE DISPOSITION CONTROLS\n');flush.console()
n<-p$scenarios[[1]]$count
q<-realize(1L,1L,rep(1,n),as.double(seq_len(n)))
check(q$record$status=='PairIncomplete'&&all(vapply(q$record$methods,function(a)a$fit$status=='TerminalScientificFailure'&&a$fit$reason=='rank_deficient_design'&&is.null(a$fit$estimate_bits),logical(1))))
f<-fn('sl_w3d3_disposition');co<-c('(Intercept)'=1,x=2)
check(f('MASS::rlm',2L,FALSE,1.0,co,list('nonconvergence'),NULL)$reason=='robust_iteration_nonconvergence')
check(f('MASS::rlm',2L,NULL,1.0,co,list(),NULL)$status=='Unresolved')
check(f('MASS::rlm',2L,TRUE,0.0,co,list(),NULL)$status=='Unresolved')
check(f('MASS::rlm',2L,TRUE,1.0,co,list('unexpected warning'),NULL)$status=='Unresolved')
check(f('stats::lm',2L,NULL,NULL,co,list(),'unknown error')$status=='Unresolved')
check(f('stats::lm',2L,NULL,NULL,c('(Intercept)'=1,x=Inf),list(),NULL)$status=='TerminalScientificFailure')
check(f('stats::lm',2L,NULL,NULL,co,list(),NULL)$status=='Available')
err(realize(1L,1L,rep(0,n-1L),rep(0,n)));err(realize(1L,1L,rep(0,n),c(Inf,rep(0,n-1L))))
err(realize(1L,0L,rep(0,n),rep(0,n)))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3D3 SCOPED NATIVE EXTERNAL ADAPTER PASS; %d assertions; twelve supplied paired datasets, 24 external fits, independent OLS and direct MASS references, dependency fingerprints, convergence evidence, rank refusal, synthetic disposition controls, exact replay; no registered fit execution or population moment qualification\n',k))
