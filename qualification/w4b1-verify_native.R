args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave4','BootstrapMean.study.siml'))
sr<-read.delim(file.path(root,'wave4','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='BootstrapMean'&sr$kind=='study']))
compile<-function(s)fn('sl_w4b1_contracts')(s,profile,'wave4','r1')
verify<-function(p,s)fn('sl_w4b1_check')(p,s,profile,'wave4','r1')
p<-compile(s);check(verify(p,s)&&identical(p$source_sha256,sha(s)))
check(!p$runnable&&!p$scientific_admission&&!p$aggregation_authorized&&!p$dispatch_authorized)
check(length(p$scenarios)==6L&&p$replication$replicates==2000L&&p$replication$seed==2026L&&p$replication$inner_replicates==999L)
check(p$replication$declared_outer==12000L&&p$replication$declared_inner==11988000L)
ac<-function(tok,consumer)fn('sl_d_access')(p$policy,consumer,fn('sl_d_information')(p$policy,tok))
check(ac(p$observed_token,p$method)$status=='authorized'&&ac(p$public_token,p$method)$status=='authorized')
check(ac(p$truth_token,p$method)$status=='denied'&&ac(p$scale_token,p$method)$status=='denied')
check(ac(p$truth_token,p$evaluations[[1]])$status=='authorized'&&ac(p$truth_token,p$evaluations[[2]])$status=='denied'&&ac(p$truth_token,p$evaluations[[3]])$status=='authorized')
grid<-expand.grid(mu=c(0,1),n=c(20L,50L,100L),KEEP.OUT.ATTRS=FALSE)
child<-fn('sl_w4b1_child_local')
cat('W4B1 SOURCE-BOUND PROCEDURE, ROLES AND NESTED ADDRESS BOUNDS\n');flush.console()
for(i in 1:6){
    a<-p$scenarios[[i]];z<-a$procedure;n<-grid$n[i]
    check(a$count==n&&as.double(a$design[['μ']]$literal)==grid$mu[i])
    check(identical(a$role$identity,a$truth$identity)&&a$role$role=='ConfidenceSet'&&identical(a$role$qualifiers$level,list(digits='95',exponent=-2L,sign=1L)))
    check(identical(a$relation,fn('sl_d_relation')(p$registry,'covers',a$role,a$truth,a$reference)))
    check(identical(a$observed_type,fn('sl_c_type')('Real',list(fn('sl_c_dim')(n)))))
    check(z$inner_replicates==999L&&identical(z$ranks,list(25L,975L))&&z$quantile=='inverse_empirical_cdf_type1')
    check(z$completion=='all_999_inner_means_required'&&z$outer_contributions_per_unit==1L&&!z$scientific_admission&&z$finite_procedure_not_ideal_conditional_interval)
    r<-z$randomization;check(r$budget==999L*n*4L&&r$steps_per_resample==n*4L&&!r$backend_exact_iid_established)
    check(r$grid$accept_through%%n==0&&r$grid$rejected_numerators<n&&r$grid$accept_through+r$grid$rejected_numerators==4294967087)
    for(j in c(1L,2L,999L))for(k0 in c(1L,n)){
        c0<-child(z,j,k0);first<-((j-1L)*n+k0-1L)*4L
        check(c0$first_offset==first&&c0$last_offset==first+3L&&c0$budget==4L)
        check(identical(c0$logical_path,list('inner',as.character(j),'index',as.character(k0))))
    }
    check(child(z,999L,n)$last_offset==r$budget-1L)
    for(j in 1:3)check(a$evaluations[[j]]$declared==2000L&&a$evaluations[[j]]$population=='eligible'&&identical(a$evaluations[[j]]$port,a$role$qualifiers$port)&&is.null(a$evaluations[[j]]$value))
    check(identical(a$evaluations[[3]]$operand,p$evaluations[[1]]))
}
cat('W4B1 INDEPENDENT FINITE GRID AND EMPIRICAL LAW REFERENCES\n');flush.console()
gc<-fn('sl_w4b1_grid_local')
for(M in 2:40)for(n in 2:min(10,M)){
    z<-gc(as.double(M),as.integer(n));accepted<-seq_len(z$accept_through)
    indices<-1L+(accepted-1L)%%n
    check(identical(as.integer(tabulate(indices,nbins=n)),rep(as.integer(floor(M/n)),n)))
    check(z$rejected_numerators==M%%n&&z$equal_preimages*n==z$accept_through)
}
for(n in 2:4){
    x<-as.double(seq_len(n)^2-3L)
    idx<-expand.grid(rep(list(seq_len(n)),n),KEEP.OUT.ATTRS=FALSE)
    means<-apply(idx,1,function(j)mean(x[j]))
    check(abs(mean(means)-mean(x))<1e-12&&abs(mean((means-mean(x))^2)-sum((x-mean(x))^2)/n^2)<1e-12)
}
# Independent empirical CDF convention reference including repeated values.
for(j in 1:20){
    v<-sort(as.double((seq_len(999L)*j)%%71L))
    expected<-as.double(stats::quantile(v,c(.025,.975),type=1,names=FALSE))
    check(identical(v[c(25L,975L)],expected))
}
z<-p$scenarios[[1]]$procedure
err(child(z,0L,1L));err(child(z,1000L,1L));err(child(z,1L,21L))
bad<-z;bad$randomization$attempts_per_index<-1L;err(child(bad,1L,1L))
txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
replace<-function(a,b)charToRaw(enc2utf8(sub(a,b,txt,fixed=TRUE)))
z<-compile(replace('study BootstrapMean','study RenamedBootstrap'));check(!identical(z$study,p$study)&&identical(z$scenarios[[1]]$procedure,p$scenarios[[1]]$procedure))
z<-compile(replace('replicates = 2000','replicates = 2'));check(z$replication$declared_outer==12L&&z$replication$declared_inner==11988L&&z$scenarios[[1]]$procedure$inner_replicates==999L)
for(v in list(c('replicates = 999','replicates = 99'),c('level = 0.95','level = 0.90'),c('estimator = mean','estimator = sd'),c('bootstrap_interval(X','bootstrap_interval(μ'),c('ConfidenceSet(center)','ConfidenceSet(μ)'),c('coverage(Bootstrap.C)','coverage(Bootstrap.Other)'),c('mcse(R)','mcse(F)'),c('public(n)','public(n, μ)'),c('σ²','σ'),c('[20, 50, 100]','[1, 50, 100]'),c('replicates = 2000','replicates = 0'))){
    r<-replace(v[[1]],v[[2]]);check(!identical(r,s));err(compile(r))
}
bad<-p;bad$scenarios[[1]]$procedure$ranks[[1]]<-24L;err(verify(bad,s))
bad<-p;bad$replication$declared_inner<-12000L;err(verify(bad,s))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W4B1 INHERITED W3B1 SHARED DESIGN REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w3b1-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4B1 SCOPED NATIVE BOOTSTRAP CONTRACT PASS; %d assertions; six scenarios, fixed 999 inner resamples, type1 ranks 25/975, ideal grid equal-preimage proof fixtures, nested offset and authorization controls, inherited W3B1; no sampling or numerical interval realization\n',k))
