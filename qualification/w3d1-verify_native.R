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
compile<-function(s)fn('sl_w3d1_contracts')(s,profile,'wave3','r1')
verify<-function(p,s)fn('sl_w3d1_check')(p,s,profile,'wave3','r1')
p<-compile(s)
check(identical(p$source_sha256,sha(s))&&verify(p,s))
check(!p$runnable&&!p$scientific_admission&&!p$aggregation_authorized&&!p$dispatch_authorized)
check(length(p$scenarios)==12L&&p$replication$replicates==2000L&&p$replication$seed==2026L)
check(identical(vapply(p$method_specs,function(a)a$adapter,character(1)),c('stats::lm','MASS::rlm')))
check(all(vapply(p$method_specs,function(a)identical(a$columns,list('x','y'))&&a$formula=='y ~ x'&&a$coefficient=='x'&&is.null(a$runtime_version)&&a$runtime_status=='AdapterQualificationPending',logical(1))))
check(p$method_specs[[2]]$target_justification=='robust_population_target_justification_pending')
check(identical(names(p$evaluations),c('R','S','Δ','U','F')))
cat('W3D1 SOURCE TARGET, DISTRIBUTION AND PAIRED CONTRACTS\n');flush.console()
grid<-expand.grid(law=c('Normal','StudentT3'),beta=c(0,.5,1),n=c(50L,100L),KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
check(!anyDuplicated(vapply(p$scenarios,function(a)a$id,character(1))))
for(i in seq_along(p$scenarios)){
    a<-p$scenarios[[i]];r<-grid[i,]
    check(a$count==r$n&&as.double(a$design[['β']]$literal)==r$beta&&a$error_law$kind==r$law)
    check(a$error_law$mean==0L&&a$error_law$variance==if(r$law=='Normal')1L else 3L)
    check(a$error_law$fourth_moment==if(r$law=='Normal')'finite'else'infinite')
    check(identical(a$observed_type,fn('sl_c_type')('Real',list(fn('sl_c_dim')(a$count)))))
    check(a$pairing$shared_observed_data&&a$pairing$independent_design_and_error&&!a$pairing$realized)
    for(j in 1:2){
        check(fn('sl_d_role_check')(p$registry,a$roles[[j]])&&identical(a$roles[[j]]$identity,a$truth$identity))
        check(identical(a$relations[[j]],fn('sl_d_relation')(p$registry,'error',a$roles[[j]],a$truth,a$reference)))
        check(identical(a$evaluations[[j]]$ports,list(a$roles[[j]]$qualifiers$port)))
    }
    e<-a$evaluations
    check(!identical(a$roles[[1]]$qualifiers$port,a$roles[[2]]$qualifiers$port)&&identical(e[[3]]$ports,lapply(a$roles,function(a)a$qualifiers$port)))
    check(identical(vapply(e,function(v)v$operation,character(1)),c('rmse','rmse','paired_difference','mcse','failure_rate')))
    check(all(vapply(e,function(v)v$population=='eligible'&&v$declared==2000L&&is.null(v$value)&&v$status=='ContractCandidate',logical(1))))
    check(e[[3]]$functional=='sqrt(mean(left_squared_error))-sqrt(mean(right_squared_error))'&&e[[3]]$pairing=='same_unit_same_observed_dataset')
    check(identical(e[[4]]$dependencies,list(p$evaluations[[3]]))&&'finite_joint_second_moments_of_squared_errors'%in%e[[4]]$obligations)
    check(e[[4]]$applicability==if(r$law=='StudentT3')'WithholdUnlessEstimatorSpecificMomentEvidence'else'PendingEstimatorSpecificQualification')
    check(e[[5]]$failure_event=='terminal_scientific_failure_of_required_robust_port'&&identical(e[[5]]$not_failure,list('pending','interruption','reference_unavailable','unresolved')))
}
ac<-function(k,t)fn('sl_d_access')(p$policy,k,fn('sl_d_information')(p$policy,t))
for(k0 in p$methods){
    for(tok in p$observed_tokens)check(ac(k0,tok)$status=='authorized'&&!ac(k0,tok)$oracle)
    for(tok in p$private_tokens)check(ac(k0,tok)$status=='denied')
}
for(i in 1:4)check(ac(p$evaluations[[i]],p$truth_token)$status=='authorized')
check(ac(p$evaluations[[5]],p$truth_token)$status=='denied')
txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
replace<-function(a,b)charToRaw(enc2utf8(sub(a,b,txt,fixed=TRUE)))
z<-compile(replace('study RegressionComparison','study RenamedRegression'));check(!identical(z$study,p$study)&&identical(z$method_specs,p$method_specs))
z<-compile(replace('replicates = 2000','replicates = 2'));check(z$replication$replicates==2L)
for(v in list(c('StudentT(3)','StudentT(2)'),c('Normal(0, 1), StudentT(3)','Normal(0, 1), Normal(0, 1)'),c('stats::lm','stats::glm'),c('MASS::rlm','stats::lm'),c('y ~ x','y ~ x - 1'),c('data(x, y)','data(x, β)'),c('coef(fit)["x"]','coef(fit)["(Intercept)"]'),c('observe(x, y)','observe(x, ε)'),c('ε ~ D','ε ~ Normal(0, 1)'),c('β × x + ε','β × x'),c('paired_difference(R, S)','paired_difference(S, R)'),c('mcse(Δ)','mcse(R)'),c('failure_rate(Robust.β̂)','failure_rate(OLS.β̂)'),c('[50, 100]','[2, 100]'),c('replicates = 2000','replicates = 0'))){
    r<-replace(v[[1]],v[[2]]);check(!identical(r,s));err(compile(r))
}
bad<-p;bad$scenarios[[2]]$evaluations[[4]]$applicability<-'Available';err(verify(bad,s))
bad<-p;bad$method_specs[[1]]$runtime_status<-'Qualified';err(verify(bad,s))
err(fn('sl_w2g1_compile')(s,profile,'wave3','r1'))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3D1 SCOPED NATIVE REGRESSION CONTRACT PASS; %d assertions; twelve scenarios, two external adapter declarations, shared observed data, ordered eligible paired RMSE, moment applicability and terminal failure contracts, information denial and source replay; no sampling or external fitting\n',k))
