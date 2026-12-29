args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave3','SupportRecovery.study.siml'))
sr<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='SupportRecovery'&sr$kind=='study']))
compile<-function(s)fn('sl_w3c1_contracts')(s,profile,'wave3','r1')
verify<-function(p,s)fn('sl_w3c1_check')(p,s,profile,'wave3','r1')
p<-compile(s)
check(identical(p$source_sha256,sha(s))&&verify(p,s))
check(!p$runnable&&!p$scientific_admission&&!p$aggregation_authorized&&!p$dispatch_authorized)
check(length(p$scenarios)==4L&&p$replication$replicates==2000L&&p$replication$seed==2026L)
check(identical(p$observed,list('X','y'))&&identical(p$private,list('β','ε')))
check(identical(p$spec$sparse$indices,list(1L,2L))&&p$spec$selection$count==2L)
check(p$spec$selection$tie_policy=='pending_explicit_qualification'&&p$spec$selection$realization=='pending')
check(p$spec$loss$contribution=='symmetric_difference_cardinality'&&p$spec$loss$functional=='expectation')
ac<-function(tok,consumer=p$method)fn('sl_d_access')(p$policy,consumer,fn('sl_d_information')(p$policy,tok))
for(tok in p$observed_tokens){check(ac(tok)$status=='authorized');check(ac(tok,p$evaluation)$status=='authorized')}
check(ac(p$truth_token)$status=='denied'&&ac(p$error_token)$status=='denied')
check(ac(p$truth_token,p$evaluation)$status=='authorized'&&!ac(p$truth_token,p$evaluation)$oracle)
grid<-expand.grid(p=c(20L,100L),n=c(50L,100L),KEEP.OUT.ATTRS=FALSE)
settype<-fn('sl_d_set_type')(fn('sl_c_type')('PositiveInteger'))
for(i in seq_along(p$scenarios)){
    a<-p$scenarios[[i]]
    check(a$n==grid$n[i]&&a$p==grid$p[i])
    check(identical(a$design_type,fn('sl_c_type')('Real',list(fn('sl_c_dim')(a$n),fn('sl_c_dim')(a$p)))))
    check(identical(a$response_type,fn('sl_c_type')('Real',list(fn('sl_c_dim')(a$n))))&&identical(a$score_type,fn('sl_c_type')('Real',list(fn('sl_c_dim')(a$p)))))
    check(identical(a$role$carrier,settype)&&identical(a$truth$carrier,settype)&&identical(a$role$identity,a$truth$identity))
    check(fn('sl_d_role_check')(p$registry,a$role)&&fn('sl_d_role_check')(p$registry,a$truth))
    check(a$relation$operation=='support_loss'&&a$relation$result_role=='SupportLoss'&&identical(a$reference_indices,list(1L,2L)))
    check(a$evaluation$declared==2000L&&a$evaluation$population=='eligible'&&is.null(a$evaluation$value))
    err(fn('sl_d_relation')(p$registry,'error',a$role,a$truth,a$reference))
    err(fn('sl_d_role')(p$registry,'Estimate',a$role$identity,fn('sl_c_type')('Real'),a$role$qualifiers))
    err(fn('sl_d_role')(p$registry,'Truth',a$truth$identity,fn('sl_d_set_type')(fn('sl_c_type')('Real'))))
}
check(any(vapply(p$scenarios,function(a)a$p>=a$n,logical(1))))
a<-p$scenarios[[1]];b<-p$scenarios[[2]]
err(fn('sl_d_relation')(p$registry,'support_loss',a$role,b$truth,b$reference))
txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
replace<-function(a,b)charToRaw(enc2utf8(sub(a,b,txt,fixed=TRUE)))
z<-compile(replace('study SupportRecovery','study RenamedScreen'));check(!identical(z$study,p$study)&&identical(z$spec,p$spec))
z<-compile(replace('replicates = 2000','replicates = 2'));check(z$replication$replicates==2L)
z<-compile(replace('indices = [1, 2]','indices = [2, 3]'));check(identical(z$scenarios[[1]]$reference_indices,list(2L,3L)))
for(v in list(c('indices = [1, 2]','indices = [1, 1]'),c('indices = [1, 2]','indices = [1, 101]'),c('indices = [1, 2]','indices = [0, 2]'),c('values = [1, -1]','values = [1, 0]'),c('identity(p)','zero(p)'),c('Normal(0, 1)','Normal(1, 1)'),c('observe(X, y)','observe(X, β)'),c('X @ β + ε','X @ β'),c('nonzero_indices(β)','nonzero_indices(y)'),c('transpose(X) @ y','transpose(X) @ β'),c('count = 2','count = 101'),c('Set(ℕ₊)','Set(ℝ)'),c('support_loss(MarginalScreen.S)','rmse(MarginalScreen.S)'),c('replicates = 2000','replicates = 0'))){
    r<-replace(v[[1]],v[[2]]);check(!identical(r,s));err(compile(r))
}
bad<-p;bad$scenarios[[1]]$reference_indices<-list(1L,3L);err(verify(bad,s))
bad<-p;bad$spec$selection$tie_policy<-'arbitrary';err(verify(bad,s))
# Scalar role and relation regression; previously qualified W3B1 test suite.
cat('W3C1 INHERITED W3B1 SCALAR ROLE REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w3b1-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3C1 SCOPED NATIVE STRUCTURED SUPPORT CONTRACT PASS; %d assertions; four scenarios, finite index-set Estimate and Truth, shape and target alignment, private truth refusal, source mutation controls and inherited scalar regression; no sampling or screening realization\n',k))
