args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave3','QuadraticOptimization.study.siml'))
sr<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='QuadraticOptimization'&sr$kind=='study']))
compile<-function(s)fn('sl_w3b1_contracts')(s,profile,'wave3','r1')
verify<-function(p,s)fn('sl_w3b1_check')(p,s,profile,'wave3','r1')
p<-compile(s)
check(identical(p$source_sha256,sha(s))&&verify(p,s))
check(!p$runnable&&!p$scientific_admission&&!p$aggregation_authorized&&!p$dispatch_authorized)
check(length(p$scenarios)==6L&&p$replication$replicates==2000L&&p$replication$seed==2026L)
check(p$objective$operation=='sum_squared_error'&&p$objective$observed=='X'&&p$objective$binder=='t')
check(identical(p$objective$result_type,fn('sl_c_type')('NonnegativeReal')))
check(p$minimizer$operation=='argmin'&&identical(p$minimizer$domain,fn('sl_c_type')('Real'))&&identical(p$minimizer$carrier,fn('sl_d_set_type')(fn('sl_c_type')('Real'))))
check(p$minimizer$mathematical_cardinality==1L&&p$minimizer$numerical_realization=='pending')
check(p$selection$operation=='select_unique'&&identical(p$selection$input_type,p$minimizer$carrier)&&identical(p$selection$result_type,fn('sl_c_type')('Real')))
ac<-function(tok)fn('sl_d_access')(p$policy,p$method,fn('sl_d_information')(p$policy,tok))
check(ac(p$observed_token)$status=='authorized')
check(ac(p$truth_token)$status!='authorized')
design<-expand.grid(mu=c(0,1),n=c(20L,50L,100L))
for(i in seq_along(p$scenarios)){
    a<-p$scenarios[[i]]
    check(a$count==design$n[i]&&as.double(a$design[['μ']]$literal)==design$mu[i])
    check(identical(a$observed_type,fn('sl_c_type')('Real',list(fn('sl_c_dim')(a$count)))))
    check(a$objective_obligation$positive_extent==a$count&&a$objective_obligation$mathematical_singleton&&is.null(a$objective_obligation$represented_minimizer))
    check(identical(a$role$identity,a$truth$identity)&&identical(a$evaluation$target,a$role$identity)&&identical(a$evaluation$port,a$role$qualifiers$port))
    check(a$evaluation$operation=='rmse'&&a$evaluation$population=='eligible'&&a$evaluation$declared==2000L&&is.null(a$evaluation$value))
    # Independent exact-integer quadratic identity, not numerical realization.
    x<-seq_len(a$count);t<-sum(x)/length(x)+2
    check(sum((x-t)^2)==sum((x-mean(x))^2)+a$count*(t-mean(x))^2)
    check(sum((x-t)^2)>sum((x-mean(x))^2))
}
txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
replace<-function(a,b)charToRaw(enc2utf8(sub(a,b,txt,fixed=TRUE)))
r<-replace('study QuadraticOptimization','study RenamedQuadratic')
z<-compile(r);check(!identical(z$study,p$study)&&identical(z$objective,p$objective)&&identical(z$minimizer,p$minimizer))
r<-replace('replicates = 2000','replicates = 2')
z<-compile(r);check(z$replication$replicates==2L&&all(vapply(z$scenarios,function(a)a$evaluation$declared==2L,logical(1))))
r<-replace('over = t','over = u');err(compile(r))
for(v in list(c('argmin(','argmax('),c('sum_squared_error(X, t)','sum_squared_error(X, μ)'),c('sum_squared_error(X, t)','sum_squared_error(t, X)'),c('domain = ℝ','domain = ℝ₊'),c('select_unique(A)','mean(X)'),c('select_unique(A)','select_unique(μ)'),c('Estimate(center)','Estimate(μ)'),c('rmse(LeastSquares.μ̂)','coverage(LeastSquares.μ̂)'),c('[20, 50, 100]','[0, 50, 100]'),c('public(n)','public(n, μ)'),c('σ²','σ'),c('replicates = 2000','replicates = 0'))){
    r<-replace(v[[1]],v[[2]]);check(!identical(r,s));err(compile(r))
}
bad<-p;bad$minimizer$mathematical_cardinality<-2L;err(verify(bad,s))
bad<-p;bad$scenarios[[1]]$evaluation$declared<-1L;err(verify(bad,s))
err(verify(p,replace('seed = 2026','seed = 2027')))
err(fn('sl_w2g1_compile')(s,profile,'wave3','r1'))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3B1 SCOPED NATIVE QUADRATIC CONTRACT PASS; %d assertions; six scenarios, analytical singleton obligation, aligned source targets and RMSE, private truth refusal, mutation controls; no numerical realization or execution\n',k))
