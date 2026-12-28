args <- commandArgs(TRUE)
stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace('SimLang'); sem<-get('sl_w1b_semantics',ns); profile<-get('sl_installed_profile',ns)()
text<-rawToChar(sl_read(file.path(root,'NormalMean.study.siml')))
run<-function(s=text,rev='r1')sem(charToRaw(enc2utf8(s)),profile,'wave1',rev)
mut<-function(a,b){stopifnot(grepl(a,text,fixed=TRUE));sub(a,b,text,fixed=TRUE)}
count<-0L;check<-function(ok){stopifnot(isTRUE(ok));count<<-count+1L}
reject<-function(s,code){e<-tryCatch(run(s),error=function(e)e);check(inherits(e,'error')&&identical(e$code,code))}
seed_before<-if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
p<-run();check(!p$runnable&&!p$dispatch_authorized);check(length(p$scenarios)==6L)
check(identical(p$replication,list(seed=2026L,replicates=2000L,scope='per_scenario',policy='fixed')))
check(length(unique(vapply(p$scenarios,function(s)s$id,character(1))))==6L)
check(identical(vapply(p$scenarios,function(s)s$draw$count,integer(1)),rep(c(20L,50L,100L),each=2L)))
for(s in p$scenarios){
 check(s$draw$type$dimensions[[1]]$value==s$draw$count)
 check(s$draw$law$type$law=='Normal')
 for(m in s$methods){
  check(m$locals$m$type$domain=='Real');check(m$locals$s$status=='unresolved'&&is.null(m$locals$s$type))
  check(m$locals$c$status=='unresolved'&&is.null(m$locals$c$type))
  check(m$outputs[[1]]$expression$type$domain=='Real');check(m$outputs[[2]]$expression$status=='unresolved')
  check(all(vapply(m$outputs,function(o)o$admission=='not_established',logical(1))))
  check(any(vapply(m$outputs[[2]]$expression$pending,function(o)o$operation=='interval',logical(1))))
 }
}
check(p$evaluations[[2]]$result_type$domain=='Probability');check(p$evaluations[[4]]$result_type$domain=='Real');check(p$evaluations$U$result_type$domain=='NonnegativeReal')
check(all(vapply(p$evaluations,function(e)e$applicability=='unresolved',logical(1))))
reject(mut('[20, 50, 100]','[0, 50, 100]'),'FACTOR_DOMAIN')
reject(mut('[20, 50, 100]','[20, 20, 100]'),'FACTOR_DUPLICATE')
reject(mut('σ : ℝ₊ = 2','σ : ℝ₊ = -2'),'FACTOR_DOMAIN')
reject(mut('center : ℝ = μ','center : ℕ₊ = μ'),'TARGET_TYPE')
reject(mut('replicates = 2000','replicates = 0'),'INTEGER_PROFILE')
reject(mut('seed = 2026','seed = -1'),'INTEGER_PROFILE')
reject(mut('m = mean(X)','m = μ'),'REFERENCE_REFUSAL')
reject(mut('m = mean(X)','m = X'),'ESTIMATE_TYPE')
reject(mut('paired_difference(C₁, C₂)','paired_difference(R, C₂)'),'EVALUATION_TYPE')
reject(mut('mcse(Δ)','mcse(R)'),'EVALUATION_TYPE')
q<-run(mut('[20, 50, 100]','[3, 7]'));check(length(q$scenarios)==4L);check(identical(vapply(q$scenarios,function(s)s$draw$count,integer(1)),c(3L,3L,7L,7L)))
check(identical(seed_before,if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL))
cat('W1B2 SCOPED NATIVE SEMANTIC PASS;',count,'assertions; no scientific execution\n')
