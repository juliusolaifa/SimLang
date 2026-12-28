args <- commandArgs(TRUE)
stopifnot(length(args)==2L)
root <- normalizePath(args[1]); lib <- normalizePath(args[2])
library(SimLang,lib.loc=lib)
ns <- asNamespace('SimLang'); plan <- get('sl_w1b_structure',ns); profile <- get('sl_installed_profile',ns)()
source <- sl_read(file.path(root,'NormalMean.study.siml')); text <- rawToChar(source)
count <- 0L
check <- function(ok) {stopifnot(isTRUE(ok)); count <<- count+1L}
run <- function(s=text, rev='r1')plan(charToRaw(enc2utf8(s)),profile,'wave1',rev)
mut <- function(old,new) {stopifnot(grepl(old,text,fixed=TRUE)); sub(old,new,text,fixed=TRUE)}
reject <- function(s,code) {e<-tryCatch(run(s),error=function(e)e);check(inherits(e,'simlang_w1b_error')&&identical(e$code,code))}
seed_before <- if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv) else NULL
p<-run();check(!p$runnable&&!p$dispatch_authorized);check(identical(names(p$methods),c('Student','NormalApprox')))
a<-p$methods$Student;b<-p$methods$NormalApprox
check(identical(names(a$locals),c('m','s','c'))&&identical(names(b$locals),names(a$locals)))
check(length(a$outputs)==2L&&length(b$outputs)==2L)
check(!identical(a$locals$m$node,b$locals$m$node));check(!identical(a$key,b$key))
check(identical(a$outputs[[2]]$target,b$outputs[[2]]$target));check(!identical(a$outputs[[2]]$port,b$outputs[[2]]$port))
check(identical(a$outputs[[2]]$role,'ConfidenceSet'));check(identical(a$outputs[[1]]$role,'Estimate'))
check(identical(p$evaluations$R$operands[[1]],a$outputs[[1]]$port));check(identical(p$evaluations[[2]]$operands[[1]],a$outputs[[2]]$port));check(identical(p$evaluations[[3]]$operands[[1]],b$outputs[[2]]$port))
check(identical(p$evaluations[[4]]$operands,list(p$evaluations[[2]]$key,p$evaluations[[3]]$key)));check(identical(p$evaluations$U$operands,list(p$evaluations[[4]]$key)))
check(identical(unlist(p$evaluation_order,use.names=FALSE),names(p$evaluations)))
check(length(a$locals$s$references$issues)==1L);check(length(a$locals$c$references$issues)==1L);check(length(a$outputs[[2]]$references$issues)==1L)
check(!identical(run(rev='r2')$methods$Student$key,a$key))
# Rename a method and its qualified references, preserving scientific graph shape.
q<-run(gsub('Student.', 'Alternative.',sub('method Student {','method Alternative {',text,fixed=TRUE),fixed=TRUE))
check(identical(names(q$methods),c('Alternative','NormalApprox')))
check(identical(q$evaluations$R$operands[[1]],q$methods$Alternative$outputs[[1]]$port))
reject(mut('m = mean(X)','m = mean(μ)'),'REFERENCE_REFUSAL')
reject(mut('m = mean(X)','m = mean(σ)'),'REFERENCE_REFUSAL')
reject(mut('m = mean(X)','m = center'),'REFERENCE_REFUSAL')
reject(mut('m = mean(X)','m = s'),'REFERENCE_REFUSAL')
reject(mut('m = mean(X)','m = NormalApprox.m'),'REFERENCE_REFUSAL')
reject(mut('s = sd(X)','s = sd(X, X)'),'CALL_SHAPE')
reject(mut('s = sd(X)','s = mystery(X)'),'REFERENCE_REFUSAL')
reject(mut('s = sd(X)','m = sd(X)'),'METHOD_SCOPE')
reject(mut('Estimate(center)','Estimate(other)'),'TARGET_ALIGNMENT')
reject(mut('rmse(Student.μ̂)','rmse(Student.C)'),'PORT_ROLE')
reject(mut('rmse(Student.μ̂)','rmse(Student.m)'),'PORT_ROLE')
reject(mut('coverage(Student.C)','coverage(Missing.C)'),'PORT_ROLE')
reject(mut('mcse(Δ)','mcse(U)'),'EVALUATION_CYCLE')
reject(mut('mcse(Δ)','mcse(Missing)'),'EVALUATION_REFERENCE')
reject(mut('public(n)','public(n, μ)'),'TARGET_SCOPE')
# A later named evaluation may be referenced; order derives from dependencies.
lines<-strsplit(text,'\n',fixed=TRUE)[[1]]; j<-grep('U = mcse',lines,fixed=TRUE); k<-grep('Δ = paired_difference',lines,fixed=TRUE); lines[c(j,k)]<-lines[c(k,j)]
q<-run(paste(lines,collapse='\n'));check(match('U',unlist(q$evaluation_order))>match('Δ',unlist(q$evaluation_order)))
# Execute/report declarations are outside this profile and must not be ignored.
reject(paste(text,rawToChar(sl_read(file.path(root,'NormalMean.execute.siml'))),sep='\n'),'MODULE_SCOPE')
check(identical(seed_before,if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv) else NULL))
cat('W1B1 SCOPED NATIVE STRUCTURAL PASS;',count,'assertions; no scientific execution\n')
