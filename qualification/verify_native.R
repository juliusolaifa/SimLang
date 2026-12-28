args <- commandArgs(TRUE); stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace('SimLang'); f<-get('sl_w1b_ir',ns); check_ir<-get('sl_w1b_ir_check',ns); profile<-get('sl_installed_profile',ns)()
src<-sl_read(file.path(root,'NormalMean.study.siml')); txt<-rawToChar(src)
run<-function(source=src,rev='r1')f(source,profile,'wave1',rev)
n<-0L; check<-function(ok){stopifnot(isTRUE(ok));n<<-n+1L}
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed(); p<-run();check(!p$runnable&&!p$dispatch_authorized&&p$gate$status=='blocked')
check(length(p$ir$B$M)==2L);check(length(p$ir$B$E)==5L);check(length(p$scenarios)==6L)
check(isTRUE(get('sl_reg_check',ns)(p$ir$rho)));check(isTRUE(check_ir(p,src,profile,'wave1','r1')))
ids<-vapply(p$requirements,function(r)r$id,character(1));check(!anyDuplicated(ids));check(length(p$gate$blockers)>0L)
for(sc in p$scenarios){
 check(identical(sc$id,sc$target$scope$scenario));check(length(sc$ports)==2L)
 for(m in sc$ports){check(length(m)==2L);for(o in m){check(identical(o$target_instance,sc$target));check(o$admission=='not_established')}}
 check(!identical(sc$ports[[1]][[1]]$port,sc$ports[[2]][[1]]$port))
}
for(e in p$semantic$structure$evaluations) check(identical(get('sl_reg_get',ns)(p$ir$rho,e$key)$key,e$key))
check(length(Filter(function(r)r$predicate$code=='CONFIDENCE_PROCEDURE_PENDING',p$requirements))==12L)
check(length(Filter(function(r)r$predicate$code=='OUTCOME_ADMISSION_PENDING',p$requirements))==24L)
check(length(Filter(function(r)r$predicate$code=='EVALUATION_APPLICABILITY_PENDING',p$requirements))==30L)
check(all(c('sd','quantile','interval') %in% vapply(Filter(function(r)r$predicate$code=='OPERATION_CONTRACT_PENDING',p$requirements),function(r)r$predicate$detail$operation,character(1))))
reject<-function(q,source=src,rev='r1'){e<-tryCatch(check_ir(q,source,profile,'wave1',rev),error=function(e)e);check(inherits(e,'simlang_w1b_error')&&identical(e$code,'IR_REPLAY'))}
q<-p;q$runnable<-TRUE;reject(q);q<-p;q$requirements<-q$requirements[-1L];reject(q);q<-p;q$gate$status<-'pass';reject(q);q<-p;q$scenarios[[1]]$ports[[1]][[1]]$target_instance<-p$scenarios[[2]]$target;reject(q)
reject(p,rev='r2');check(!identical(run(rev='r2')$ir$s,p$ir$s))
# Renamed method and all references must resolve, without special names.
renamed<-charToRaw(enc2utf8(gsub('NormalApprox','Alternative',txt,fixed=TRUE)))
q<-run(renamed);check('Alternative' %in% names(q$scenarios[[1]]$ports));reject(p,renamed)
check(identical(before,seed()));cat('W1B3 SCOPED NATIVE INTEGRATED STATIC PASS;',n,'assertions; no scientific execution\n')
