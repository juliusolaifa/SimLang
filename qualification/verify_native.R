args <- commandArgs(TRUE); stopifnot(length(args)==2L)
root<-normalizePath(args[1]); lib<-normalizePath(args[2]); library(SimLang,lib.loc=lib)
ns<-asNamespace('SimLang'); fn<-function(x)get(x,ns); profile<-fn('sl_installed_profile')()
n<-0L; check<-function(ok){stopifnot(isTRUE(ok)); n<<-n+1L}
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed(); old<-fn('sl_c_catalog')(); new<-fn('sl_w1c_catalog')(); check(length(old)==52L); check(length(new)==55L); check(identical(old,new[names(old)])); check(identical(old,fn('sl_c_catalog')()))
for(id in c('sd','quantile','interval')) {x<-fn('sl_c_lookup')(new,'call',id);check(x$id==id&&x$revision=='r1'&&x$realization=='unqualified')}
ast<-function(s)fn('sl_parse')(charToRaw(enc2utf8(s)),profile,'expression')$tree
infer<-function(s,e=list())fn('sl_w1c_infer')(ast(s),e)
typ<-fn('sl_c_type');dimn<-fn('sl_c_dim');bind<-fn('sl_c_binding')
vec<-function(k)list(X=bind(typ('Real',list(dimn(k))),authorized=TRUE))
status<-function(z,code){o<-Filter(function(x)x$code==code,z$obligations);stopifnot(length(o)==1L);o[[1L]]$status}
reject<-function(s,code,e=list()){x<-tryCatch(infer(s,e),error=function(e)e);check(inherits(x,'simlang_expression_error')&&identical(x$code,code))}
for(k in c(0L,1L,2L,3L,20L,50L,100L)) {z<-infer('sd(X)',vec(k)); check(identical(z$type,typ('NonnegativeReal')));check(status(z,'SD_MINIMUM_COUNT')==if(k>=2L)'satisfied'else'violated');check(!z$runnable)}
check(status(infer('sd(X)',vec(NULL)),'SD_MINIMUM_COUNT')=='unresolved')
reject('sd(1)','SD_SHAPE');reject('sd(X)','SD_SHAPE',list(X=bind(typ('Real',list(dimn(2),dimn(3))),authorized=TRUE)));reject('sd(X)','UNAUTHORIZED_NAME',list(X=bind(typ('Real',list(dimn(20))),authorized=FALSE)))
for(law in c('Normal(0,1)','StudentT(19)'))for(prob in c('0','1','0.5','0.975','0.000000001','-0.1','1.1')) {z<-infer(paste0('quantile(',law,',',prob,')'));check(identical(z$type,typ('Real')));check(status(z,'QUANTILE_INTERIOR_PROBABILITY')==if(prob %in% c('0.5','0.975','0.000000001'))'satisfied'else'violated');check(!z$runnable)}
check(status(infer('quantile(Normal(0,1),p)',list(p=bind(typ('Probability'),authorized=TRUE))),'QUANTILE_INTERIOR_PROBABILITY')=='unresolved')
check(any(vapply(infer('quantile(Normal(0,0),0.5)')$obligations,function(o)o$status=='violated',logical(1))))
reject('quantile(1,0.5)','QUANTILE_LAW'); reject('quantile(Poisson(2),0.5)','QUANTILE_PROFILE');reject('quantile(Normal(0,1),X)','NUMERIC_TYPE',vec(20))
for(i in -3:3)for(j in -3:3){z<-infer(sprintf('interval(%d,%d)',i,j));check(identical(z$type,fn('sl_d_set_type')(typ('Real'))));check(status(z,'INTERVAL_ORDER')==if(i<=j)'satisfied'else'violated');check(!z$runnable)}
check(status(infer('interval(a,b)',list(a=bind(typ('Real'),authorized=TRUE),b=bind(typ('Real'),authorized=TRUE))),'INTERVAL_ORDER')=='unresolved')
check(status(infer('interval(0.0000000001,1)'),'INTERVAL_ORDER')=='unresolved')
reject('interval(1,2)+1','NUMERIC_TYPE'); reject('interval(1)','ARITY')
# New operation composes with inherited arithmetic, but does not dispatch.
z<-infer('interval(mean(X)-quantile(StudentT(19),0.975)*sd(X)/sqrt(20),mean(X)+quantile(StudentT(19),0.975)*sd(X)/sqrt(20))',vec(20));check(identical(z$type,fn('sl_d_set_type')(typ('Real'))));check(status(z,'INTERVAL_ORDER')=='unresolved');check(!z$runnable)
# Inherited default catalog still refuses newly registered operations.
x<-tryCatch(fn('sl_c_infer')(ast('sd(X)'),vec(20)),error=function(e)e);check(inherits(x,'simlang_expression_error')&&x$code=='UNKNOWN_OPERATION')
check(identical(fn('sl_c_infer')(ast('mean(X)'),vec(20)),infer('mean(X)',vec(20))))
# Existing study gate remains blocked; do not replace the W1B semantics yet.
z<-fn('sl_w1b_ir')(sl_read(file.path(root,'NormalMean.study.siml')),profile,'wave1','r1');check(!z$runnable&&!z$dispatch_authorized&&z$gate$status=='blocked')
check(identical(before,seed()));cat('W1C1 SCOPED NATIVE OPERATION CONTRACT PASS;',n,'assertions; no numerical realization or scientific execution\n')
