args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
src<-lapply(c('ExtensionBase','ExtensionNext'),function(n)sl_read(file.path(root,'wave5',paste0(n,'.study.siml'))))
plan<-function(a=src[[1]],b=src[[2]])fn('sl_w5b2_plan')(a,b,profile,'wave5','r1','r2')
mutate<-function(s,x,y){t<-rawToChar(s);Encoding(t)<-'UTF-8';charToRaw(enc2utf8(sub(x,y,t,fixed=TRUE)))}
p<-plan();h<-p$identity;ids<-names(h$rows)
cat('W5B2 FULL ALLOCATION ORACLE\n');flush.console()
# Independent literal slot oracle, not an invocation of the planner.
expected<-list(c(0:1999,4000:4999),c(2000:3999,5000:5999),6000:8999)
check(identical(unname(lapply(h$rows,function(r)r$slots)),expected))
check(h$origin_units==4000L&&h$destination_units==9000L&&h$allocated_units==9000L)
check(identical(h$config,fn('sl_5a_config')('wave5',2026L,24000L)))
check(!p$reuse_authorized&&!p$scientific_admission&&!p$dispatch_authorized&&!p$state_realized)
check(identical(p$plan_id,fn('sl_w1e4_hash')(h)))
task<-function(p,i,j)fn('sl_w5b2_task_local')(p,names(p$identity$rows)[[i]],j)
origin<-fn('sl_w5b2_origin_local')
for(i in 1:3)for(j in c(1L,2000L,2001L,3000L)){
    t<-task(p,i,j);r<-t$identity$allocation_record
    check(identical(r$slot,expected[[i]][[j]])&&!t$reuse_authorized&&!t$dispatch_authorized)
    if(i<=2L&&j<=2000L)check(identical(r,origin(p,r$slot)))
    else check(identical(r$request$address$scenario,ids[[i]])&&identical(r$request$address$replicate,j))
    check(r$request$budget==c(40L,100L,200L)[[i]])
}
check(identical(before,seed())&&identical(kind,RNGkind()))
# Native R stream jump oracle at every boundary, with ambient state restored.
local({
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(before)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',before,.GlobalEnv)})
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);s<-get('.Random.seed',.GlobalEnv)
    targets<-c(0L,1999L,2000L,3999L,4000L,4999L,5000L,5999L,6000L,8999L)
    for(i in 0:8999){
        if(i %in% targets){
            v<-as.double(s[-1L]);v[v<0]<-v[v<0]+4294967296
            check(identical(v,fn('sl_5b_jump')(fn('sl_5b_master')(2026L),i,0L)))
        }
        if(i<8999L)s<-parallel::nextRNGStream(s)
    }
})
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W5B2 APPEND-ONLY REGISTRY AND MUTATION CONTROLS\n');flush.console()
# Small source-derived roster validates actual I5A register/extension/wire.
a<-mutate(src[[1]],'replicates = 2000','replicates = 2')
b<-mutate(src[[2]],'replicates = 3000','replicates = 3')
q<-plan(a,b);g<-q$identity
reg<-fn('sl_5a_start')(g$config)
reg<-fn('sl_5a_register')(reg,lapply(0:3,function(i)origin(q,i)$request))$registry
old<-reg
new<-list(task(q,1,3L),task(q,2,3L),task(q,3,1L),task(q,3,2L),task(q,3,3L))
reg<-fn('sl_5a_register')(reg,lapply(new,function(t)t$identity$allocation_record$request))$registry
check(fn('sl_5a_extension')(old,reg)&&length(reg$records)==9L)
for(t in new)check(identical(reg$records[[t$identity$allocation_record$slot+1L]],t$identity$allocation_record))
check(identical(fn('sl_5a_decode')(fn('sl_5a_encode')(reg)),reg))
for(i in 1:4)check(identical(fn('sl_5b_at')(old$config,old$records[[i]],0L),fn('sl_5b_at')(reg$config,reg$records[[i]],0L)))
r<-plan(a,mutate(b,'[20, 50, 100]','[100, 50, 20]'))
check(identical(unname(lapply(r$identity$rows,function(x)x$slots)),list(4:6,c(2:3,7L),c(0:1,8L))))
r<-plan(a,mutate(b,'replicates = 3','replicates = 1'))
check(identical(unname(lapply(r$identity$rows,function(x)x$slots)),list(0L,2L,4L))&&r$identity$allocated_units==5L)
r<-plan(a,mutate(b,'σ : ℝ₊ = 2','σ : ℝ₊ = 3'))
check(identical(unlist(lapply(r$identity$rows,function(x)x$slots),use.names=FALSE),4:12))
err(plan(a,mutate(b,'seed = 2026','seed = 2027')))
bad<-q;bad$identity$rows[[1]]$slots[1]<-1L;bad$plan_id<-fn('sl_w1e4_hash')(bad$identity)
err(fn('sl_w5b2_check')(bad,a,b,profile,'wave5','r1','r2'))
err(task(q,1,4L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W5B2 SCOPED NATIVE ALLOCATION COMPATIBILITY PASS; %d assertions; 9000 prospective slots, 4000 preserved, 5000 appended; independent R stream boundaries and small actual I5A extension; no data reuse, receipt qualification or dispatch\n',k))
