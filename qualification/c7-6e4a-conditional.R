args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E4A assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seedstate<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seedstate();kind<-RNGkind()
raw<-function(s)charToRaw(enc2utf8(s))
make<-function(lines)paste(c("generate G {",lines,"}"),collapse="\n")
src<-make(c("A ~ Bernoulli(0.5)","b = A + 2","B | A ~ PointMass(b)","C | B ~ Normal(B,1)","observe(B,C)"))
plan<-function(s=src,i=1L,rev="r1")fn("sl_c7_scalar_generator_plan_local")(raw(s),profile,"e4a",rev,"G","fixture",i,2026L)
reg0<-fn("sl_5a_start")(fn("sl_5a_config")("e4a",2026L,40L))
register<-function(reg,t)fn("sl_c7_scalar_generator_register_local")(reg,t,profile)
execute<-function(reg,t)fn("sl_c7_scalar_generator_execute_local")(reg,t,profile)
replay<-function(reg,r)fn("sl_c7_scalar_generator_replay_local")(reg,r,profile)
tasks<-lapply(1:6,function(i)plan(i=i))
reg<-Reduce(register,tasks,init=reg0)
check(length(reg$records)==18L)
check(identical(reg,register(reg,tasks[[1L]])))
receipts<-lapply(tasks,function(t)execute(reg,t))
check(identical(before,seedstate())&&identical(kind,RNGkind()))
# Independent base R stream allocation and Box-Muller computation.
reference<-local({
 oldkind<-RNGkind();oldseed<-seedstate()
 on.exit({do.call(RNGkind,as.list(oldkind));if(is.null(oldseed)){if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)}else assign(".Random.seed",oldseed,.GlobalEnv)})
 RNGkind("L'Ecuyer-CMRG");set.seed(2026L);s<-get(".Random.seed",.GlobalEnv)
 stream<-vector("list",18L)
 for(j in seq_along(stream)){
   assign(".Random.seed",s,.GlobalEnv);stream[[j]]<-runif(2L);s<-parallel::nextRNGStream(s)
 }
 stream
})
v<-function(r)fn("sl_c4_items")(r$outcome)[[1L]]
for(i in 1:6){
 t<-tasks[[i]];r<-receipts[[i]];a<-r$records$A;b<-r$records$B;c0<-r$records$C
 check(identical(t$generator$draws$B$parents,"A")&&identical(t$generator$draws$C$parents,"B"))
 check(identical(names(t$requests),c("A","B","C")))
 check(r$status=="ConditionalGeneratorPreview"&&identical(names(r$observed),c("B","C")))
 check(!r$scientific_admission&&!r$authorization_granted&&!r$dispatch_authorized)
 j<-3L*(i-1L);aa<-as.numeric(reference[[j+1L]][1L]<0.5);bb<-aa+2
 u<-reference[[j+3L]];cc<-bb+sqrt(-2*log(u[1L]))*cos(2*pi*u[2L])
 check(v(a$result)==aa&&v(b$result)==bb&&abs(v(c0$result)-cc)<1e-14)
 check(a$sample$primitive_steps==1L&&b$sample$primitive_steps==0L&&c0$sample$primitive_steps==2L)
 check(identical(a$result$element_exactness,list(TRUE))&&identical(b$result$element_exactness,list(TRUE))&&identical(c0$result$element_exactness,list(FALSE)))
 check(v(r$records$b$result)==bb)
 check(identical(c0$sample$law$outcome$payload$parameters$mean,b$result$outcome))
 check(c0$realized_law_contract!=c0$allocation$contract)
 check(identical(r,replay(reg,r)))
}
check(length(unique(vapply(receipts,function(r)v(r$records$A$result),numeric(1))))==2L)
check(identical(receipts,rev(lapply(rev(tasks),function(t)execute(reg,t)))))
err(execute(reg0,tasks[[1L]]),"UNREGISTERED")
bad<-tasks[[1L]];bad$requests$A$budget<-2L;err(execute(reg,bad),"STOCHASTIC_TASK")
bad<-receipts[[1L]];bad$records$B$sample$primitive_steps<-1L;err(replay(reg,bad),"STOCHASTIC_REPLAY")
bad<-receipts[[1L]];bad$observed$A<-bad$records$A$result;err(replay(reg,bad),"STOCHASTIC_REPLAY")
err(register(reg,plan(paste0(src,"\n"))),"ADDRESS_CONFLICT")
err(plan(make(c("A ~ Bernoulli(0.5)","B | A ~ Normal(0,1)","observe(B)"))),"GENERATOR_PARENTS")
err(plan(make(c("A ~ Normal(0,1) : 2","B ~ Normal(0,1)","observe(A,B)"))),"STOCHASTIC_PROFILE")
err(plan(make(c("A ~ Poisson(2)","B ~ Normal(0,1)","observe(A,B)"))),"STOCHASTIC_PROFILE")
# A rounded stochastic parent must not be reclassified as exact.
s2<-make(c("A ~ Normal(0,1)","B | A ~ Normal(A,1)","C ~ Normal(0,1)","observe(B,C)"))
t2<-plan(s2,rev="r2");r2<-execute(register(reg0,t2),t2)
check(r2$status=="Withheld"&&r2$records$A$status=="Available"&&r2$records$B$status=="Unavailable"&&r2$records$C$status=="Blocked")
check(is.null(r2$records$B$sample)&&is.null(r2$records$C$sample)&&length(r2$observed)==0L)
check(identical(before,seedstate())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E4A SCOPED NATIVE CONDITIONAL SCALAR GENERATOR PASS; %d focused assertions; independent CMRG/conditional parameter/sample references, exact represented parents, withheld approximate law, replay and allocation controls; no general scientific admission\n",k))
