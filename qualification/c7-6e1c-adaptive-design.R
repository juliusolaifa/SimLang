args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E1C assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
src<-charToRaw(enc2utf8(paste(c("design A {"," n : ℕ₊ = [20,50]"," x : ℝ = [0,0.5]"," public(n)","}"),collapse="\n")))
coord<-list(n=list(kind="finite",values=list("20","50")),x=list(kind="interval",lower="-1",upper="1",closed=c(TRUE,FALSE)))
meaning<-"scientific parameter domain"
row<-function(n,x)list(n=n,x=x)
p<-list(producer="Explorer",metric="Score",threshold="0.5",actions=list(start=row("20","0"),lower=row("50","-0.25"),upper=row("50","0.75")),
 initial="start",below="lower",at_or_above="upper",max_epochs=4L)
run<-function(out=list(),policy=p,revision="r1",records=1024L)fn("sl_c7_adaptive_design_local")(src,profile,"e1c",revision,"A",coord,meaning,policy,out,256L,records)
outcome<-function(s,value,status="Available")list(request=s$identity$pending,status=status,value=value)
a<-run()
check(a$identity$status=="AwaitingOutcome"&&a$identity$completed_epochs==0L&&a$identity$pending$identity$epoch==1L)
check(a$identity$pending$identity$action=="start"&&a$selection$identity$distinct_count==1L)
check(!a$scientific_admission&&!a$outcome_authentication&&!a$stopping_authorized&&!a$uncertainty_authorized&&!a$global_domain_inference&&!a$runnable&&!a$dispatch_authorized)
check(identical(a,run(policy=within(p,actions<-rev(actions)))))
o1<-outcome(a,"0.49");b<-run(list(o1))
check(b$identity$pending$identity$action=="lower"&&b$identity$pending$identity$epoch==2L)
o2<-outcome(b,"0.5");c0<-run(list(o1,o2))
check(c0$identity$pending$identity$action=="upper"&&c0$identity$completed_epochs==2L)
o3<-outcome(c0,"0.5001");d<-run(list(o1,o2,o3))
check(d$identity$pending$identity$action=="upper"&&d$selection$identity$selection_count==4L&&d$selection$identity$distinct_count==3L)
o4<-outcome(d,"-2");z<-run(list(o1,o2,o3,o4))
check(z$identity$status=="BudgetExhausted"&&z$identity$completed_epochs==4L&&is.null(z$identity$pending))
check(identical(z$selection,d$selection))
# Independently derive expected exact scenario keys and policy path.
key<-function(...) {x<-enc2utf8(c(...));paste0(paste0(nchar(x,type="bytes"),":",x),collapse="")}
keys<-c(key("scenario","n","PositiveInteger","1","2","1","x","Real","0","0","0"),
 key("scenario","n","PositiveInteger","1","5","1","x","Real","-1","25","-2"),
 key("scenario","n","PositiveInteger","1","5","1","x","Real","1","75","-2"))
actual<-vapply(z$selection$identity$history,function(x)x$record$scenario_id,character(1))
check(identical(actual,keys[c(1L,2L,3L,3L)]))
check(z$selection$identity$multiplicity[[keys[[3L]]]]==2L&&z$selection$identity$distinct_count==3L)
check(identical(z$identity$history[1:2],c0$identity$history)&&identical(z$identity$history[1:3],d$identity$history))
check(identical(a$identity$pending,z$identity$history[[1L]]$record$request))
check(isTRUE(fn("sl_c7_adaptive_design_check_local")(z,src,profile,"e1c","r1","A",coord,meaning,p,list(o1,o2,o3,o4))))
# Exhaustive two-decision conditional paths versus independent threshold arithmetic.
for(v1 in c("0.49","0.5","0.51"))for(v2 in c("-1","0.50","2")){
 h1<-outcome(a,v1);s1<-run(list(h1));h2<-outcome(s1,v2);s2<-run(list(h1,h2))
 ex<-ifelse(as.numeric(c(v1,v2))<0.5,"lower","upper")
 check(identical(c(s1$identity$pending$identity$action,s2$identity$pending$identity$action),ex))
 check(identical(s2$identity$history[[1L]],s1$identity$history[[1L]]))
}
u<-outcome(b,NULL,"Unavailable");blocked<-run(list(o1,u))
check(blocked$identity$status=="BlockedUnavailable"&&is.null(blocked$identity$pending)&&blocked$selection$identity$selection_count==2L)
err(run(list(o1,u,o3)),"DESIGN_POLICY_AFTER_STOP")
err(run(list(o2)),"DESIGN_POLICY_OUTCOME")
err(run(list(o1,o1)),"DESIGN_POLICY_OUTCOME")
bad<-o1;bad$request$identity$metric<-"Other";err(run(list(bad)),"DESIGN_POLICY_OUTCOME")
bad<-o1;bad$request$identity$producer<-"Other";err(run(list(bad)),"DESIGN_POLICY_OUTCOME")
bad<-o1;bad$request$identity$scenario_id<-"other";err(run(list(bad)),"DESIGN_POLICY_OUTCOME")
bad<-o1;bad$value<-0.49;err(run(list(bad)),"DESIGN_WEIGHT_VALUE")
bad<-o1;bad$status<-"Pending";err(run(list(bad)),"DESIGN_POLICY_OUTCOME")
bad<-o1;bad$status<-"Unavailable";err(run(list(bad)),"DESIGN_POLICY_OUTCOME")
err(run(list(o1,o2,o3,o4,o4)),"DESIGN_POLICY_HISTORY")
bad<-p;bad$actions$lower$x<-"1";err(run(policy=bad),"DESIGN_DOMAIN_OUTSIDE")
bad<-p;bad$below<-"not_registered";err(run(policy=bad),"DESIGN_POLICY_ACTION")
err(run(records=3L),"DESIGN_POLICY_BUDGET")
bad<-p;bad$threshold<-"0.6";err(run(list(o1),policy=bad),"DESIGN_POLICY_OUTCOME")
err(run(list(o1),revision="r2"),"DESIGN_POLICY_OUTCOME")
bad<-z;bad$identity$history[[1L]]$record$next_action<-"upper"
err(fn("sl_c7_adaptive_design_check_local")(bad,src,profile,"e1c","r1","A",coord,meaning,p,list(o1,o2,o3,o4)),"DESIGN_REPLAY")
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E1C SCOPED NATIVE CONDITIONAL ADAPTIVE DESIGN PASS; %d focused assertions; exact deterministic policy and independent path references, prefix identity, repeated selections, blocking and terminal controls; supplied outcomes only, no authenticated scientific admission, random policy or dispatch\n",k))
