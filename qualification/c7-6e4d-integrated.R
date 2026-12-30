args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns);profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E4D assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seedstate<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seedstate();kind<-RNGkind()
src<-function(lines)charToRaw(enc2utf8(paste(c("generate G {",lines,"}"),collapse="\n")))
a<-src(c("A ~ Bernoulli(0.5)","B | A ~ Bernoulli(A)","C | B ~ PointMass(B+2)","observe(C)"))
b<-src(c("A ~ Bernoulli(0.5)","B | A ~ Bernoulli(A) : 3","C | B ~ Normal(B[1]+2,1) : 2","Y = C","observe(Y,B)"))
c0<-src(c("A ~ Normal(0,1)","B | A ~ Normal(A,1) : 2","observe(B)"))
make<-function(s,i,rev,batch)fn("sl_c7_scalar_generator_plan_local")(s,profile,"e4d",rev,"G","mixed",i,2026L,batch=batch)
tasks<-list(make(a,1L,"scalar",FALSE),make(b,2L,"batch",TRUE),make(c0,3L,"withheld",TRUE),make(b,4L,"batch",TRUE))
reg0<-fn("sl_5a_start")(fn("sl_5a_config")("e4d",2026L,14L))
reg<-Reduce(function(r,t)fn("sl_c7_scalar_generator_register_local")(r,t,profile),tasks,init=reg0)
check(length(reg$records)==11L)
check(identical(fn("sl_5a_decode")(fn("sl_5a_encode")(reg)),reg))
check(!anyDuplicated(fn("sl_5a_check")(reg)))
execute<-function(t,r=reg,stop_after=NULL)fn("sl_c7_scalar_generator_execute_local")(r,t,profile,stop_after)
rs<-lapply(tasks,execute)
check(identical(rs,rev(lapply(rev(tasks),execute))))
check(identical(before,seedstate())&&identical(kind,RNGkind()))
# Independent CMRG streams and conditional endpoint/Normal law reference.
reference<-(function(){
 ok<-RNGkind();os<-seedstate()
 on.exit({do.call(RNGkind,as.list(ok));if(is.null(os)){if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)}else assign(".Random.seed",os,.GlobalEnv)})
 RNGkind("L'Ecuyer-CMRG");set.seed(2026L);st<-get(".Random.seed",.GlobalEnv)
 out<-vector("list",11L)
 for(j in seq_along(out)){assign(".Random.seed",st,.GlobalEnv);out[[j]]<-runif(4L);st<-parallel::nextRNGStream(st)}
 out
})()
v<-function(r)fn("sl_c4_values")(r$outcome)
for(i in c(1L,2L,4L)){
 r<-rs[[i]];j<-c(0L,3L,6L,8L)[i];aa<-as.numeric(reference[[j+1L]][1L]<0.5)
 check(r$status=="ConditionalGeneratorPreview"&&v(r$records$A$result)==aa)
 check(r$records$B$sample$primitive_steps==0L&&r$records$B$sample$cursor$used==0L)
 check(identical(r$records$B$sample$start,r$records$B$sample$cursor))
 check(r$records$B$sample$start$record$slot==j+1L)
 check(identical(r$records$B$sample$law$outcome$payload$parameters$p,r$records$A$result$outcome))
 check(identical(r$records$B$result$element_exactness,rep(list(TRUE),if(i==1L)1L else 3L)))
 if(i==1L){
   check(identical(names(r$observed),"C")&&v(r$observed$C)==aa+2)
   check(r$records$C$sample$primitive_steps==0L)
 }else{
   check(identical(names(r$observed),c("Y","B"))&&identical(v(r$observed$B),rep(aa,3L)))
   u<-reference[[j+3L]];expected<-aa+2+sqrt(-2*log(u[c(1,3)]))*cos(2*pi*u[c(2,4)])
   check(max(abs(v(r$observed$Y)-expected))<1e-14)
   check(identical(r$observed$Y$element_exactness,rep(list(FALSE),2L)))
   check(r$records$C$sample$primitive_steps==4L)
 }
 check(!r$scientific_admission&&!r$authorization_granted&&!r$dispatch_authorized)
}
check(rs[[3L]]$status=="Withheld"&&length(rs[[3L]]$observed)==0L&&is.null(rs[[3L]]$records$B$sample))
# Append-only unrelated reservation leaves all original outcomes identical.
extra<-make(a,5L,"scalar",FALSE)
extended<-fn("sl_c7_scalar_generator_register_local")(reg,extra,profile)
check(length(extended$records)==14L&&fn("sl_5a_extension")(reg,extended))
check(identical(rs,lapply(tasks,function(t)execute(t,extended))))
# Integrated custody: fixed mixed cohort, reverse unit order and actual prefix retry.
cp<-fn("sl_c7_generator_custody_plan_local")(reg,tasks,profile,2L)
path<-tempfile("e4d-ledger-")
s<-fn("sl_c7_generator_custody_start_local")(path,cp,profile)
event<-function(kind,slot,retry=FALSE,reason=NULL)fn("sl_c7_generator_custody_event_local")(path,cp,profile,kind,slot,retry,reason)
for(i in 3:0){
 s<-event("begin",i)
 if(i==3L){
   prefix<-execute(tasks[[i+1L]],stop_after=2L)
   check(prefix$status=="Interrupted"&&length(prefix$observed)==0L)
   s<-event("interrupt",i,reason="controlled_stop_after_conditional_endpoint")
   s<-event("begin",i,retry=TRUE)
 }
 s<-event("finish",i)
 z<-fn("sl_c7_generator_custody_audit_local")(path,cp,profile,i)
 check(identical(z,rs[[i+1L]]))
 if(i==3L)check(identical(prefix$records,z$records[names(prefix$records)]))
}
check(identical(s$status,rep("Recorded",4L))&&identical(s$attempts,c(1L,1L,1L,2L)))
check(s$sequence==10L&&identical(s,fn("sl_c7_generator_custody_scan_local")(path,cp,profile)))
check(identical(vapply(s$terminal,function(x)x$status,character(1)),c("ConditionalGeneratorPreview","ConditionalGeneratorPreview","Withheld","ConditionalGeneratorPreview")))
check(identical(lapply(s$terminal,function(x)vapply(x$draws,function(d)d$used,integer(1))),list(c(1L,0L,0L),c(1L,0L,4L),c(2L,0L),c(1L,0L,4L))))
bad<-s$terminal[[2L]];bad$draws[[2L]]$used<-4L
err(fn("sl_c7_generator_compact_check_local")(bad,cp,1L),"GENERATOR_CONSUMPTION")
bad<-cp;bad$registry<-extended
err(fn("sl_c7_generator_custody_check_local")(bad,profile),"GENERATOR_COHORT")
unlink(path,recursive=TRUE)
# Direct frozen ordinary sampler regression; preserve old exact source bytes.
f<-file.path(root,"c2-5-reference","sampling.R")
check(digest::digest(file=f,algo="sha256",serialize=FALSE)=="d282d6b792d435d097c31c96c0c82b946b8337ed992e1bb418afed9c72e6091b")
old<-new.env(parent=ns);sys.source(f,old)
session<-fn("sl_e4_start")()
r0<-fn("sl_5a_start")(fn("sl_5a_config")("e4d-legacy",2026L,6L))
sources<-c("Normal(2,4)","Bernoulli(0)","Bernoulli(0.25)","Bernoulli(0.5)","Bernoulli(1)","PointMass(7)")
steps<-c(2L,0L,1L,1L,0L,0L)
for(i in seq_along(sources)){
 p<-fn("sl_5c_plan")(session,sources[i],profile)
 check(identical(p,old$sl_5c_plan(session,sources[i],profile))&&p$steps_per_sample==steps[i])
 a<-fn("sl_5a_address")("e4d-legacy",paste0("s",i),1L,"data","X")
 q<-fn("sl_5a_request")(a,p$contract,20L)
 r0<-fn("sl_5a_register")(r0,list(q))$registry
 cursor<-fn("sl_5b_open")(r0,a,p$contract)
 z<-fn("sl_5c_sample")(r0,cursor,p,5L,profile)
 check(identical(z,old$sl_5c_sample(r0,cursor,p,5L,profile)))
 check(identical(z,fn("sl_5c_replay")(r0,p,z,profile))&&z$primitive_steps==5L*steps[i])
}
check(identical(before,seedstate())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E4D SCOPED NATIVE INTEGRATED STOCHASTIC PASS; %d focused assertions; four mixed cohort units, conditional endpoint consumption, independent CMRG values, same-stream retry and six frozen sampler comparisons; general LC51/LC56 remain open\n",k))
