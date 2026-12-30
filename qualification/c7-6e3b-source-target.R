args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E3B assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
raw<-function(s)charToRaw(enc2utf8(s))
fixture<-function(p="[2,3]",targets=c("v : ℝ(p) = zero(p)","w : ℝ(2) = vector([1,-2])","C : PSD(2) = matrix([[1,1],[1,1]])","B : ℝ(2,3) = matrix([[1,2,3],[4,5,6]])"))
paste(c("generate G {","input n : ℕ₊","input mu : ℝ","X ~ Normal(mu,1) : n","observe(X)","}",
"method M {","input n : ℕ₊","input X : ℝ(n)","target T : ℝ","output est : Estimate(T) = mean(X)","}",
"study S {",'aims { "Structured target source identity." }',"design {","n : ℕ₊ = 20","mu : ℝ = [0,1]",paste0("p : ℕ₊ = ",p),"public(n,p)","}",
"generate = G(n=context.n,mu=context.mu)","targets {","center : ℝ = mu",targets,"}",
"method A = M(n=context.n,X=observed.X,T=targets.center)","evaluate { rmse(A.est) }","replication {","seed = 2026","replicates = 2","}","}"),collapse="\n")
src<-fixture();run<-function(s=src,rev="r1",budget=4096L)fn("sl_c7_structured_targets_local")(raw(s),profile,"e3b",rev,"S",256L,budget)
z<-run();reg<-z$registry
check(length(z$scenarios)==4L&&length(z$target_contracts)==5L)
check(isTRUE(fn("sl_reg_check")(reg)))
check(!z$scientific_ir&&!z$scientific_admission&&!z$runnable&&!z$dispatch_authorized)
findtarget<-function(n){q<-Filter(function(t)identical(t$syntax$payload$name,n),z$target_contracts);stopifnot(length(q)==1L);names(q)[1L]}
v<-findtarget("v");w<-findtarget("w");C<-findtarget("C");B<-findtarget("B")
t<-z$target_contracts[[v]]$contract
check(t$carrier$dimensions[[1L]]$status=="unresolved"&&identical(t$carrier$dimensions[[1L]]$dependencies,list("p")))
check(identical(names(t$context_schema),"p"))
for(sid in names(z$scenarios)){
 s<-z$scenarios[[sid]];row<-z$inputs$design$assignments[[sid]];p<-as.integer(as.numeric(row$p$literal))
 a<-s[[v]]
 check(identical(a$identity$scope$scenario,sid)&&identical(names(a$identity$context),"p"))
 check(identical(a$carrier$dimensions[[1L]]$value,p))
 check(identical(a$represented$value$shape,list(p))&&length(a$represented$value$items)==p)
 check(all(vapply(a$represented$value$items,function(x)x$exact$sign==0L,logical(1))))
 for(n in c(v,w,C,B)){
    b<-s[[n]];check(isTRUE(fn("sl_d_role_check")(reg,b$truth)))
    check(identical(b$truth$identity,b$reference$identity)&&b$reference$admission=="unverified"&&!b$reference_admitted)
    check(b$represented$status=="RepresentedCandidate"&&!b$represented$scientific_admission)
 }
 values<-function(b)vapply(b$represented$value$items,function(x)as.numeric(x$literal),numeric(1))
 check(identical(values(s[[w]]),c(1,-2)))
 check(identical(s[[C]]$represented$value$shape,list(2L,2L))&&identical(values(s[[C]]),c(1,1,1,1)))
 check(identical(s[[B]]$represented$value$shape,list(2L,3L))&&identical(values(s[[B]]),as.numeric(1:6)))
 # Target declaration identity retained across dimensions, unconstrained estimate allowed.
 e<-fn("sl_d_role")(reg,"Estimate",a$identity,a$carrier,list(port=fn("sl_d_port")(reg,z$inputs$structural$invocations[[2L]]$owner,"est"),scale="original",coordinates="vector_coordinates"))
 check(identical(e$identity,a$identity))
 bad<-a$truth;bad$carrier<-fn("sl_c_type")("Real",list(fn("sl_c_dim")(p+1L)))
 err(fn("sl_d_role_check")(reg,bad),"ROLE_CARRIER")
}
ids<-lapply(z$scenarios,function(s)s[[v]]$identity)
check(length(unique(ids))==4L&&length(unique(lapply(ids,function(i)i$key)))==1L)
check(isTRUE(fn("sl_c7_structured_targets_check_local")(z,raw(src),profile,"e3b","r1","S")))
bad<-z;bad$scenarios[[1L]][[v]]$reference$admission<-"verified"
err(fn("sl_c7_structured_targets_check_local")(bad,raw(src),profile,"e3b","r1","S"),"TEMPLATE_REPLAY")
err(fn("sl_c7_structured_targets_check_local")(z,raw(src),profile,"e3b","r2","S"),"TEMPLATE_REPLAY")
err(run(fixture(targets="v : ℝ(p) = zero(2)")),"STRUCTURED_TARGET_SHAPE")
err(run(fixture(targets="v : ℝ(q) = zero(p)")),"STRUCTURED_TARGET_CONTEXT")
err(run(fixture(targets="v : ℝ(p) = vector([1,2])")),"STRUCTURED_TARGET_SHAPE")
err(run(fixture(targets="C : PSD(2) = matrix([[1,2],[2,1]])")),"STRUCTURED_TARGET_MEMBERSHIP")
err(run(fixture(targets="B : ℝ(2,2) = matrix([[1,2],[3]])")),"STRUCTURED_TARGET_SHAPE")
err(run(fixture(targets="v : ℝ(p) = arbitrary(p)")),"STRUCTURED_TARGET_RULE")
err(run(budget=2L),"STRUCTURED_TARGET_RESOURCE")
empty<-run(fixture(p="[]"));check(length(empty$scenarios)==0L&&length(empty$target_contracts)==5L)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E3B SCOPED NATIVE SOURCE STRUCTURED TARGET PASS; %d focused assertions; immutable dependent target identity, exact source constructor and membership, scope/shape/replay controls; no general scientific admission\n",k))
