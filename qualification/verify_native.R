args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
nassert<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C2.4 assertion %d failed: %s",nassert+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);nassert<<-nassert+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c2-3-verify_native.R")),shQuote(root),shQuote(lib))),0L))
old<-new.env(parent=ns)
hashes<-c("statistical.R"="d6e63ad6589dff3bfd7ad87eb41eb05feedfc534f9f63912880a5d274c328675","statistical_composition.R"="14c1e74445be3b41ea25f4150c1b05ddc45dcf80a8e1dbc53a3907d01b327e13")
for(p in names(hashes)){f<-file.path(root,"c2-4-reference",p);check(identical(digest::digest(file=f,algo="sha256",serialize=FALSE),unname(hashes[[p]])));sys.source(f,envir=old)}
profile<-fn("sl_installed_profile")();stat<-fn("sl_d4_evaluate");core<-fn("sl_e4_core");caps<-fn("sl_c2_law_capabilities");decode<-function(o)fn("sl_c4_values")(o)
ty<-fn("sl_c_type");dm<-fn("sl_c_dim");realize<-fn("sl_c4_realize");binding<-fn("sl_c4_binding")
v<-ty("Real",list(dm(2L)));m<-ty("Real",list(dm(2L),dm(2L)))
env<-list(M=binding(v,TRUE),C=binding(m,TRUE),R=binding(v,TRUE))
store<-list(M=realize(v,list(1,2),"native","M",2L),C=realize(m,list(1,1,1,1),"native","C",c(2L,2L)),R=realize(v,list(0,2),"native","R",2L))
es<-fn("sl_e4_inputs")(env,store,profile)
laws<-c("Normal","StudentT","Bernoulli","Binomial","Poisson","Uniform","Gamma","Exponential","MVNormal","IndependentPoisson","PointMass")
sources<-c("Normal(2,4)","StudentT(3)","Bernoulli(0.25)","Binomial(4,0.5)","Poisson(0)","Uniform(-2,3)","Gamma(2,4)","Exponential(2)","MVNormal(M,C)","IndependentPoisson(R)","PointMass(7)")
supports<-c("real_line","real_line","zero_or_one","integers_zero_through_n","nonnegative_integers","interval_a_b","positive_real_line","nonnegative_real_line","affine_covariance_support","nonnegative_integer_vector","singleton")
pars<-list(list(mean=2,variance=4),list(df=3),list(p=.25),list(n=4,p=.5),list(rate=0),list(a=-2,b=3),list(shape=2,rate=4),list(rate=2),list(mean=c(1,2),covariance=c(1,1,1,1)),list(rate=c(0,2)),list(x=7))
for(i in seq_along(laws)){
 s<-sources[i];r<-stat(s,profile,env,store);check(identical(r,old$sl_d4_evaluate(s,profile,env,store)))
 check(r$status=="Available");d<-r$outcome$payload;check(d$kind=="law_descriptor"&&!d$sampling_authorized)
 check(identical(r$outcome$type$law,laws[i])&&identical(d$support,supports[i]))
 check(setequal(names(d$parameters),names(pars[[i]])))
 for(p in names(pars[[i]]))check(isTRUE(all.equal(decode(d$parameters[[p]]),pars[[i]][[p]],tolerance=0)))
 ast<-fn("sl_parse")(charToRaw(s),profile,"expression")$tree
 rr<-fn("sl_e4_statistical")(s,profile,env,es,"expression",ast)
 check(identical(rr,old$sl_e4_statistical(s,profile,env,es,"expression",ast)))
 check(rr$status=="Available")
 a<-caps(laws[i]);check(identical(a$signature,d$signature)&&identical(a$key,d$key)&&identical(a$support,d$support))
 check(!a$sampling_authorized&&!a$dispatch_authorized&&!a$scientific_admission)
 check(a$density_mass=="not_realized"&&a$cdf=="not_realized")
 check((a$quantile!="not_realized")== (laws[i] %in% c("Normal","StudentT")))
}
check(caps("StudentT")$moment_existence=="mean_df_gt_1_variance_df_gt_2_not_evaluated")
check(tryCatch(caps("Normal","r2"),error=function(e)e$code)=="OPERATION_REVISION")
check(tryCatch(caps("mean"),error=function(e)e$code)=="UNSUPPORTED_LAW")
for(s in c("Bernoulli(0)","Bernoulli(1)","Binomial(0,1)","Poisson(0)","StudentT(1)","StudentT(2)","Normal(variance = 4, mean = 2)")){
 r<-stat(s,profile);check(identical(r,old$sl_d4_evaluate(s,profile)));check(r$status=="Available")
}
for(s in c("Normal(0,0)","StudentT(0)","Bernoulli(-1)","Bernoulli(2)","Binomial(-1,0.5)","Poisson(-1)","Uniform(2,2)","Gamma(0,1)","Exponential(0)")){
 r<-stat(s,profile);check(identical(r,old$sl_d4_evaluate(s,profile)));check(r$status!="Available")
}
r<-stat("Normal(0.1,1)",profile);check(identical(r,old$sl_d4_evaluate("Normal(0.1,1)",profile)));check(r$status=="Unavailable")
bad<-store;bad$C<-realize(m,list(1,2,2,1),"native","C",c(2L,2L))
check(stat("MVNormal(M,C)",profile,env,bad)$status=="Diagnostic")
bad$C<-realize(m,list(1.5,0,0,1.5),"native","C",c(2L,2L))
check(stat("MVNormal(M,C)",profile,env,bad)$status=="Unavailable")
bad<-store;bad$R<-realize(v,list(-1,2),"native","R",2L)
check(stat("IndependentPoisson(R)",profile,env,bad)$status=="Diagnostic")
# Independent analytic moments and endpoint probabilities in the existing profile.
for(mu in -3:3)for(va in 1:4){
 for(op in c("first","second","probability")){
  s<-switch(op,first=sprintf("expectation(x, over = x, law = Normal(%d,%d))",mu,va),second=sprintf("expectation(x ^ 2, over = x, law = Normal(%d,%d))",mu,va),probability=sprintf("probability(x < %d, over = x, law = Normal(%d,%d))",mu,mu,va))
  # Negative thresholds are unary ASTs, not admitted literal thresholds.
  r<-stat(s,profile);check(identical(r,old$sl_d4_evaluate(s,profile)))
  if(op=="probability"&&mu<0){check(r$status=="Unavailable");next}
  check(r$status=="Available");z<-switch(op,first=mu,second=mu^2+va,probability=.5);check(isTRUE(all.equal(decode(r$outcome),z,tolerance=0)))
 }
}
for(p in c(0,.25,.5,.75,1)){
 s<-sprintf("probability(x == 1, over = x, law = Bernoulli(%s))",p)
 r<-stat(s,profile);check(r$status=="Available");check(isTRUE(all.equal(decode(r$outcome),p,tolerance=0)))
}
for(s in c("expectation(x, over = x, law = StudentT(1))","expectation(x, over = x, law = StudentT(3))","expectation(x, over = x, law = Gamma(2,4))","probability(x < 1, over = x, law = Normal(0,1))"))check(stat(s,profile)$status=="Unavailable")
# Replayed law binding is an integrated-only route; no external descriptor injection.
session<-fn("sl_e4_start")();a<-fn("sl_e4_bind")(session,"D","Normal(2,4)",profile)
check(a$status=="Committed");r<-fn("sl_e4_evaluate")(a$session,"expectation(x, over = x, law = D)",profile)
check(r$status=="Available");check(isTRUE(all.equal(decode(r$outcome),2,tolerance=0)))
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C2.4 SCOPED NATIVE PROBABILITY LAW OPERATIONS PASS; %d focused assertions plus C2.3 inherited; eleven descriptors, exact parent replay, parameter and support controls, analytic references and explicit applicability gaps; no new law algorithm, RNG or scientific admission\n",nassert))
