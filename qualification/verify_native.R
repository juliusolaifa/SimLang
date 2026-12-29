args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
nassert<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C2.5 assertion %d failed: %s",nassert+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);nassert<<-nassert+1L}
err<-function(expr,code)check(identical(tryCatch(force(expr),error=function(e)e$code),code))
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c2-4-verify_native.R")),shQuote(root),shQuote(lib))),0L))
old<-new.env(parent=ns)
hashes<-c("sampling.R"="d282d6b792d435d097c31c96c0c82b946b8337ed992e1bb418afed9c72e6091b","w3c-sampling.R"="593b1ed427843a595448c859311c2435c10f46fce2d8b480a5687ead0c737fcb","w3d-sampling.R"="827afabf24947cafa43fbe8ff5dbf2b2ce488224e82e31d49beb778f8a5b44af")
for(p in names(hashes)){f<-file.path(root,"c2-5-reference",p);check(identical(digest::digest(file=f,algo="sha256",serialize=FALSE),unname(hashes[[p]])));sys.source(f,envir=old)}
registry<-fn("sl_c2_sampler_registry");lookup<-fn("sl_c2_sampler_profile")
r<-registry()
check(identical(names(r),c("scalar_normal","scalar_bernoulli","scalar_point_mass","standard_normal","identity_mvnormal","student_t3","empirical_indices")))
expected<-c("normal-box-muller-cos-two-uniform-r1","bernoulli-strict-grid-threshold-r1","point-mass-scalar-zero-step-r1","standard-normal-scalar-r1","identity-mvnormal-independent-components-row-major-r1","student-t3-four-independent-normal-ratio-r1","W4B2-empirical-index-v0.1")
for(i in seq_along(r)){
 q<-r[[i]];check(identical(q,lookup(names(r)[i])));check(identical(q$algorithm,expected[i]));check(!q$dispatch_authorized&&!q$scientific_admission)
}
for(id in c("Normal","Bernoulli","PointMass"))check(identical(fn("sl_c2_scalar_sampler")(id)$algorithm,unname(fn("sl_5c_algorithms")[[id]])))
for(id in c("Binomial","Poisson","Uniform","Gamma","Exponential","IndependentPoisson","MVNormal","StudentT"))err(fn("sl_c2_scalar_sampler")(id),"UNSUPPORTED_LAW")
err(lookup("missing"),"UNSUPPORTED_SAMPLER_PROFILE")
profile<-fn("sl_installed_profile")();session<-fn("sl_e4_start")()
plan<-fn("sl_5c_plan");sample<-fn("sl_5c_sample");decode<-fn("sl_a4_unhex")
sources<-c("Normal(2,4)","Bernoulli(0)","Bernoulli(0.25)","Bernoulli(0.5)","Bernoulli(1)","PointMass(7)")
steps<-c(2L,0L,1L,1L,0L,0L)
config<-fn("sl_5a_config")("c2-5",2026L,20L)
reg<-fn("sl_5a_start")(config)
for(i in seq_along(sources)){
 p<-plan(session,sources[i],profile);check(identical(p,old$sl_5c_plan(session,sources[i],profile)));check(identical(p$steps_per_sample,steps[i]))
 a<-fn("sl_5a_address")("c2-5",paste0("s",i),1L,"data","X")
 request<-fn("sl_5a_request")(a,p$contract,100L)
 reg<-fn("sl_5a_register")(reg,list(request))$registry
 cur<-fn("sl_5b_open")(reg,a,p$contract)
 z<-sample(reg,cur,p,10L,profile);check(identical(z,old$sl_5c_sample(reg,cur,p,10L,profile)))
 check(z$status=="Available"&&z$primitive_steps==10L*steps[i]&&z$cursor$used==z$primitive_steps)
 check(identical(z,fn("sl_5c_replay")(reg,p,z,profile)))
 check(identical(z$start,cur)&&length(z$numerators)==z$primitive_steps)
 x<-vapply(z$payload$items,function(a)decode(a$bits),numeric(1))
 if(i==1L){u<-z$numerators*fn("sl_5b_norm");ref<-2+2*sqrt(-2*log(u[seq(1,20,2)]))*cos(2*pi*u[seq(2,20,2)]);check(isTRUE(all.equal(x,ref,tolerance=2e-12)))}
 if(i %in% c(2L,5L,6L))check(all(x==c(0,1,7)[match(i,c(2L,5L,6L))]))
 if(i %in% c(3L,4L))check(identical(x,as.double(z$numerators < c(.25,.5)[i-2L]*4294967088)))
 bad<-p;bad$steps_per_sample<-99L;err(sample(reg,cur,bad,1L,profile),"PLAN_INTEGRITY")
 if(steps[i]>0L)err(sample(reg,cur,p,101L,profile),"BUDGET")
}
for(n in c(1L,2L,20L,100L)){
 for(p in c(1L,3L,5L))check(identical(fn("sl_w3c2_normal_contract")(n,p,"MVNormal"),old$sl_w3c2_normal_contract(n,p,"MVNormal")))
 check(identical(fn("sl_w3c2_normal_contract")(n,1L,"Normal"),old$sl_w3c2_normal_contract(n,1L,"Normal")))
 check(identical(fn("sl_w3d2_t3_contract")(n),old$sl_w3d2_t3_contract(n)))
}
# Independently compute primitive recurrence in safe binary64 integer range
# using small modular products (each coefficient times a 32-bit residue < 2^53).
st<-fn("sl_5b_master")(2026L);s<-st
for(i in 1:120){
 a<-(1403580*s[2]-810728*s[1])%%4294967087
 b<-(527612*s[6]-1370589*s[4])%%4294944443
 k<-a-b;if(k<=0)k<-k+4294967087
 z<-fn("sl_5b_step")(st);s<-c(s[2:3],a,s[5:6],b)
 check(identical(z$state,s)&&identical(z$numerator,k));st<-z$state
}
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C2.5 SCOPED NATIVE STOCHASTIC REALIZATION PASS; %d focused assertions plus C2.4 inherited; exact scalar and specialized contract replay, independent primitive recurrence and transforms, endpoint consumption, budget and mutation refusal; no new sampler, dispatch or scientific admission\n",nassert))
