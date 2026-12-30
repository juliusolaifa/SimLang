args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C5.1 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("orchestration.R","w1g-plan.R","w2g-plan.R","w3e-plan.R","w4d-plan.R")){
 h<-readLines(file.path(root,"c5-1-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c5-1-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c5-1-reference",p),old)
}
extent<-fn("sl_c5_roster_extent");loc<-fn("sl_c5_roster_location")
for(n in 1:8)for(B in 1:12)for(m in 1:3){
 ids<-paste0("s",seq_len(n));N<-as.integer(n*B);S<-as.integer(N*m)
 q<-extent(ids,B,m,S);check(q$units==N&&q$streams==S)
 check(err(extent(ids,B,m,S+1L)));check(identical(extent(ids,B,m,S+1L,FALSE),q))
 h<-list(replication=list(replicates=B),declared_units=N);slots<-rev(seq_len(N)-1L)
 x<-loc(list(identity=h),slots);g<-expand.grid(replication=seq_len(B),scenario_index=seq_len(n),KEEP.OUT.ATTRS=FALSE)
 check(identical(x$scenario_index,g$scenario_index[slots+1L])&&identical(x$replication,g$replication[slots+1L]))
 h$roster_per_scenario<-B;h$replication<-list(maximum=B)
 check(identical(x,loc(list(identity=h),slots)))
}
check(err(extent(c("a","a"),2L,1L,4L)));check(err(extent("a",2,1L,2L)))
check(err(extent("a",1000000L,2L,1000000L)));check(err(extent("a",0L,1L,1L)))
profile<-fn("sl_installed_profile")()
source<-paste(c(
"study ScalarMean {",
"    aims { \"Estimate a normal mean.\" }",
"    design {",
"        n : ℕ₊ = 3",
"        μ : ℝ = [0, 1]",
"        σ : ℝ₊ = 2",
"        public(n)",
"    }",
"    generate {",
"        X ~ Normal(μ, σ²) : n",
"        observe(X)",
"    }",
"    targets { center : ℝ = μ }",
"    method Mean {",
"        m = mean(X)",
"        output μ̂ : Estimate(center) = m",
"    }",
"    evaluate {",
"        B = bias(Mean.μ̂)",
"        R = rmse(Mean.μ̂)",
"    }",
"    replication {",
"        seed = 2026",
"        replicates = 1",
"    }",
"}"),collapse="\n")
Encoding(source)<-"UTF-8"


source<-sub("replicates = 1","replicates = 2",source,fixed=TRUE)
proc<-"fixed_iid_normal_mean_delta_v1"
s<-fn("sl_6d_start")(source,"c5runtime","r1",proc,4L,profile)
check(identical(fn("sl_6d_roster")(s$header),old$sl_6d_roster(s$header)))
check(length(s$units)==4L&&identical(lapply(s$units,function(x)x$selector),fn("sl_6d_roster")(s$header)))
s<-fn("sl_6d_run")(s,profile=profile)
check(identical(fn("sl_6d_result")(s,proc,profile),old$sl_6d_result(s,proc,profile)))
check(length(fn("sl_6d_pending")(s,profile))==0L)
# Exact parent projection and plan bytes with real source reconstructions.
# Manifest identity changes by version, so old functions run against the
# same installed manifest; this compares algorithms, not cross-build reuse.
for(n in c("BootstrapMean","PrecisionStudy")){
 src<-sl_read(file.path(root,"wave4",paste0(n,".study.siml")))
 p<-fn("sl_w4d1_compile")(src,profile,"wave4","r1")
 check(identical(p,old$sl_w4d1_compile(src,profile,"wave4","r1")))
 h<-p$identity
 for(i in seq_along(h$blocks))for(j in unique(c(h$blocks[[i]]$first_slot,h$blocks[[i]]$last_slot,h$blocks[[i]]$first_slot+999L))){
  check(identical(fn("sl_w4d1_task_local")(p,j),old$sl_w4d1_task_local(p,j)))
 }
 for(field in c("declared_units","declared_streams")){
  bad<-p;bad$identity[[field]]<-bad$identity[[field]]-1L;bad$plan_id<-fn("sl_w1e4_hash")(bad$identity)
  check(err(fn("sl_c5_roster_plan_local")(bad)))
 }
 bad<-p;bad$identity$blocks[[1L]]$last_slot<-0L;bad$plan_id<-fn("sl_w1e4_hash")(bad$identity);check(err(fn("sl_c5_roster_plan_local")(bad)))
 bad<-p;bad$identity$blocks[[1L]]$streams[[1L]]$request_template$address$replicate<-2L
 bad$plan_id<-fn("sl_w1e4_hash")(bad$identity);check(err(fn("sl_c5_roster_plan_local")(bad)))
 bad<-p;bad$dispatch_authorized<-TRUE;check(err(fn("sl_c5_roster_plan_local")(bad)))
}
for(f in c("w1g1-verify_native.R","w4d1-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C5.1 SCOPED NATIVE REVISION-BOUND ROSTER PASS; %d focused assertions; independent rectangular roster/slot references, actual bounded I6D, exact parent plan/task parity, W1G1 and W4D1 including W3E1/W2G1; no new scientific admission or execution authorization\n",k))
