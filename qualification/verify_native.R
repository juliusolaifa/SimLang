args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.8 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("uncertainty.R","w1f-mcse.R","w2e-uncertainty.R","w4b-performance.R")){
 h<-readLines(file.path(root,"c4-8-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-8-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-8-reference",p),old)
}
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=3e-13,check.attributes=FALSE))
f<-fn("sl_c4_regular_delta")
prem<-setNames(rep(TRUE,4),c("fixed_iid_outer","finite_second_moment","population_regular","reference_compatible"))
run<-function(v,m,p=prem,recorded=as.integer(length(v[[1L]]))){
 u<-paste0("unit-",seq_along(v[[1L]]));if(!length(v[[1L]]))u<-character()
 co<-paste0("h-",seq_along(v));f(v,u,u,co,co,recorded,m,p)
}
for(i in 1:100){
 B<-as.integer(4+i%%7);x<-as.double((seq_len(B)*7+i*3)%%19+1)/4
 y<-as.double((seq_len(B)+i)%%3!=0);z<-x*y
 H<-cbind(x,z,y)
 a<-run(list(x,z,y),"identity")
 check(a$status=="ConditionalNumericalPreviewAvailable"&&!a$scientific_admission&&!a$uncertainty_authorized)
 check(close(a$mcse,sqrt(diag(stats::cov(H))/B)))
 check(close(a$covariance$normalized*outer(a$covariance$scale,a$covariance$scale),stats::cov(H)/B))
 b<-run(list(x),"sqrt_expectation")
 check(close(b$point,sqrt(mean(x)))&&close(b$mcse,stats::sd(x)/(2*sqrt(B*mean(x)))))
 c0<-run(list(z,y),"conditional_ratio")
 g<-c(1/mean(y),-mean(z)/mean(y)^2)
 check(close(c0$point,sum(z)/sum(y))&&close(c0$jacobian,matrix(g,1L,2L)))
 check(close(c0$mcse,sqrt(drop(t(g)%*%stats::cov(cbind(z,y))%*%g)/B)))
 e<-x-mean(x)
 check(identical(fn("sl_6c_moments")(e),old$sl_6c_moments(e)))
 check(identical(fn("sl_w2e4_delta_local")(x,B,B),old$sl_w2e4_delta_local(x,B,B)))
}
for(j in seq_along(prem))for(v in c(FALSE,NA)){
 p<-prem;p[j]<-v
 q<-run(list(c(1,2,3)),"identity",p)
 check(q$status=="Withheld"&&q$reason=="model_premises_unestablished"&&is.null(q$mcse))
}
check(run(list(c(0,0)),"sqrt_expectation")$status=="NonregularObservedZeroRisk")
check(run(list(c(0,0),c(0,0)),"conditional_ratio")$status=="UndefinedObservedDenominator")
check(run(list(c(1,NA_real_)),"identity")$status=="Withheld")
check(run(list(1.0),"identity")$status=="InsufficientReplications")
check(run(list(c(1,1)),"identity")$mcse==0&&!run(list(c(1,1)),"identity")$population_zero_variance_established)
check(err(run(list(c(1,2),c(0,1)),"conditional_ratio")))
check(err(run(list(c(1,2),c(0.5,1)),"conditional_ratio")))
check(err(run(list(c(-1,1)),"sqrt_expectation")))
check(err(run(list(c(1,2)),"unknown")))
check(err(run(list(c(1,2)),"identity",rep(TRUE,4))))
for(B in 2:8)for(K in 0:B){
 x<-c(rep(1,K),rep(0,B-K))
 check(close(fn("sl_c4_binary_rate_mcse")(K,B),stats::sd(x)/sqrt(B)))
}
for(B in 2:6)for(a in 0:B)for(b in 0:(B-a))for(c0 in 0:(B-a-b)){
 cnt<-list(n00=a,n01=b,n10=c0,n11=B-a-b-c0)
 check(identical(fn("sl_w1f3_binary_mcse")(cnt),old$sl_w1f3_binary_mcse(cnt)))
}
for(v in list(c(0,0),1.0,c(1,NA_real_),c(1e300,2e300),c(1e-300,2e-300),c(1e16,1e16+2))){
 B<-length(v);check(identical(fn("sl_w2e4_delta_local")(v,B,B),old$sl_w2e4_delta_local(v,B,B)))
}
labels<-c("Pending","Unresolved","TerminalScientificFailure","ValidReferenceUnavailable","Covered","Uncovered")
grid<-expand.grid(rep(list(labels),3),stringsAsFactors=FALSE)
for(i in seq_len(nrow(grid))){
 st<-as.character(unlist(grid[i,],use.names=FALSE))
 check(identical(fn("sl_w4b3_reduce_local")(st,3L),old$sl_w4b3_reduce_local(st,3L)))
}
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
"        replicates = 2",
"    }",
"}"),collapse="\n")
Encoding(source)<-"UTF-8"

ledger<-fn("sl_5e_start")(source,"c4moments","r1",4L,profile)
sels<-unlist(lapply(ledger$header$scenarios,function(s)lapply(1:2,function(j)fn("sl_5e_selector")(s,j))),recursive=FALSE,use.names=FALSE)
ledger<-fn("sl_5e_register")(ledger,sels,profile)

ledger<-fn("sl_5e_run")(ledger,sels,profile)
a<-fn("sl_6a_admit")(ledger,profile);b<-fn("sl_6b_evaluate")(a,ledger,profile)
w<-fn("sl_6c_evaluate")(b,ledger,"fixed_iid_normal_mean_delta_v1",profile)
check(identical(w,old$sl_6c_evaluate(b,ledger,"fixed_iid_normal_mean_delta_v1",profile)))
check(identical(w,fn("sl_6c_check")(w,ledger,profile)))
for(g in w$groups)check(g$declared==2L&&length(g$contribution_keys)==2L&&!is.null(g$moments)&&!is.null(g$joint))

for(f0 in c("w1f3-verify_native.R","w2e4-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f0)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.8 SCOPED NATIVE REGULAR DELTA PASS; %d focused assertions; independent Jacobians and covariance, explicit conditional premises, zero risk and denominator controls, I6C and registered W1F3/W2E4 replay, W4B reducer parity; no general scientific MCSE authorization\n",k))
