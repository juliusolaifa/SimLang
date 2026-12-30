args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.4 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
p0<-file.path(root,"c4-4-reference","performance.R")
check(paste(digest::digest(file=p0,algo="sha256",serialize=FALSE),"performance.R",sep="  ") %in% readLines(file.path(root,"c4-4-reference","SHA256SUMS")))
sys.source(p0,old)
f<-fn("sl_c4_point_functional");profiles<-fn("sl_c4_point_profiles")()
close<-function(x,y)isTRUE(all.equal(x,y,tolerance=3e-14,check.attributes=FALSE))
check(length(profiles)==7L&&profiles$empirical_estimator_sd$divisor=="R"&&!profiles$empirical_estimator_sd$sample_sd)
for(i in 1:160){
 x<-as.double((seq_len(7)*3L+i*7L)%%19L-9L)/4
 t<-as.double(i%%5L-2L)/2;e<-x-t;B<-length(x)
 ref<-c(bias=sum(e)/B,rmse=sqrt(sum(e^2)/B),mse=sum(e^2)/B,mae=sum(abs(e))/B,
        absolute_bias=abs(sum(e)/B),empirical_estimator_sd=sqrt(sum((x-sum(x)/B)^2)/B),
        empirical_estimator_variance=sum((x-sum(x)/B)^2)/B)
 for(m in names(profiles)){
  z<-f(x,t,m,B,B)
  check(z$status=="Available"&&z$denominator==B&&close(z$value,ref[[m]]))
  check(!z$scientific_admission&&!z$uncertainty_authorized)
 }
 for(m in c("bias","rmse")){
  c0<-if(m=="bias")list(metric=m,contribution="error",transform="identity")else list(metric=m,contribution="squared_error",transform="sqrt")
  check(identical(f(x,t,m,B,B)$value,old$sl_6b_reduce(e,c0)$value))
 }
}
for(m in names(profiles)){
 check(f(c(1,NA_real_),0.0,m,2L,2L)$status=="Withheld")
 check(f(c(1,NA_real_),0.0,m,2L,1L)$reason=="incomplete_declared_cohort")
 check(f(numeric(),0.0,m,0L,0L)$status=="UndefinedEmptyCohort")
 check(f(c(Inf,1),0.0,m,2L,2L)$status=="NumericalUnavailable")
}
check(f(c(-1,1),0.0,"mae",2L,2L)$value==1&&f(c(-1,1),0.0,"absolute_bias",2L,2L)$value==0)
check(f(c(1e308,-1e308),0.0,"rmse",2L,2L)$value==1e308)
check(f(c(1e308,-1e308),0.0,"mse",2L,2L)$status=="NumericalUnavailable")
check(f(c(1e-300,1e-300),0.0,"mse",2L,2L)$status=="NumericalUnavailable")
check(f(c(1e-150,1e-150),0.0,"mse",2L,2L)$status=="Available")
check(f(c(1e308,1e308),0.0,"empirical_estimator_sd",2L,2L)$value==0)
check(f(c(-1e308,1e308),0.0,"empirical_estimator_sd",2L,2L)$value==1e308)
check(f(c(1e16,1e16+2),0.0,"empirical_estimator_sd",2L,2L)$value==1)
check(f(c(1e16,1e16+2),0.0,"empirical_estimator_variance",2L,2L)$value==1)
check(f(2.0,0.0,"empirical_estimator_sd",1L,1L)$value==0)
check(err(f(c(1,2),0.0,"sample_variance",2L,2L)));check(err(f(c(1,2),0.0,"bias",2L,1L)))
check(err(f(c(1,NaN),0.0,"bias",2L,2L)));check(err(f(c(1,2),NA_real_,"bias",2L,2L)))
check(err(f(c(1,2),0.0,"bias",3L,2L)))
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

ledger<-fn("sl_5e_start")(source,"c4point","r1",4L,profile)
sels<-unlist(lapply(ledger$header$scenarios,function(s)lapply(1:2,function(j)fn("sl_5e_selector")(s,j))),recursive=FALSE,use.names=FALSE)
ledger<-fn("sl_5e_register")(ledger,sels,profile)
a<-fn("sl_6a_admit")(ledger,profile)
p<-fn("sl_6b_evaluate")(a,ledger,profile)
check(identical(p,old$sl_6b_evaluate(a,ledger,profile)))
check(all(vapply(p$results,function(x)x$status=="Withheld"&&is.null(x$denominator),logical(1))))
ledger<-fn("sl_5e_run")(ledger,sels,profile)
a<-fn("sl_6a_admit")(ledger,profile)
q<-fn("sl_6b_evaluate")(a,ledger,profile)
check(identical(q,old$sl_6b_evaluate(a,ledger,profile)))
check(all(vapply(q$results,function(x)x$status=="Available"&&x$denominator==2L,logical(1))))
check(err(fn("sl_6b_check")(p,ledger,profile)))
check(identical(q,fn("sl_6b_check")(q,ledger,profile)))

# These additional point summaries consume the already replay-admitted fixed
# reference rows for independent numerical verification only. They are NOT
# attached to the source evaluation declarations or returned as public values.
for(co in a$cohort){
 rr<-Filter(function(r)identical(r$selector$scenario,co$scenario),a$rows)
 x<-vapply(rr,function(r)fn("sl_c4_values")(r$estimate$outcome)[[1L]],numeric(1))
 t<-vapply(rr,function(r)fn("sl_c4_values")(r$reference$outcome)[[1L]],numeric(1))
 check(length(unique(t))==1L&&length(rr)==2L)
 for(m in c("bias","rmse")){
  z<-f(x,t[[1L]],m,2L,2L)
  ix<-Filter(function(r)identical(r$scenario,co$scenario)&&r$contract$metric==m,q$results)
  check(length(ix)==1L&&identical(z$value,ix[[1L]]$value))
 }
 check(close(f(x,t[[1L]],"mse",2L,2L)$value,mean((x-t)^2)))
 check(close(f(x,t[[1L]],"empirical_estimator_variance",2L,2L)$value,stats::var(x)/2))
}
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.4 SCOPED NATIVE POINT PERFORMANCE PASS; %d focused assertions; seven internal fixed-reference numerical profiles, independent formulas, legacy bias/RMSE parity, extreme/empty/incomplete controls and actual replayed I6B units; no new public syntax, scientific admission or uncertainty\n",k))
