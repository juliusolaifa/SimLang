args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.7 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("uncertainty.R","w1f-moments.R")){
 h<-readLines(file.path(root,"c4-7-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-7-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-7-reference",p),old)
}
f<-fn("sl_c4_joint_moments")
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=3e-13,check.attributes=FALSE))
for(i in 1:100){
 B<-as.integer(3+i%%7);d<-as.integer(1+i%%5);u<-paste0("unit-",seq_len(B));cols<-paste0("h-",seq_len(d))
 H<-outer(seq_len(B),seq_len(d),function(r,j)((r*7+j*11+i*3)%%23-11)/4)
 v<-lapply(seq_len(d),function(j)as.double(H[,j]))
 z<-f(v,u,u,cols,cols,B)
 check(z$status=="MomentsAvailable"&&z$denominator==B&&!z$uncertainty_authorized&&!z$scientific_admission)
 # Independent pairwise-difference covariance identity.
 S<-matrix(0,d,d)
 for(r in seq_len(B))for(s in seq_len(B))S<-S+tcrossprod(H[r,]-H[s,])
 S<-S/(2*B*(B-1))
 check(close(z$physical_covariance,S)&&close(z$mean,colMeans(H)))
 check(close(z$normalized_covariance*outer(z$scale,z$scale),S))
 check(identical(z$observed_zero_variation,setNames(vapply(v,function(x)length(unique(x))==1L,logical(1)),cols)))
 e<-as.double(H[,1]);check(identical(fn("sl_6c_moments")(e),old$sl_6c_moments(e)))
}
for(e in list(0.0,c(0,0),c(1e300,-1e300),c(1e-300,-1e-300),c(1,Inf),c(1e16,1e16+2)))
 check(identical(fn("sl_6c_moments")(e),old$sl_6c_moments(e)))
u<-c("a","b");cols<-c("left","right")
z<-f(list(c(1e308,-1e308),c(1e-308,-1e-308)),u,u,cols,cols,2L)
check(z$status=="MomentsAvailable"&&all(is.finite(z$normalized_covariance)))
check(all(diag(z$physical_unrepresentable))&&close(z$physical_covariance[1,2],2))
check(!z$population_zero_variance_established)
z<-f(list(c(1e16,1e16+2),c(2,4)),u,u,cols,cols,2L)
check(close(z$physical_covariance,matrix(2,2,2)))
z<-f(list(c(1,1),c(2,2)),u,u,cols,cols,2L)
check(all(z$observed_zero_variation)&&all(z$physical_covariance==0)&&!z$population_zero_variance_established)
check(f(list(c(1,NA_real_),c(NA_real_,2)),u,u,cols,cols,2L)$status=="Withheld")
check(f(list(1.0,2.0),"a","a",cols,cols,1L)$status=="InsufficientReplications")
check(f(list(numeric(),numeric()),character(),character(),cols,cols,0L)$status=="Withheld")
check(err(f(list(c(1,2),c(2,3)),rev(u),u,cols,cols,2L)))
check(err(f(list(c(1,2),c(2,3)),u,u,rev(cols),cols,2L)))
check(err(f(list(c(1,Inf),c(2,3)),u,u,cols,cols,2L)))
for(B in 2:8)for(a in 0:B)for(b in 0:(B-a))for(c0 in 0:(B-a-b)){
 cnt<-list(n00=a,n01=b,n10=c0,n11=B-a-b-c0)
 z<-fn("sl_w1f2_binary_moments")(cnt)
 check(identical(z,old$sl_w1f2_binary_moments(cnt)))
 H<-rbind(matrix(rep(c(0,0),a),ncol=2,byrow=TRUE),matrix(rep(c(0,1),b),ncol=2,byrow=TRUE),matrix(rep(c(1,0),c0),ncol=2,byrow=TRUE),matrix(rep(c(1,1),cnt$n11),ncol=2,byrow=TRUE))
 check(close(z$sample_covariance,stats::cov(H)))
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
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"w1f2-verify_native.R")),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.7 SCOPED NATIVE JOINT MOMENTS PASS; %d focused assertions; independent pairwise covariance, factored physical units, aligned blocks, exact binary count parity and actual I6C/W1F2 replay; no general scientific MCSE or independence qualification\n",k))
