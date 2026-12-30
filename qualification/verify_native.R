args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.1 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
run<-function(f)check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
old<-new.env(parent=ns)
for(p in c("performance.R","w1e-reduction.R","w2f-performance.R","w2f-paired.R")){
 h<-readLines(file.path(root,"c4-1-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-1-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-1-reference",p),old)
}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
complete<-fn("sl_c4_population_complete");summary<-fn("sl_c4_population_summary");classify<-fn("sl_c4_population_states");intersect<-fn("sl_c4_population_intersection")
for(d in 0:6)for(r in 0:d)for(a in 0:r)for(b in c(FALSE,TRUE))check(identical(complete(d,r,a,b),b&&d>0&&r==d&&a==d))
check(err(complete(1,2,1,TRUE)));check(err(complete(1,1,2,TRUE)));check(err(complete(1.5,1,1,TRUE)));check(err(complete(1,1,1,NA)))
check(identical(summary(logical(0))$status,"EmptyPopulation"))
masks<-expand.grid(rep(list(c(FALSE,TRUE,NA)),3),KEEP.OUT.ATTRS=FALSE)
for(i in seq_len(nrow(masks))){
 x<-as.logical(unlist(masks[i,],use.names=FALSE));a<-summary(x)
 t<-sum(!is.na(x)&x);f<-sum(!is.na(x)&!x);u<-sum(is.na(x))
 check(a$included==t&&a$excluded==f&&a$unknown==u&&!a$scientific_admission)
 check(identical(a$classification_complete,u==0L))
 check(if(u>0L||t==0L)is.null(a$denominator)else a$denominator==t)
 for(j in seq_len(nrow(masks))){
  y<-as.logical(unlist(masks[j,],use.names=FALSE))
  expect<-vapply(seq_along(x),function(k)if(isFALSE(x[k])||isFALSE(y[k]))FALSE else if(isTRUE(x[k])&&isTRUE(y[k]))TRUE else NA,logical(1))
  check(identical(intersect(x,y),expect))
 }
}
check(err(summary(c(0,1))));check(err(intersect(TRUE,c(TRUE,FALSE))))
labels<-c("Pending","Unresolved","TerminalScientificFailure","ValidReferenceUnavailable","Covered","Uncovered")
expected<-list(successful=c(NA,NA,FALSE,TRUE,TRUE,TRUE),available=c(NA,NA,FALSE,FALSE,TRUE,TRUE))
grid<-expand.grid(rep(list(labels),3),stringsAsFactors=FALSE)
for(i in seq_len(nrow(grid))){
 x<-as.character(unlist(grid[i,],use.names=FALSE));a<-classify(x,3L)
 check(identical(a$successful,expected$successful[match(x,labels)]))
 check(identical(a$available,expected$available[match(x,labels)]))
 check(identical(a$eligible,rep(TRUE,3L)))
 check(identical(fn("sl_w2f3_reduce_local")(x,3L),old$sl_w2f3_reduce_local(x,3L)))
}
pairs<-expand.grid(rep(list(labels),4),stringsAsFactors=FALSE)
for(i in seq_len(nrow(pairs))){
 x<-as.character(unlist(pairs[i,1:2],use.names=FALSE));y<-as.character(unlist(pairs[i,3:4],use.names=FALSE))
 if(!identical(x=="Pending",y=="Pending")){check(err(fn("sl_w2f4_pair_local")(x,y,2L)));next}
 check(identical(fn("sl_w2f4_pair_local")(x,y,2L),old$sl_w2f4_pair_local(x,y,2L)))
}
check(err(classify("Bogus",1L)));check(err(classify(NA_character_,1L)));check(err(classify("Covered",2L)))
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

ledger<-fn("sl_5e_start")(source,"c4population","r1",2L,profile)
sels<-lapply(ledger$header$scenarios,function(s)fn("sl_5e_selector")(s,1L))
ledger<-fn("sl_5e_register")(ledger,sels,profile)
a<-fn("sl_6a_admit")(ledger,profile)
p<-fn("sl_6b_evaluate")(a,ledger,profile)
check(identical(p,old$sl_6b_evaluate(a,ledger,profile)))
check(all(vapply(p$results,function(x)x$status=="Withheld"&&is.null(x$denominator),logical(1))))
ledger<-fn("sl_5e_run")(ledger,sels,profile)
a<-fn("sl_6a_admit")(ledger,profile)
q<-fn("sl_6b_evaluate")(a,ledger,profile)
check(identical(q,old$sl_6b_evaluate(a,ledger,profile)))
check(all(vapply(q$results,function(x)x$status=="Available"&&x$denominator==1L,logical(1))))
check(err(fn("sl_6b_check")(p,ledger,profile)))
check(identical(q,fn("sl_6b_check")(q,ledger,profile)))
run("verify_native_W1E2.R");run("w2f3-verify_native.R");run("w2f4-verify_native.R")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C4.1 SCOPED NATIVE EVALUATION POPULATION PASS; %d focused assertions; nested counts, three-valued membership and intersection, parent parity, I6B and W1E2/W2F3/W2F4 regression; no new eligibility, admission or denominator default\n",k))
