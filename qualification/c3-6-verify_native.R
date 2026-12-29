args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C3.6 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
run<-function(f)check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
run("c3-5-verify_native.R")
old<-new.env(parent=ns)
for(p in c("admission.R","w1d-admission.R","w1d-registered.R","w2b-performance.R")){
 h<-readLines(file.path(root,"c3-6-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c3-6-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c3-6-reference",p),old)
}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
f<-fn("sl_c3_admission_disposition")
profiles<-fn("sl_c3_admission_profiles")()
check(length(profiles)==6L)
for(p in names(profiles)){
 check(err(f(p,"Admitted",TRUE,TRUE)));check(err(f(p,"Unknown",TRUE,TRUE)))
 check(err(f(p,"Available",NA,TRUE)));check(err(f(p,"Available",TRUE,NA)))
}
check(err(f("reuse_preview","Available",TRUE,TRUE)))
for(s in c("Pending","Conflict","Unavailable","Diagnostic","Blocked","ConditionalPreview"))for(a in c(FALSE,TRUE))for(b in c(FALSE,TRUE)){
 expected<-switch(s,Pending="Pending",Conflict="Disputed",Unavailable="MethodUnavailable",Diagnostic="Diagnostic",Blocked="Blocked",
 ConditionalPreview=if(!a)"UnsupportedMethod"else if(!b)"ReferenceUnavailable"else"Admitted")
 check(identical(f("registered_scalar_error",s,a,b),expected))
}
for(p in c("fixture_error","fixture_membership","registered_decision"))for(s in c("Available","Unavailable","Blocked","Diagnostic"))for(a in c(FALSE,TRUE))for(b in c(FALSE,TRUE)){
 expected<-if(s!="Available")s else if(!a)"UnsupportedMethod"else if(!b)"ReferenceUnavailable"else if(p=="registered_decision")"RegisteredAdmitted"else"FixtureAdmitted"
 check(identical(f(p,s,a,b),expected))
}
for(p in c("registered_fixture_error","registered_fixture_membership"))for(s in c("FixtureAdmitted","Unavailable","Blocked","Diagnostic","ReferenceUnavailable"))for(a in c(FALSE,TRUE))for(b in c(FALSE,TRUE)){
 expected<-if(s!="FixtureAdmitted")s else if(a&&b)"RegisteredAdmitted"else"ReferenceUnavailable"
 check(identical(f(p,s,a,b),expected))
}
# Direct I6A registered ledger test. Derive a minimal source from the
# established NormalMean syntax, removing the other method and evaluations.
profile<-fn("sl_installed_profile")()
source<-paste(c(
"study ScalarMean {",
"    aims { \"Estimate a normal mean.\" }",
"    design {",
"        n : ℕ₊ = 3",
"        μ : ℝ = [0, 1, 0.1]",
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
# Rounded private generator means may be unsupported in I5D. Use the exact
# source profile for actual registered execution, and separately test rounded
# reference withholding on source-elaborated contracts (no fake receipts).
exact_source<-sub("[0, 1, 0.1]","[0, 1]",source,fixed=TRUE)
ledger<-fn("sl_5e_start")(exact_source,"c3ref","r1",4L,profile)
sels<-lapply(ledger$header$scenarios,function(s)fn("sl_5e_selector")(s,1L))
ledger<-fn("sl_5e_register")(ledger,sels,profile)
a<-fn("sl_6a_admit")(ledger,profile);check(identical(a,old$sl_6a_admit(ledger,profile)))
check(a$counts$Pending==2L&&a$counts$Admitted==0L)
ledger<-fn("sl_5e_run")(ledger,sels[1L],profile)
a<-fn("sl_6a_admit")(ledger,profile)
check(identical(a,old$sl_6a_admit(ledger,profile)))
check(a$counts$Admitted==1L&&a$counts$Pending==1L&&!a$aggregation_authorized&&!a$dispatch_authorized)
check(identical(a,fn("sl_6a_check")(a,ledger,profile)))
bad<-a;bad$counts$Admitted<-2L;check(err(fn("sl_6a_check")(bad,ledger,profile)))
ledger<-fn("sl_5e_run")(ledger,sels[2L],profile)
b<-fn("sl_6a_admit")(ledger,profile);check(identical(b,old$sl_6a_admit(ledger,profile)))
check(b$counts$Admitted==2L&&b$unregistered==2&&!b$full_cohort_registered)
check(err(fn("sl_6a_check")(a,ledger,profile)))
for(row in b$rows){
 check(row$status=="Admitted"&&row$reference$status=="AdmittedExactReference")
 check(identical(row$estimate$role$identity,row$reference$truth_role$identity))
 check(row$estimate$representation=="replayed_binary64_not_exact_mathematical_estimate")
}
run("verify_native_W1D4.R");run("w2b3-verify_native.R")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C3.6 SCOPED NATIVE PER-USE ADMISSION PASS; %d focused assertions; disposition grids, direct I6A ledger replay, pending/stale refusal, W1D4 and W2B3 registered regression; no blanket admission or reuse authorization\n",k))
