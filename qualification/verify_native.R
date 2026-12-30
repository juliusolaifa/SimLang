args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C6.1 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
sha<-function(x)digest::digest(x,algo="sha256",serialize=FALSE)
old<-new.env(parent=ns)
for(p in c("package-interface.R","NAMESPACE")){
 h<-readLines(file.path(root,"c6-1-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c6-1-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
}
sys.source(file.path(root,"c6-1-reference","package-interface.R"),old)
legacy<-sub("^export\\((.*)\\)$","\\1",grep("^export\\(",readLines(file.path(root,"c6-1-reference","NAMESPACE")),value=TRUE))
check(setequal(getNamespaceExports("SimLang"),c(legacy,"sl_capabilities","sl_validate")))
for(n in c("sl_read","sl_parse_source","sl_compile"))check(identical(body(fn(n)),body(old[[n]]))&&identical(formals(fn(n)),formals(old[[n]])))
caps<-sl_capabilities();check(length(caps$validation)==12L&&identical(caps,sl_capabilities()))
check(all(vapply(caps$validation,function(v)!v$public_execution&&!v$scientific_admission,logical(1)))&&!caps$dispatch_authorized)
check("parallel" %in% caps$unavailable)
profile<-fn("sl_installed_profile")()
key<-function(ns,study,kind,id)fn("sl_key")(kind,fn("sl_i3_path")(ns,study,id),"r1")
md<-function(src,ns,study,kind){
 f<-if(kind=="confidence")file.path(root,"PROCEDURE_METADATA.tsv")else file.path(root,"wave2","MeanTests.nominal.tsv")
 t<-read.delim(f,colClasses="character",check.names=FALSE)
 list(schema=if(kind=="confidence")"SimLang-W1D1-metadata-v0.1"else"SimLang-W2B1-metadata-v0.1",
 source_sha256=sha(src),study=key(ns,study,"study","study"),entries=lapply(seq_len(nrow(t)),function(i){
 r<-list(port=list(producer=key(ns,study,"method",t$method[i]),output=t$output[i]),target=key(ns,study,"target",t$target[i]),level=t$level[i])
 if(kind=="confidence")c(r,list(representation=t$representation[i],basis=t$basis[i]))else c(r,list(rule=t$rule[i],boundary=t$boundary[i]))
 }))
}
cases<-list(c("NormalMean","normal_estimation","wave1","12000"),
 c("MeanTests","hypothesis","wave2","12000"),c("FuturePrediction","prediction","wave2","12000"),
 c("ComposedMean","composition","wave2","12000"),c("CustomMetric","custom_metric","wave2","12000"),c("FailureAware","terminal_refusal","wave2","12000"),
 c("QuadraticOptimization","quadratic","wave3",NA),c("SupportRecovery","support_recovery","wave3",NA),c("RegressionComparison","regression_comparison","wave3",NA),
 c("BootstrapMean","nested_bootstrap","wave4","12000"),c("PrecisionStudy","sequential_precision","wave4","600000"))
# Compare the public returned contract to the unchanged qualified route.
# Full prospective plans only; no generation or task dispatch.
for(a in cases){
 n<-a[1];cap<-a[2];w<-a[3]
 p<-if(w=="wave1")file.path(root,paste0(n,".study.siml"))else file.path(root,w,paste0(n,".study.siml"))
 s<-sl_read(p);m<-if(cap=="normal_estimation")md(s,w,n,"confidence")else if(cap=="hypothesis")md(s,w,n,"hypothesis")else NULL
 z<-sl_validate(s,w,"r1",cap,m,study=n)
 if(z$status!="ProspectivePlanValidated"){print(z$diagnostics);stop("registered source refused: ",n)}
 q<-switch(w,wave1=fn("sl_w1g1_plan")(s,profile,w,"r1",m),
 wave2=fn("sl_w2g1_compile")(s,profile,w,"r1",m),wave3=fn("sl_w3e1_compile")(s,profile,w,"r1"),
 wave4=fn("sl_w4d1_compile")(s,profile,w,"r1"))
 check(identical(z$contract,q)&&identical(z$source_sha256,sha(s))&&z$parsed)
 check(z$readiness=="PublicExecutionNotQualified"&&!z$dispatch_authorized&&!z$scientific_admission)
 if(!is.na(a[4]))check(q$identity$declared_units==as.integer(a[4]))
 cat("C6.1 PROSPECTIVE:",cap,q$identity$declared_units,"units; no dispatch\n");flush.console()
 if(w=="wave1"){w1<-s;m1<-m}
 if(cap=="composition")comp<-s
}
bad<-sl_validate(charToRaw("study {"),"example","r1","static",study="Example")
check(bad$status=="SyntaxRefused"&&!bad$parsed&&!bad$diagnostics[[1]]$scientific_failure&&is.null(bad$contract))
bad<-sl_validate(as.raw(c(255L)),"example","r1","static",study="Example")
check(bad$status=="SyntaxRefused"&&!bad$parsed)
bad<-sl_validate(w1,"wave1","r1","parallel")
check(bad$status=="UnsupportedCapability"&&bad$parsed&&is.null(bad$contract))
bad<-sl_validate(w1,"wave1","r1","normal_estimation")
check(bad$status=="ContractRefused"&&bad$diagnostics[[1]]$code=="PUBLIC_NOMINAL_METADATA")
m<-m1;m$source_sha256<-paste(rep("0",64L),collapse="")
bad<-sl_validate(w1,"wave1","r1","normal_estimation",m)
check(bad$status=="ContractRefused"&&bad$diagnostics[[1]]$code=="PROCEDURE_SOURCE")
bad<-sl_validate(w1,"wave1","r1","normal_estimation",m1,study="Wrong")
check(bad$status=="ContractRefused"&&bad$diagnostics[[1]]$code=="PUBLIC_STUDY")
bad<-sl_validate(comp,"wave2","r1","prediction")
check(bad$status=="ContractRefused"&&bad$diagnostics[[1]]$code=="PUBLIC_CAPABILITY_MISMATCH"&&is.null(bad$contract))
bad<-sl_validate(comp,"wave2","r1","composition",m1)
check(bad$status=="ContractRefused"&&bad$diagnostics[[1]]$code=="PUBLIC_NOMINAL_METADATA")
check(err(sl_validate("not raw","a","r1","static"))&&err(sl_validate(w1,"a","r1",NA_character_)))
# Static contract fixture from C1.5C, retained obligation and gate parity.
txt<-rawToChar(sl_read(file.path(root,"wave2","CustomMetric.study.siml")));Encoding(txt)<-"UTF-8"
method0<-paste(c("    method Mean {","        output \u03bc\u0302 : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-"    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)"
src<-charToRaw(enc2utf8(paste(sub(method0,method1,txt,fixed=TRUE),
 "method MeanTemplate {\n input n : \u2115\u208a\n input X : \u211d(n)\n target T : \u211d\n a = mean(X)\n output \u03bc\u0302 : Estimate(T) = a\n}",sep="\n")))
z<-sl_validate(src,"c15c","r1","static",study="CustomMetric")
if(z$status!="StaticContractValidated"){print(z$diagnostics);stop("static fixture refused")}
q<-sl_compile(src,"c15c","r1","CustomMetric")
check(identical(z$contract,q)&&identical(z$diagnostics$preflight,q$validation$preflight))
check(identical(z$diagnostics$report_policy,q$validation$full_gate)&&z$readiness=="BlockedStatic")
check(!q$runnable&&!z$dispatch_authorized&&!z$scientific_admission)
check(any(vapply(z$diagnostics$report_policy$records,function(r)r$status=="unresolved",logical(1))))
check(err(fn("sl_c6_diagnostic_local")(simpleError("host failure"),"contract")))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C6.1 SCOPED NATIVE PUBLIC VALIDATION PASS; %d focused assertions; 11 original prospective profiles, static obligations, explicit typed refusals, legacy signatures, software identity, no execution or scientific admission\n",k))
