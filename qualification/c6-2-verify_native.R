args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C6.2 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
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
check(setequal(getNamespaceExports("SimLang"),c(legacy,"sl_capabilities","sl_validate","sl_bind_requests")))
for(n in c("sl_read","sl_parse_source","sl_compile"))check(identical(body(fn(n)),body(old[[n]]))&&identical(formals(fn(n)),formals(old[[n]])))
caps<-sl_capabilities();check(length(caps$validation)==12L&&identical(caps,sl_capabilities()))
check(all(vapply(caps$validation,function(v)!v$public_execution&&!v$scientific_admission,logical(1)))&&!caps$dispatch_authorized)
check("parallel" %in% caps$unavailable)
profile<-fn("sl_installed_profile")()
prior_report<-new.env(parent=ns)
for(p in c("package-interface.R","report.R","w3e-report.R")){
 h<-readLines(file.path(root,"c6-2-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c6-2-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
}
sys.source(file.path(root,"c6-2-reference","w3e-report.R"),prior_report)
bind<-function(s,ex,rs,w,cap,store,label="snapshot-001",m=NULL)sl_bind_requests(s,ex,rs,w,"r1",cap,store,label,m)
stores<-c(NormalMean="results/01-normal",MeanTests="results/03-testing",FuturePrediction="results/05-prediction",
 ComposedMean="results/11-composition",CustomMetric="results/12-custom-metric",FailureAware="results/08-failure",
 QuadraticOptimization="results/07-optimization",SupportRecovery="results/04-highdim",RegressionComparison="results/02-regression",
 BootstrapMean="results/06-bootstrap",PrecisionStudy="results/09-precision")
mut<-function(s,a,b){x<-rawToChar(s);Encoding(x)<-"UTF-8";y<-sub(a,b,x,fixed=TRUE);stopifnot(!identical(x,y));charToRaw(enc2utf8(y))}
cwd<-getwd();td<-tempfile("c6-2-custody-");dir.create(td);setwd(td)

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
 ex<-sl_read(sub(".study.siml",".execute.siml",p,fixed=TRUE));rs<-sl_read(sub(".study.siml",".report.siml",p,fixed=TRUE))
 store<-unname(stores[n]);b<-bind(s,ex,rs,w,cap,store,m=m)
 if(b$status!="RequestsBound"){print(b$diagnostics);stop("registered request refused: ",n)}
 check(identical(b$validation$contract,q)&&identical(b$request$plan_id,q$plan_id))
 check(identical(b$request$keys,q$identity$evaluations)&&identical(b$request$execute_sha256,sha(ex))&&identical(b$request$report_sha256,sha(rs)))
 check(identical(b$request_id,fn("sl_w1e4_hash")(b$request))&&!b$filesystem_action&&!b$dispatch_authorized&&!b$scientific_admission)
 summary<-switch(cap,sequential_precision="precision",terminal_refusal="failures",NULL)
 check(identical(b$request$summary,summary)&&identical(b$request$store,store))
 if(w %in% c("wave3","wave4")){
  parent<-prior_report$sl_w3e4_request(ex,rs,s,profile,q,store,"snapshot-001",cap=="sequential_precision")
  check(identical(fn("sl_w3e4_request")(ex,rs,s,profile,q,store,"snapshot-001",cap=="sequential_precision"),parent))
  check(identical(b$request$columns,parent$columns)&&identical(b$request$keys,parent$keys))
 }
 if(w=="wave1"){e1<-ex;r1<-rs;b1<-b}
 if(cap=="sequential_precision"){ss<-s;es<-ex;rs0<-rs}
 if(cap=="terminal_refusal"){sf<-s;ef<-ex;rf<-rs}
 cat("C6.2 REQUESTS BOUND:",cap,q$identity$declared_units,"prospective units; no dispatch\n");flush.console()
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

b<-function(ex=e1,rs=r1,store=stores[["NormalMean"]],label="snapshot-001")bind(w1,ex,rs,"wave1","normal_estimation",store,label,m1)
refused<-function(z,code){check(z$status=="RequestRefused"&&is.null(z$request)&&is.null(z$request_id)&&!z$dispatch_authorized&&!z$filesystem_action&&identical(z$diagnostics[[1]]$code,code))}
refused(b(store="other"),"W3_REPORT_BINDING");refused(b(label="other"),"W3_REPORT_BINDING")
refused(b(ex=mut(e1,"NormalMean","WrongStudy")),"W3_REPORT_STUDY")
refused(b(rs=mut(r1,"table(R,","table(Unknown,")),"W3_REPORT_COLUMNS")
refused(b(rs=mut(r1,"table(R,","table(C\u2081,")),"W3_REPORT_COLUMNS")
refused(b(rs=mut(r1,"table(R, C\u2081, C\u2082, \u0394, U)","table(C\u2081, R, C\u2082, \u0394, U)")),"W3_REPORT_COLUMNS")
refused(b(ex=mut(e1,"}\n","    backend = parallel\n    workers = 8\n}\n")),"W3_REPORT_SCOPE")
refused(b(ex=mut(e1,"}\n","    checkpoint = every(100, unit = replicates)\n}\n")),"W3_REPORT_SCOPE")
refused(bind(sf,ef,mut(rf,"summarize(failures)","summarize(precision)"),"wave2","terminal_refusal",stores[["FailureAware"]]),"W3_REPORT_SUMMARY")
refused(bind(ss,es,mut(rs0,"summarize(precision)","summarize(failures)"),"wave4","sequential_precision",stores[["PrecisionStudy"]]),"W3_REPORT_SUMMARY")
x<-sl_read(file.path(root,"wave5","ExtensionNext.study.siml"))
ex<-sl_read(file.path(root,"wave5","ExtensionNext.execute.siml"));rs<-sl_read(file.path(root,"wave5","ExtensionNext.report.siml"))
bad<-bind(x,ex,rs,"wave5","scientific_extension","results/10-extension-next")
check(bad$status=="SourceRefused"&&bad$validation$status=="UnsupportedCapability"&&is.null(bad$request))
check(identical(b(),b1)&&length(list.files(td,all.files=TRUE,no..=TRUE))==0L)
setwd(cwd);unlink(td,recursive=TRUE)
check(identical(before,seed())&&identical(kind,RNGkind()))
for(f in c("w3e4-verify_native.R","w4d4-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
cat(sprintf("C6.2 SCOPED NATIVE REQUEST BINDING PASS; %d focused assertions; 11 original source-bound execute/report pairs, exact keys and prior W3/W4 binding parity, typed refusals, C6.1 validation regression, W3E4/W4D4 report replay; no dispatch or filesystem action\n",k))
