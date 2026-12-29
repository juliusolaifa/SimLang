args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.4D assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
resolve<-function(s,rev="r1")fn("sl_c14d_resolve")(raw(s),profile,"c14d",rev,"CustomMetric")
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
for(p in c("c1-4c-r2-verify_native.R","w2e1-verify_native.R")){
    status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,p)),shQuote(root),shQuote(lib)))
    check(identical(status,0L))
}
src0<-sl_read(file.path(root,"wave2","CustomMetric.study.siml"));txt<-rawToChar(src0);Encoding(txt)<-"UTF-8"
legacy<-fn("sl_w2e1_contracts")(src0,profile,"c14d","r1")
# Equivalent reusable form of the exact W2E1 inline method. The original
# source remains unchanged and is independently replayed above.
method0<-paste(c("    method Mean {","        output \u03bc\u0302 : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-"    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)"
stopifnot(grepl(method0,txt,fixed=TRUE))
src<-paste(sub(method0,method1,txt,fixed=TRUE),
    "method MeanTemplate {\n input n : \u2115\u208a\n input X : \u211d(n)\n target T : \u211d\n output \u03bc\u0302 : Estimate(T) = mean(X)\n}",sep="\n")
q<-resolve(src)
check(length(q$requests)==2L&&length(q$scenarios)==6L)
getmetric<-function(z)Filter(function(x)x$form=="metric",z$requests)[[1L]]
r<-getmetric(q)
check(identical(fn("sl_i3_canonical")(r$template),fn("sl_i3_canonical")(legacy$template)))
check(identical(names(q$scenarios),sort(vapply(legacy$scenarios,function(s)s$id,character(1)),method="radix")))
check(identical(r$population,"eligible")&&identical(r$denominator_policy,"complete_declared_eligible_cohort"))
check(identical(r$missing_operands,"withhold_point_estimate")&&identical(r$replication_obligation,"pending_replication_contract"))
check(!q$runnable&&!q$scientific_admission&&!q$aggregation_authorized&&!q$uncertainty_authorized&&!q$dispatch_authorized)
for(id in names(q$scenarios)){
    z<-q$scenarios[[id]]
    e<-z[[fn("sl_key_token")(r$key)]]
    u<-Filter(function(x)identical(x$form,"uncertainty"),z)[[1L]]
    check(identical(e$estimate$identity,e$truth$identity)&&identical(e$reference$identity,e$truth$identity))
    check(identical(e$estimate$identity$scope$scenario,id))
    check(identical(e$relation$operation,"error")&&identical(e$relation$result_role,"Error"))
    check(identical(e$reference$admission,"unverified")&&!e$reference_admitted)
    check(is.null(e$value)&&!e$aggregation_authorized)
    check(identical(u$operand,r$key)&&identical(u$status,"UncertaintyPending")&&is.null(u$value))
}
check(isTRUE(fn("sl_c14d_check")(q,raw(src),profile,"c14d","r1","CustomMetric")))
ren<-gsub("RootMeanSquaredError","RenamedMetric",src,fixed=TRUE)
z<-resolve(ren);check(!identical(getmetric(z)$template_key,r$template_key)&&identical(getmetric(z)$template$functional,r$template$functional))
z<-resolve(sub("T = targets.center, estimate = Mean.\u03bc\u0302, truth = reference(targets.center)",
    "truth = reference(targets.center), estimate = Mean.\u03bc\u0302, T = targets.center",src,fixed=TRUE))
check(identical(getmetric(z)$producer,r$producer)&&identical(getmetric(z)$target,r$target))
bad<-function(a,b)sub(a,b,src,fixed=TRUE)
err(resolve(bad("error(estimate, truth)","error(truth, estimate)")),"METRIC_ERROR")
err(resolve(bad("sqrt(\U0001d53c(contribution))","sqrt(contribution)")),"METRIC_STAGE")
err(resolve(bad("Truth(T)","Truth(W)")),"METRIC_ROLE")
err(resolve(bad("truth = reference(targets.center)","truth = Mean.\u03bc\u0302")),"METRIC_REFERENCE")
err(resolve(bad("estimate = Mean.\u03bc\u0302","estimate = Mean.missing")),"METRIC_PORT")
err(resolve(bad("T = targets.center, ","")),"METRIC_ARGUMENTS")
err(resolve(bad("mcse(R)","mcse(U)")),"METRIC_MCSE")
other<-sub("center : \u211d = \u03bc","center : \u211d = \u03bc\n        other : \u211d = \u03bc",src,fixed=TRUE)
err(resolve(sub("reference(targets.center)","reference(targets.other)",other,fixed=TRUE)),"METRIC_TARGET_ALIGNMENT")
err(resolve(sub("T = targets.center","T = targets.other",other,fixed=TRUE)),"METRIC_TARGET_ALIGNMENT")
z<-resolve(bad("[20, 50, 100]","[]"))
check(length(z$scenarios)==0L&&length(z$requests)==2L)
mut<-q;mut$requests[[1L]]$template$functional<-"identity"
err(fn("sl_c14d_check")(mut,raw(src),profile,"c14d","r1","CustomMetric"),"METRIC_REPLAY")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.4D SCOPED NATIVE REUSABLE METRIC BINDING PASS; %d focused assertions plus inherited C1 and W2E1 compatibility; shared template validator, staged functional, exact target/port/reference requests and replay; no admission, aggregation, MCSE or execution\n",k))
