args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns);profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C4.6 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
raw<-function(s)charToRaw(enc2utf8(s))
resolve<-function(s,rev="r1")fn("sl_c14d_resolve")(raw(s),profile,"c14d",rev,"CustomMetric")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("performance.R","w2e-performance.R","w2e-realization.R")){
 h<-readLines(file.path(root,"c4-6-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c4-6-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c4-6-reference",p),old)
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

r<-Filter(function(x)x$form=="metric",q$requests)[[1L]]
p<-fn("sl_c4_metric_profile");reduce<-fn("sl_c4_metric_template_reduce")
check(identical(p(r$template),p(legacy$template)))
check(!p(r$template)$scientific_admission&&!q$scientific_admission&&!q$aggregation_authorized)
check(isTRUE(fn("sl_c14d_check")(q,raw(src),profile,"c14d","r1","CustomMetric")))
for(id in names(q$scenarios)){
 e<-q$scenarios[[id]][[fn("sl_key_token")(r$key)]]
 check(identical(e$estimate$identity,e$truth$identity)&&identical(e$reference$identity,e$truth$identity))
 check(!e$reference_admitted&&!e$aggregation_authorized&&is.null(e$value))
 check(identical(p(e$contract$template),p(legacy$template)))
}
ren<-resolve(gsub("RootMeanSquaredError","RenamedMetric",src,fixed=TRUE))
r2<-Filter(function(x)x$form=="metric",ren$requests)[[1L]]
check(!identical(r2$template_key,r$template_key)&&identical(p(r2$template),p(r$template)))
check(err(resolve(sub("error(estimate, truth)","error(truth, estimate)",src,fixed=TRUE))))
check(err(resolve(sub("Truth(T)","Truth(W)",src,fixed=TRUE))))
for(field in c("contribution","functional","contribution_stage","functional_stage","contribution_type","value_type")){
 bad<-r$template;bad[[field]]<-"unsupported";check(err(p(bad)))
}
hex<-fn("sl_a4_hex");decode<-fn("sl_a4_unhex");square<-fn("sl_c4_metric_square")
for(i in -10:10)for(j in -10:10){
 a<-as.double(i)/4;b<-as.double(j)/8
 z<-square(hex(a),hex(b))
 check(identical(z,old$sl_w2e2_square_local(hex(a),hex(b))))
 check(z$status=="RegisteredAdmitted"&&decode(z$squared_error_bits)==(a-b)^2)
}
for(a in c(1e308,1e-300))check(square(hex(a),hex(0.0))$status=="ContributionUnavailable")
g<-expand.grid(rep(list(c(NA_real_,0,1,4)),3),stringsAsFactors=FALSE)
for(i in seq_len(nrow(g))){
 v<-as.double(unlist(g[i,],use.names=FALSE))
 for(n in sum(!is.na(v)):3L){
  n<-as.integer(n);z<-reduce(r$template,v,3L,n)
  check(identical(z,old$sl_w2e3_reduce_local(v,3L,n)))
  check(identical(z,reduce(legacy$template,v,3L,n)))
  if(!anyNA(v))check(isTRUE(all.equal(z$value,sqrt(sum(v)/3),tolerance=2e-14)))
 }
}
check(err(reduce(r$template,c(-1,1),2L,2L)))
# The C1 binder has no scientific admission; do not execute reusable method
# templates through an unqualified dispatcher. W2E is the existing realized
# source path, independently checked by its historical actual-unit suite.
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"w2e3-verify_native.R")),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C4.6 SCOPED NATIVE REUSABLE METRIC PASS; %d focused assertions; C1 source binding descriptor parity, renamed template and incompatible role controls, represented square and complete cohort parity, actual W2E3 regression; no general template execution or scientific admission\n",k))
