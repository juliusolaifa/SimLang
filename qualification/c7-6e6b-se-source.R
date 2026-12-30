args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E6B assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
raw<-function(s)charToRaw(enc2utf8(s))
txt<-rawToChar(sl_read(file.path(root,"wave2","CustomMetric.study.siml")));Encoding(txt)<-"UTF-8"
method0<-paste(c("    method Mean {","        output μ̂ : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-paste(c("    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)","    method Second = MeanTemplate(n=context.n,X=observed.X,T=targets.center)"),collapse="\n")
src<-paste(sub(method0,method1,txt,fixed=TRUE),
 "method MeanTemplate {\n input n : ℕ₊\n input X : ℝ(n)\n target T : ℝ\n a = mean(X)\n output μ̂ : Estimate(T) = a\n output C : ConfidenceSet(T) = interval(a-1,a+1)\n output S : StandardError(T) = n\n}",sep="\n")
key<-fn("sl_key");path<-fn("sl_i3_path");token<-fn("sl_key_token")
scope<-path("e5b","study","CustomMetric")
sk<-key("study",path("e5b","module","CustomMetric"),"r1")
child<-function(kind,n)key(kind,path(scope,kind,n),"r1")
mk<-child("method","Mean");bk<-child("method","Second");tk<-child("target",path("name","center"))
def<-key("method",path("e5b","module","MeanTemplate"),"r1")
port<-function(m,o)list(producer=m,output=o)
entry<-function(m,o)list(port=port(m,o),target=tk,definition=def,basis="declared_comparison")
ce<-function(m,level)list(port=port(m,"C"),target=tk,level=level,representation="closed_interval",basis="nominal_fixture")
entries<-list(entry(mk,"μ̂"),entry(mk,"C"),entry(mk,"S"),entry(bk,"μ̂"),entry(bk,"C"),entry(bk,"S"))
ces<-list(ce(mk,"0.95"),ce(bk,"0.90"))
md<-function(s=src,es=entries)list(schema="SimLang-C7-estimator-metadata-v0.1",source_sha256=digest::digest(raw(s),algo="sha256",serialize=FALSE),study=sk,entries=es)
cm<-function(s=src,es=ces)list(schema="SimLang-W1D1-metadata-v0.1",source_sha256=digest::digest(raw(s),algo="sha256",serialize=FALSE),study=sk,entries=es)
run<-function(s=src,m=md(s),c=cm(s),rev="r1",o=list(),kn=list())fn("sl_c7_estimator_contracts_local")(raw(s),profile,"e5b",rev,"CustomMetric",m,o,kn,confidence_metadata=c)



z<-run();ids<-names(z$scenarios);rows<-z$information$ordinary$dependency$elaboration$ports$inputs$design$assignments
check(length(ids)==6L&&length(z$inventory)==2L)
args0<-function(s=src,scenario=ids[1L],replicate=1L,method=mk,estimate_output="μ̂",se_output="S",
    obs=list(X=rep(2,as.integer(as.numeric(rows[[scenario]]$n$literal)))),m=md(s),confidence=cm(s),use="se_association")
 list(source=raw(s),profile=profile,namespace="e5b",revision="r1",study="CustomMetric",metadata=m,
      scenario=scenario,replicate=replicate,method=method,estimate_output=estimate_output,se_output=se_output,
      observations=obs,confidence_metadata=confidence,use=use)
fixture<-function(...)do.call(fn("sl_c7_se_source_local"),args0(...))
verify<-function(...,receipt)do.call(fn("sl_c7_se_source_check_local"),c(list(candidate=receipt),args0(...)))
decode<-fn("sl_a4_unhex")
for(sid in ids){
    n<-as.integer(as.numeric(rows[[sid]]$n$literal));x<-rep(c(-1,3),length.out=n);obs<-list(X=x)
    cat("E6B scenario",sid,"n",n,"\n")
    r<-fixture(scenario=sid,obs=obs)
    check(r$status=="SourceFixtureAssociated"&&r$source_binding_verified)
    check(identical(r$relation,fn("sl_d_relation")(z$registry,"se_association",
        r$receipts[["μ̂"]]$role,r$receipts$S$role)))
    check(identical(r$receipts[["μ̂"]]$role$qualifiers$port,r$receipts$S$role$qualifiers$estimator))
    check(identical(r$procedure_id,z$scenarios[[sid]][[token(mk)]]$procedure_id))
    check(identical(decode(r$pair$estimate$payload$items[[1L]]$bits),mean(x)))
    check(identical(decode(r$pair$standard_error$payload$items[[1L]]$bits),as.double(n)))
    check(!r$calibration_established&&!r$scientific_admission&&!r$registered_stochastic_admission&&
        !r$aggregation_authorized&&!r$dispatch_authorized)
    check(identical(r,verify(receipt=r,scenario=sid,obs=obs)))
}
r<-fixture();err(verify(receipt=r,method=bk),"SE_SOURCE_REPLAY")
err(verify(receipt=r,replicate=2L),"SE_SOURCE_REPLAY")
err(verify(receipt=r,scenario=ids[2L]),"SE_SOURCE_REPLAY")
bad<-r;bad$receipts$S$result$outcome$payload$items[[1L]]$bits<-fn("sl_a4_hex")(99)
err(verify(receipt=bad),"SE_SOURCE_REPLAY")
bad<-r;bad$scientific_admission<-TRUE;err(verify(receipt=bad),"SE_SOURCE_REPLAY")
err(fixture(se_output="absent"),"SE_SELECTOR")
err(fixture(use="mcse"),"SE_USE")
err(fixture(obs=list(X=c(1,2))),"INTERVAL_OBSERVATION")
err(fixture(replicate=2001L),"INTEGER")
bad<-md();bad$source_sha256<-paste(rep("0",64),collapse="");err(fixture(m=bad),"ESTIMATOR_METADATA")
negative<-sub("output S : StandardError(T) = n","output S : StandardError(T) = -1",src,fixed=TRUE)
err(run(negative),"SE_CARRIER")
ambiguous<-sub("output S : StandardError(T) = n","output other : Estimate(T) = a\n output S : StandardError(T) = n",src,fixed=TRUE)
err(run(ambiguous),"SE_DECLARATION")
wrongmetric<-sub("estimate = Mean.μ̂","estimate = Mean.S",src,fixed=TRUE)
err(run(wrongmetric),"METRIC_PORT")
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E6B SCOPED NATIVE SOURCE STANDARD ERROR ASSOCIATION PASS; %d focused assertions; exact invocation and represented paired source replay, no calibration or registered admission\n",k))
