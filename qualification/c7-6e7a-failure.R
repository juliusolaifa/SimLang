args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E7A assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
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
n<-as.integer(as.numeric(rows[[ids[1L]]]$n$literal))
args0<-function(s=src,scenario=ids[1L],replicate=1L,method=mk,output="C",obs=list(X=rep(0,n)),use="failure_evidence",metadata=md(s),confidence=cm(s))
 list(source=raw(s),profile=profile,namespace="e5b",revision="r1",study="CustomMetric",metadata=metadata,
      confidence_metadata=confidence,scenario=scenario,replicate=replicate,method=method,output=output,
      observations=obs,use=use)
view<-function(...)do.call(fn("sl_c7_failure_fixture_local"),args0(...))
verify<-function(...,receipt)do.call(fn("sl_c7_failure_fixture_check_local"),c(list(candidate=receipt),args0(...)))
safe<-function(r)check(is.null(r$failure_event)&&is.null(r$denominator)&&is.null(r$penalty)&&
    !r$scientific_failure_admitted&&!r$registered_stochastic_admission&&!r$aggregation_authorized&&!r$dispatch_authorized&&
    r$applicability$scientific_failure=="Unresolved")
for(sid in ids){
    nn<-as.integer(as.numeric(rows[[sid]]$n$literal));obs<-list(X=rep(0,nn))
    a<-view(scenario=sid,obs=obs);b<-view(scenario=sid,obs=obs,use="covers");d<-view(scenario=sid,obs=obs,use="representation")
    check(a$status=="FixtureDispositionRecorded"&&a$numerical_status=="Available"&&a$disposition_evidence_recorded)
    check(b$status=="FixtureAdmitted"&&b$membership==1L)
    check(d$status=="RepresentedInterval"&&is.null(d$membership)&&is.null(a$membership))
    check(identical(a$receipt,d$receipt)&&identical(a$unit,b$unit)&&identical(a$port,b$port))
    safe(a);safe(b);safe(d)
    check(identical(a,verify(receipt=a,scenario=sid,obs=obs)))
}
# Source-valid but reversed interval: numerical diagnostic, not terminal
# scientific failure. Runtime domain violation depends on source inputs.
s<-sub("interval(a-1,a+1)","interval(a+1,a-1)",src,fixed=TRUE)
r<-view(s=s)
check(r$numerical_status=="Diagnostic"&&r$status=="FixtureDispositionRecorded")
check(!is.null(r$numerical_evidence)&&is.null(r$membership));safe(r)
r2<-view(s=s,use="covers")
check(r2$numerical_status=="Diagnostic"&&r2$status!="FixtureAdmitted"&&is.null(r2$membership));safe(r2)
# No inference of terminal failure from a representational overflow.
s2<-sub("interval(a-1,a+1)","interval(a*a,a*a)",src,fixed=TRUE)
r3<-view(s=s2,obs=list(X=rep(1e200,n)))
check(r3$numerical_status %in% c("Unavailable","Diagnostic")&&r3$status=="FixtureDispositionRecorded")
safe(r3)
r<-view();err(verify(receipt=r,use="covers"),"FAILURE_REPLAY")
err(verify(receipt=r,method=bk),"FAILURE_REPLAY")
err(verify(receipt=r,replicate=2L),"FAILURE_REPLAY")
bad<-r;bad$failure_event<-TRUE;err(verify(receipt=bad),"FAILURE_REPLAY")
bad<-r;bad$scientific_failure_admitted<-TRUE;err(verify(receipt=bad),"FAILURE_REPLAY")
bad<-r;bad$applicability$scientific_failure<-"Applicable";err(verify(receipt=bad),"FAILURE_REPLAY")
err(view(use="penalty"),"FAILURE_USE")
err(view(obs=list(X=c(1,2))),"INTERVAL_OBSERVATION")
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E7A SCOPED NATIVE PER-USE FAILURE EVIDENCE PASS; %d focused assertions; replayed fixture dispositions, explicit unresolved failure applicability, no terminal failure admission or penalty\n",k))
