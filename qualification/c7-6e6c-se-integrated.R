args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E6C assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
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




# Two distinct reusable definitions, each with Estimate, ConfidenceSet
# and StandardError ports for the same target. No stochastic admission.
s<-sub("method Second = MeanTemplate(","method Second = ShiftTemplate(",src,fixed=TRUE)
s<-paste(s,"method ShiftTemplate {\n input n : ℕ₊\n input X : ℝ(n)\n target T : ℝ\n a = mean(X)+1\n output μ̂ : Estimate(T) = a\n output C : ConfidenceSet(T) = interval(a-2,a+2)\n output S : StandardError(T) = 2\n}",sep="\n")
def2<-key("method",path("e5b","module","ShiftTemplate"),"r1")
es<-entries;for(i in 4:6)es[[i]]$definition<-def2
m2<-md(s,es);c2<-cm(s)
q<-run(s,m2,c2);ids<-names(q$scenarios);rows<-q$information$ordinary$dependency$elaboration$ports$inputs$design$assignments
check(length(ids)==6L&&length(q$inventory)==2L)
check(!q$scientific_admission&&!q$runnable&&!q$dispatch_authorized)
keys<-c(token(mk),token(bk))
check(q$inventory[[keys[1L]]]$procedure_id!=q$inventory[[keys[2L]]]$procedure_id)
check(identical(q$inventory[[keys[1L]]]$identity$definition,def)&&identical(q$inventory[[keys[2L]]]$identity$definition,def2))
args0<-function(source=s,scenario=ids[1L],replicate=1L,method=mk,obs=list(X=rep(2,as.integer(as.numeric(rows[[scenario]]$n$literal)))),metadata=m2,confidence=c2)
 list(source=raw(source),profile=profile,namespace="e5b",revision="r1",study="CustomMetric",metadata=metadata,
      scenario=scenario,replicate=replicate,method=method,observations=obs,confidence_metadata=confidence)
pair<-function(...)do.call(fn("sl_c7_se_source_local"),c(args0(...),list(estimate_output="μ̂",se_output="S")))
verify<-function(...,receipt)do.call(fn("sl_c7_se_source_check_local"),c(list(candidate=receipt),args0(...),list(estimate_output="μ̂",se_output="S")))
interval<-function(...)do.call(fn("sl_c7_interval_fixture_local"),c(args0(...),list(output="C",use="representation")))
decode<-fn("sl_a4_unhex")
for(sid in ids){
    n<-as.integer(as.numeric(rows[[sid]]$n$literal));x<-rep(c(-2,4),length.out=n);obs<-list(X=x)
    cat("E6C scenario",sid,"n",n,"\n")
    a<-pair(scenario=sid,obs=obs);b<-pair(scenario=sid,method=bk,obs=obs)
    ia<-interval(scenario=sid,obs=obs);ib<-interval(scenario=sid,method=bk,obs=obs)
    check(a$status=="SourceFixtureAssociated"&&b$status=="SourceFixtureAssociated")
    check(ia$status=="RepresentedInterval"&&ib$status=="RepresentedInterval")
    check(identical(a$procedure_id,ia$procedure_id)&&identical(b$procedure_id,ib$procedure_id)&&a$procedure_id!=b$procedure_id)
    check(identical(a$contract_id,ia$contract_id)&&identical(b$contract_id,ib$contract_id))
    check(identical(a$unit,ia$unit)&&identical(b$unit,ib$unit))
    check(identical(a$receipts[["μ̂"]]$role$identity,ia$receipt$role$identity)&&
          identical(b$receipts[["μ̂"]]$role$identity,ib$receipt$role$identity))
    check(identical(a$receipts$S$role$identity,b$receipts$S$role$identity)&&
          !identical(a$receipts$S$role$qualifiers$port,b$receipts$S$role$qualifiers$port))
    check(identical(a$receipts$S$role$qualifiers$estimator,a$receipts[["μ̂"]]$role$qualifiers$port)&&
          identical(b$receipts$S$role$qualifiers$estimator,b$receipts[["μ̂"]]$role$qualifiers$port))
    check(identical(decode(a$pair$estimate$payload$items[[1L]]$bits),mean(x))&&
          identical(decode(b$pair$estimate$payload$items[[1L]]$bits),mean(x)+1))
    check(identical(decode(a$pair$standard_error$payload$items[[1L]]$bits),as.double(n))&&
          identical(decode(b$pair$standard_error$payload$items[[1L]]$bits),2))
    check(identical(c(decode(ia$representation$lower_bits),decode(ia$representation$upper_bits)),mean(x)+c(-1,1))&&
          identical(c(decode(ib$representation$lower_bits),decode(ib$representation$upper_bits)),mean(x)+1+c(-2,2)))
    check(is.null(ia$reference)&&is.null(ib$reference)&&is.null(ia$membership)&&is.null(ib$membership))
    check(all(vapply(list(a,b),function(r)r$source_binding_verified&&!r$calibration_established&&
          !r$scientific_admission&&!r$registered_stochastic_admission&&!r$aggregation_authorized&&!r$dispatch_authorized,logical(1))))
    check(identical(b,verify(receipt=b,scenario=sid,method=bk,obs=obs)))
    err(verify(receipt=a,scenario=sid,method=bk,obs=obs),"SE_SOURCE_REPLAY")
    bad<-a;bad$receipts$S<-b$receipts$S
    err(verify(receipt=bad,scenario=sid,obs=obs),"SE_SOURCE_REPLAY")
}
r<-pair();bad<-r;bad$pair$scientific_admission<-TRUE;err(verify(receipt=bad),"SE_SOURCE_REPLAY")
err(verify(receipt=r,replicate=2L),"SE_SOURCE_REPLAY")
bad<-m2;bad$entries[[6L]]$definition<-def;err(pair(metadata=bad),"ESTIMATOR_DEFINITION")
# An inexact decimal must retain its numerical receipt but cannot be
# promoted to an exact represented association.
rounded<-sub("output S : StandardError(T) = n","output S : StandardError(T) = 0.1",s,fixed=TRUE)
rr<-pair(source=rounded,metadata=md(rounded,es),confidence=cm(rounded))
check(rr$status=="UnresolvedRepresentation"&&is.null(rr$pair)&&rr$source_binding_verified)
check(rr$receipts$S$status=="Available"&&!rr$scientific_admission&&!rr$calibration_established)
# Zero is a valid represented standard error, not evidence of calibration.
zero<-sub("output S : StandardError(T) = n","output S : StandardError(T) = 0",s,fixed=TRUE)
rz<-pair(source=zero,metadata=md(zero,es),confidence=cm(zero))
check(rz$status=="SourceFixtureAssociated"&&identical(decode(rz$pair$standard_error$payload$items[[1L]]$bits),0))
check(!rz$calibration_established&&!rz$registered_stochastic_admission)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E6C SCOPED NATIVE INTEGRATED STANDARD ERROR RECONCILIATION PASS; %d focused assertions; two definitions, six scenarios, estimator/interval/SE custody and exactness isolation, ST31/OP55 scoped only\n",k))
