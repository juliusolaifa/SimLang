args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E7C assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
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
hex<-fn("sl_a4_hex");cmp<-fn("sl_c7_signed_decimal_cmp_local");dec<-function(x)fn("sl_b_scalar")(x)$exact
# Independent signed integer and finite-decimal ordering controls.
values<-c("-10","-2","-1.01","-1","-0.1","0","0.1","1","1.01","2","10")
for(i in seq_along(values))for(j in seq_along(values))
    check(cmp(dec(values[i]),dec(values[j]))==sign(i-j))
args0<-function(s=src,scenario=ids[1L],replicate=1L,method=mk,output="C",
    obs=list(X=rep(0,as.integer(as.numeric(rows[[scenario]]$n$literal)))),
    lo=-1,hi=1,metadata=md(s),confidence=cm(s))
 list(source=raw(s),profile=profile,namespace="e5b",revision="r1",study="CustomMetric",metadata=metadata,
      confidence_metadata=confidence,scenario=scenario,replicate=replicate,method=method,output=output,
      observations=obs,lower_bits=hex(lo),upper_bits=hex(hi))
view<-function(...)do.call(fn("sl_c7_source_enclosure_local"),args0(...))
verify<-function(...,receipt)do.call(fn("sl_c7_source_enclosure_check_local"),c(list(candidate=receipt),args0(...)))
safe<-function(r)check(r$enclosure_validated&&!r$scientific_admission&&!r$registered_stochastic_admission&&
    !r$scientific_failure_admitted&&!r$aggregation_authorized&&!r$dispatch_authorized&&!r$calibration_established)
for(sid in ids){
    theta<-as.numeric(rows[[sid]][["μ"]]$literal)
    n<-as.integer(as.numeric(rows[[sid]]$n$literal))
    a<-view(scenario=sid,lo=theta,hi=theta)
    check(a$status=="ValidatedFixtureMembership"&&a$membership==1L&&a$receipt$membership==1L)
    b<-view(scenario=sid,lo=-2,hi=2)
    check(b$status=="ValidatedFixtureBounds"&&is.null(b$membership)&&b$membership_bounds$lower==0L&&b$membership_bounds$upper==1L)
    d<-view(scenario=sid,lo=theta,hi=theta,obs=list(X=rep(4,n)))
    check(d$status=="ValidatedFixtureMembership"&&d$membership==0L)
    safe(a);safe(b);safe(d)
    check(identical(a,verify(receipt=a,scenario=sid,lo=theta,hi=theta)))
    err(view(scenario=sid,lo=theta+1,hi=theta+2),"REFERENCE_ENCLOSURE")
}
# Nonbinary decimal truth: a nearest rounded singleton is not a valid
# enclosure. Exact decimal containment must distinguish both signs.
for(lit in c("0.1","-0.1")){
    s<-sub("center : ℝ = μ",paste0("center : ℝ = ",lit),src,fixed=TRUE)
    x<-as.numeric(lit)
    err(view(s=s,lo=x,hi=x),"REFERENCE_ENCLOSURE")
    a<-view(s=s,lo=-0.125,hi=0.125)
    check(a$receipt$reference$status=="ReferenceUnavailable")
    check(a$status=="ValidatedFixtureMembership"&&a$membership==1L)
    safe(a)
}
err(view(lo=1,hi=-1),"REFERENCE_ORDER")
r<-view();err(verify(receipt=r,replicate=2L),"REFERENCE_REPLAY")
err(verify(receipt=r,method=bk),"REFERENCE_REPLAY")
err(verify(receipt=r,lo=-2,hi=2),"REFERENCE_REPLAY")
bad<-r;bad$membership<-0L;err(verify(receipt=bad),"REFERENCE_REPLAY")
bad<-r;bad$scientific_failure_admitted<-TRUE;err(verify(receipt=bad),"REFERENCE_REPLAY")
bad<-r;bad$reference$exact_decimal<-dec("123");err(verify(receipt=bad),"REFERENCE_REPLAY")
s<-sub("interval(a-1,a+1)","interval(a+1,a-1)",src,fixed=TRUE)
d<-view(s=s)
check(d$status=="OperandUnavailable"&&is.null(d$membership)&&is.null(d$membership_bounds));safe(d)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E7C SCOPED NATIVE SOURCE ENCLOSURE PASS; %d focused assertions; exact decimal containment, bounded fixture membership and withholding; no terminal failure or general reference admission\n",k))
