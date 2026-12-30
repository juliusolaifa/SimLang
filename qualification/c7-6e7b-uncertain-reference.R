args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E7B assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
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
hex<-fn("sl_a4_hex")
kernel<-fn("sl_c7_bounded_membership_local")
# Independent exhaustive small integer closed-interval enumeration.
for(a in -2:2)for(b in a:2)for(l in -2:2)for(u in l:2){
    expected<-as.integer(a<=seq(l,u)&seq(l,u)<=b)
    r<-kernel(hex(a),hex(b),hex(l),hex(u))
    check(r$lower==min(expected)&&r$upper==max(expected))
}
err(kernel(hex(1),hex(0),hex(0),hex(1)),"REFERENCE_ORDER")
err(kernel(hex(0),hex(1),hex(1),hex(0)),"REFERENCE_ORDER")
ref<-function(scenario=ids[1L],form="Bounded"){
    role<-z$scenarios[[scenario]][[token(mk)]]$outputs$C$role
    fn("sl_d_reference")(z$registry,role$identity,form,"fixture_enclosure","caller_premise")
}
enc<-function(l,u)list(evidence_id="fixture_enclosure",lower_bits=hex(l),upper_bits=hex(u))
args0<-function(s=src,scenario=ids[1L],replicate=1L,method=mk,output="C",
    obs=list(X=rep(0,as.integer(as.numeric(rows[[scenario]]$n$literal)))),
    reference=ref(scenario),enclosure=enc(-1,1),use="covers",metadata=md(s),confidence=cm(s))
 list(source=raw(s),profile=profile,namespace="e5b",revision="r1",study="CustomMetric",metadata=metadata,
      confidence_metadata=confidence,scenario=scenario,replicate=replicate,method=method,output=output,
      observations=obs,reference=reference,enclosure=enclosure,use=use)
view<-function(...)do.call(fn("sl_c7_uncertain_reference_local"),args0(...))
verify<-function(...,receipt)do.call(fn("sl_c7_uncertain_reference_check_local"),c(list(candidate=receipt),args0(...)))
safe<-function(r)check(!r$reference_admitted&&!r$scientific_admission&&!r$aggregation_authorized&&
    !r$dispatch_authorized&&!r$calibration_established&&is.null(r$membership))
for(sid in ids){
    a<-view(scenario=sid);b<-view(scenario=sid,enclosure=enc(2,3));d<-view(scenario=sid,enclosure=enc(1,2))
    check(a$status=="CertainCoveredConditional"&&a$conditional_membership_bounds$lower==1L)
    check(b$status=="CertainNotCoveredConditional"&&b$conditional_membership_bounds$upper==0L)
    check(d$status=="IndeterminateConditional"&&d$conditional_membership_bounds$lower==0L&&d$conditional_membership_bounds$upper==1L)
    safe(a);safe(b);safe(d)
    check(identical(a,verify(receipt=a,scenario=sid)))
}
for(form in c("Approximate","Estimated","Unknown")){
    r<-view(reference=ref(form=form),enclosure=NULL)
    check(r$status=="ReferenceUnavailable"&&is.null(r$conditional_membership_bounds));safe(r)
    err(view(reference=ref(form=form)),"REFERENCE_EVIDENCE")
}
err(view(reference=ref(ids[2L])),"REFERENCE_ALIGNMENT")
err(view(reference=ref(form="Exact"),enclosure=NULL),"REFERENCE_FORM")
bad<-enc(-1,1);bad$evidence_id<-"different";err(view(enclosure=bad),"REFERENCE_EVIDENCE")
err(view(enclosure=enc(1,-1)),"REFERENCE_ORDER")
err(view(use="error"),"REFERENCE_USE")
r<-view();err(verify(receipt=r,method=bk),"REFERENCE_REPLAY")
err(verify(receipt=r,replicate=2L),"REFERENCE_REPLAY")
err(verify(receipt=r,enclosure=enc(0,1)),"REFERENCE_REPLAY")
bad<-r;bad$reference_admitted<-TRUE;err(verify(receipt=bad),"REFERENCE_REPLAY")
bad<-r;bad$conditional_membership_bounds$upper<-0L;err(verify(receipt=bad),"REFERENCE_REPLAY")
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E7B SCOPED NATIVE UNCERTAIN REFERENCE PASS; %d focused assertions; conditional bounded coverage, exact identity and explicit withholding, no reference admission\n",k))
