args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E5C assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
raw<-function(s)charToRaw(enc2utf8(s))
txt<-rawToChar(sl_read(file.path(root,"wave2","CustomMetric.study.siml")));Encoding(txt)<-"UTF-8"
method0<-paste(c("    method Mean {","        output μ̂ : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-paste(c("    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)","    method Second = MeanTemplate(n=context.n,X=observed.X,T=targets.center)"),collapse="\n")
src<-paste(sub(method0,method1,txt,fixed=TRUE),
 "method MeanTemplate {\n input n : ℕ₊\n input X : ℝ(n)\n target T : ℝ\n a = mean(X)\n output μ̂ : Estimate(T) = a\n output C : ConfidenceSet(T) = interval(a-1,a+1)\n}",sep="\n")
key<-fn("sl_key");path<-fn("sl_i3_path");token<-fn("sl_key_token")
scope<-path("e5b","study","CustomMetric")
sk<-key("study",path("e5b","module","CustomMetric"),"r1")
child<-function(kind,n)key(kind,path(scope,kind,n),"r1")
mk<-child("method","Mean");bk<-child("method","Second");tk<-child("target",path("name","center"))
def<-key("method",path("e5b","module","MeanTemplate"),"r1")
port<-function(m,o)list(producer=m,output=o)
entry<-function(m,o)list(port=port(m,o),target=tk,definition=def,basis="declared_comparison")
ce<-function(m,level)list(port=port(m,"C"),target=tk,level=level,representation="closed_interval",basis="nominal_fixture")
entries<-list(entry(mk,"μ̂"),entry(mk,"C"),entry(bk,"μ̂"),entry(bk,"C"))
ces<-list(ce(mk,"0.95"),ce(bk,"0.90"))
md<-function(s=src,es=entries)list(schema="SimLang-C7-estimator-metadata-v0.1",source_sha256=digest::digest(raw(s),algo="sha256",serialize=FALSE),study=sk,entries=es)
cm<-function(s=src,es=ces)list(schema="SimLang-W1D1-metadata-v0.1",source_sha256=digest::digest(raw(s),algo="sha256",serialize=FALSE),study=sk,entries=es)
run<-function(s=src,m=md(s),c=cm(s),rev="r1",o=list(),kn=list())fn("sl_c7_estimator_contracts_local")(raw(s),profile,"e5b",rev,"CustomMetric",m,o,kn,confidence_metadata=c)

z<-run();reg<-z$registry;ids<-names(z$scenarios)
args0<-function(s=src,scenario=ids[1L],replicate=1L,method=mk,output="C",obs=list(X=rep(0,20L)),use="covers",m=md(s),c=cm(s),revision="r1")
 list(raw(s),profile,"e5b",revision,"CustomMetric",m,c,scenario,replicate,method,output,obs,use)
fixture<-function(...)do.call(fn("sl_c7_interval_fixture_local"),args0(...))
verify<-function(candidate,...)do.call(fn("sl_c7_interval_fixture_check_local"),c(list(candidate),args0(...)))
decode<-fn("sl_a4_unhex")

# One frozen failing case; no statistical qualification inferred.
sid<-ids[1L]
row<-z$information$ordinary$dependency$elaboration$ports$inputs$design$assignments[[sid]]
n<-as.integer(as.numeric(row$n$literal));theta<-as.numeric(row[["μ"]]$literal)
shift<--2;obs<-list(X=rep(theta+shift,n))
cat("E5C-R1 DIAGNOSTIC: original first fixture\n")
print(list(scenario=sid,n=n,theta=theta,shift=shift,expected_endpoints=c(mean(obs$X)-1,mean(obs$X)+1),expected_membership=0L))
r<-fixture(scenario=sid,obs=obs)
print(list(status=r$status,numerical_status=r$receipt$status,membership=r$membership,
    representation=r$representation,reference_status=r$reference$status,
    reference_outcome=r$reference$outcome,blocked_by=r$receipt$blocked_by,
    result_status=r$receipt$result$status,result_outcome=r$receipt$result$outcome,
    element_exactness=r$receipt$result$element_exactness))
cat("E5C-R1 DIAGNOSTIC: source extraction and base-session inputs\n")
m<-z$scenarios[[sid]][[token(mk)]]
body<-fn("sl_reg_get")(reg,m$identity$definition,"method")$payload$body
txt0<-rawToChar(raw(src));Encoding(txt0)<-"UTF-8"
for(stmt in body)if(stmt$tag %in% c("binding","output"))print(list(name=stmt$name,source=fn("sl_5d_text")(txt0,stmt$expression)))
print(lapply(r$input_evidence$env,function(b)b$type))
print(lapply(r$input_evidence$inputs,function(o)list(status=o$status,type=o$type,origin=o$provenance$origin,first_item=o$payload$items[[1L]])))
# Compare exact same base and source independently at each shared layer.
b<-fn("sl_e4_evaluate")(r$input_evidence,"mean(X)",profile,id="diagnose_mean")
print(list(layer="I4E_mean",status=b$status,outcome=b$outcome,exactness=b$element_exactness))
s<-fn("sl_w1c4_start")(r$input_evidence,profile)
a<-fn("sl_w1c4_bind")(s,"a","mean(X)",profile)
print(list(layer="W1C4_binding",status=a$status,schema=a$schema,code=a$code,context=a$context,result=a$result$outcome))
if(identical(a$status,"Committed")){
    for(expr in c("a","a-1","a+1","interval(a-1,a+1)")){
        v<-fn("sl_w1c4_evaluate")(a$session,expr,profile,id="diagnose_expression")
        print(list(layer="W1C4_expression",expression=expr,status=v$status,outcome=v$outcome,exactness=v$element_exactness))
    }
}
cat("E5C-R1 DIAGNOSTIC: fixed-dimension comparison (independent controlled input type)\n")
env<-r$input_evidence$env;inputs<-r$input_evidence$inputs
t<-fn("sl_c_type")("Real",list(fn("sl_c_dim")(n)))
env$X<-fn("sl_c_binding")(t,authorized=TRUE)
inputs$X<-fn("sl_a4_realize")(t,as.list(obs$X),"native","fixture:X",n)
base<-fn("sl_e4_start")(env,inputs,profile)
print(list(layer="fixed_dimension_session",status=base$status,schema=base$schema,code=base$code,context=base$context))
if(identical(base$schema,"SimLang-I4E-session-v0.1")){
    b<-fn("sl_e4_evaluate")(base,"mean(X)",profile,id="diagnose_fixed_mean")
    print(list(layer="fixed_dimension_mean",status=b$status,outcome=b$outcome,exactness=b$element_exactness))
}
repv<-fixture(scenario=sid,obs=obs,use="representation")
print(list(layer="representation_only",status=repv$status,numerical_status=repv$receipt$status,representation=repv$representation))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat("E5C-R1 DIAGNOSTIC COMPLETE; no scientific qualification claimed\n")
# Preserve the original acceptance condition, not a diagnostic PASS.
check(r$status=="FixtureAdmitted"&&identical(r$membership,as.integer(abs(shift)<=1)))
