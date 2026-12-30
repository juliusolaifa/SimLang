args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E5C-R2 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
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
rows<-z$information$ordinary$dependency$elaboration$ports$inputs$design$assignments
n0<-as.integer(as.numeric(rows[[ids[1L]]]$n$literal))
args0<-function(s=src,scenario=ids[1L],replicate=1L,method=mk,output="C",obs=list(X=rep(0,n0)),use="covers",m=md(s),c=cm(s),revision="r1")
 list(raw(s),profile,"e5b",revision,"CustomMetric",m,c,scenario,replicate,method,output,obs,use)
fixture<-function(...)do.call(fn("sl_c7_interval_fixture_local"),args0(...))
verify<-function(candidate,...)do.call(fn("sl_c7_interval_fixture_check_local"),c(list(candidate),args0(...)))
decode<-fn("sl_a4_unhex")
# Original registry is intentionally span-free; source AST is exact and
# carries byte offsets even after Unicode identifiers earlier in the module.
rec<-fn("sl_reg_get")(reg,def,"method")$payload
d<-fn("sl_c7_method_source_local")(raw(src),profile,"e5b","r1",reg,def)
check(identical(fn("sl_i3_canonical")(fn("sl_ast_payload")(d)),rec))
b<-Filter(function(x)x$tag=="binding",d$body)[[1L]]
o<-Filter(function(x)x$tag=="output"&&x$name=="C",d$body)[[1L]]
check(!is.null(b$expression$span)&&!is.null(o$expression$span))
check(identical(fn("sl_5d_text")(src,b$expression),"mean(X)"))
check(identical(fn("sl_5d_text")(src,o$expression),"interval(a-1,a+1)"))
check(is.null(Filter(function(x)x$tag=="binding",rec$body)[[1L]]$expression$span))
err(fn("sl_c7_method_source_local")(raw(sub("interval(a-1,a+1)","interval(a-2,a+2)",src,fixed=TRUE)),profile,"e5b","r1",reg,def),"METHOD_SOURCE")
err(fn("sl_c7_method_source_local")(raw(src),profile,"e5b","r1",reg,mk),"METHOD_SOURCE")
err(fn("sl_c7_method_source_local")(raw(src),profile,"e5b","r2",reg,def),"METHOD_SOURCE")
for(sid in ids){
 row<-z$information$ordinary$dependency$elaboration$ports$inputs$design$assignments[[sid]]
 n<-as.integer(as.numeric(row$n$literal));theta<-as.numeric(row[["μ"]]$literal)
 for(shift in c(-2,-1,0,1,2)){
   x<-rep(theta+shift,n);obs<-list(X=x)
   r<-fixture(scenario=sid,obs=obs)
   if(!identical(r$status,"FixtureAdmitted")||!identical(r$membership,as.integer(abs(shift)<=1)))
       print(list(scenario=sid,n=n,theta=theta,shift=shift,status=r$status,
           numerical_status=r$receipt$status,blocked=r$receipt$blocked_by,result=r$receipt$result$outcome,
           reference_status=r$reference$status,representation=r$representation,membership=r$membership))
   check(r$status=="FixtureAdmitted"&&identical(r$membership,as.integer(abs(shift)<=1)))
   check(identical(decode(r$representation$lower_bits),mean(x)-1)&&identical(decode(r$representation$upper_bits),mean(x)+1))
   check(r$reference$status=="FixtureExactReference"&&identical(r$reference$role$identity,r$receipt$role$identity))
   check(identical(r$receipt$role,z$scenarios[[sid]][[token(mk)]]$outputs$C$role))
   check(!r$calibration_established&&!r$registered_stochastic_admission&&!r$aggregation_authorized&&!r$dispatch_authorized)
   if(shift==0){
      check(identical(r,verify(r,scenario=sid,obs=obs)))
      rr<-fixture(scenario=sid,method=bk,obs=obs)
      check(identical(r$membership,rr$membership)&&!identical(r$procedure_id,rr$procedure_id))
      check(!identical(r$receipt$role$qualifiers$level,rr$receipt$role$qualifiers$level))
      repv<-fixture(scenario=sid,obs=obs,use="representation")
      check(repv$status=="RepresentedInterval"&&is.null(repv$membership)&&is.null(repv$reference)&&is.null(repv$relation))
      check(identical(repv$representation,r$representation))
   }
 }
}
# Non-binary-exact source decimal withholds membership, not the interval.
s2<-sub("[0, 1]","[0.1, 1]",src,fixed=TRUE)
q<-run(s2);rows2<-q$information$ordinary$dependency$elaboration$ports$inputs$design$assignments
# Independent exact decimal specification: 1 times 10^(-1).
# C1.3A deliberately stores the equivalent spelling "1e-1".
expected_decimal<-list(sign=1L,digits="1",exponent=-1L)
canon<-fn("sl_i3_canonical")
hits<-names(rows2)[vapply(rows2,function(row)
    identical(canon(row[["μ"]]$exact),canon(expected_decimal)),logical(1))]
check(length(hits)==3L&&all(hits %in% names(q$scenarios)))
sid<-hits[1L]
row<-rows2[[sid]]
check(identical(canon(row[["μ"]]$exact),canon(expected_decimal)))
check(identical(canon(fn("sl_b_decimal")(row[["μ"]]$literal)),canon(expected_decimal)))
check(identical(row[["μ"]]$literal,"1e-1"))
check(identical(canon(fn("sl_b_decimal")("0.100")),canon(expected_decimal)))
n<-as.integer(as.numeric(row$n$literal));obs<-list(X=rep(0,n))
r<-fixture(s=s2,scenario=sid,obs=obs)
check(r$status=="ReferenceUnavailable"&&is.null(r$membership)&&!is.null(r$representation))
check(identical(canon(r$reference$exact_decimal),canon(expected_decimal)))
check(r$reference$status=="ReferenceUnavailable"&&
    !identical(r$reference$outcome$payload$items[[1L]]$relation,"exact"))
check(fixture(s=s2,scenario=sid,obs=obs,use="representation")$status=="RepresentedInterval")
# Source-bound literal target is also supported, independent of design truth.
s3<-sub("center : ℝ = μ","center : ℝ = 2",src,fixed=TRUE)
q<-run(s3);sid<-names(q$scenarios)[1L];row<-q$information$ordinary$dependency$elaboration$ports$inputs$design$assignments[[sid]]
n<-as.integer(as.numeric(row$n$literal))
r<-fixture(s=s3,scenario=sid,obs=list(X=rep(2,n)))
check(r$status=="FixtureAdmitted"&&r$membership==1L&&length(r$reference$role$identity$context)==0L)
# Realized reversed interval: no clipping or endpoint swap.
s4<-sub("interval(a-1,a+1)","interval(a,-a)",src,fixed=TRUE)
r<-fixture(s=s4,obs=list(X=rep(2,n0)))
check(r$status %in% c("Unavailable","Diagnostic")&&is.null(r$representation)&&is.null(r$membership))
# Wrong selectors, observations and per-use receipt mutations.
r<-fixture()
err(fixture(output="μ̂"),"INTERVAL_PORT")
err(fixture(scenario="absent"),"INTERVAL_SELECTOR")
bad<-mk;bad$revision<-"r2";err(fixture(method=bad),"INTERVAL_SELECTOR")
err(fixture(replicate=2001L))
err(fixture(obs=list(X=rep(0,n0-1L))),"INTERVAL_OBSERVATION")
err(fixture(obs=list(X=rep(0L,n0))),"INTERVAL_OBSERVATION")
err(fixture(obs=list(X=rep(NA_real_,n0))),"INTERVAL_OBSERVATION")
err(fixture(obs=list(X=rep(0,n0),private=1)),"INTERVAL_OBSERVATION")
err(fixture(use="calibrated_coverage"),"INTERVAL_USE")
err(verify(r,method=bk),"INTERVAL_REPLAY")
err(verify(r,replicate=2L),"INTERVAL_REPLAY")
err(verify(r,obs=list(X=rep(1,n0))),"INTERVAL_REPLAY")
err(verify(r,use="representation"),"INTERVAL_REPLAY")
bad<-r;bad$membership<-1L-r$membership;err(verify(bad),"INTERVAL_REPLAY")
bad<-r;bad$receipt$role$qualifiers$level<-fn("sl_i3_canonical")(fn("sl_d_level")("0.9"));err(verify(bad),"INTERVAL_REPLAY")
bad<-r;bad$reference$descriptor$admission<-"verified";err(verify(bad),"INTERVAL_REPLAY")
bad<-r;bad$aggregation_authorized<-TRUE;err(verify(bad),"INTERVAL_REPLAY")
truth<-sub("public(n)","public(n,μ)",src,fixed=TRUE)
truth<-gsub("X=observed.X,T=targets.center","X=observed.X,T=targets.center,k=context.μ",truth,fixed=TRUE)
truth<-sub("input X : ℝ(n)","input X : ℝ(n)\n input k : ℝ",truth,fixed=TRUE)
truth<-sub("interval(a-1,a+1)","interval(a+k-1,a+k+1)",truth,fixed=TRUE)
err(fixture(s=truth),"INTERVAL_ACCESS")
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E5C-R2 SCOPED NATIVE INTERVAL FIXTURE ADMISSION PASS; %d focused assertions; independent represented endpoints and membership, use-specific exact reference, producer/level/unit replay and withheld/invalid outcomes; no registered scientific admission\n",k))
