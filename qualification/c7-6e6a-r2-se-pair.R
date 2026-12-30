args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E6A-R2 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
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


# Reuse a source-derived target registry; add two explicit parsed method
# declarations as independent role fixtures. No invocation source binding.
z<-run();reg<-z$registry;sid<-names(z$scenarios)[1L]
identity<-z$scenarios[[sid]][[token(mk)]]$outputs[["μ̂"]]$role$identity
source2<-paste(c("method Pair {","target T : ℝ","output est : Estimate(T) = 0",
 "output se : StandardError(T) = 1","}",
 "method Other {","target T : ℝ","output est : Estimate(T) = 1",
 "output se : StandardError(T) = 2","}"),collapse="\n")
ast<-fn("sl_parse")(raw(source2),profile,"module")
check(identical(ast$schema,"SimLang-AST-v0.1")&&identical(ast$mode,"module"))
check(length(ast$tree$declarations)==2L&&all(vapply(ast$tree$declarations,function(d)
    identical(d$tag,"method_declaration"),logical(1))))
idx<-fn("sl_i3a_index")(ast,"e5b","r1")
for(rec in idx$registry$records)reg<-fn("sl_reg_add")(reg,rec)
pk<-key("method",path("e5b","module","Pair"),"r1")
ok<-key("method",path("e5b","module","Other"),"r1")
tc<-fn("sl_d_instance_check")(reg,identity)
type<-fn("sl_c_type");role<-fn("sl_d_role");p0<-fn("sl_d_port")
est<-function(k=pk,id=identity,out="est")role(reg,"Estimate",id,type("Real"),
 list(port=p0(reg,k,out),scale=tc$scale,coordinates=tc$coordinates))
se_role<-function(k=pk,id=identity,estimator=p0(reg,k,"est"),out="se")role(reg,"StandardError",id,type("NonnegativeReal"),
 list(port=p0(reg,k,out),estimator=estimator,scale=tc$scale,coordinates=tc$coordinates))
a<-est();b<-se_role();u<-list(study=identity$scope$study,scenario=identity$scope$scenario,replicate=1L)
realize<-function(r,x,origin="native")fn("sl_a4_realize")(r,list(x),origin,"fixture",registry=reg)
pair<-function(aa=a,bb=b,eu=u,su=u,x=realize(aa,2),y=realize(bb,1),use="se_association")
 fn("sl_c7_se_pair_fixture_local")(reg,aa,bb,eu,su,x,y,use)
verify_pair<-function(...,receipt)fn("sl_c7_se_pair_fixture_check_local")(receipt,reg,...)
for(x in c(-2,0,3))for(y in c(0,.25,2)){
 r<-pair(x=realize(a,x),y=realize(b,y))
 check(r$status=="FixtureAssociated"&&r$preview$result$value)
 check(identical(r$relation,fn("sl_d_relation")(reg,"se_association",a,b)))
 check(identical(fn("sl_c4_items")(r$estimate)[[1L]],x)&&identical(fn("sl_c4_items")(r$standard_error)[[1L]],y))
 check(!r$source_binding_verified&&!r$calibration_established&&!r$scientific_admission&&!r$aggregation_authorized&&!r$dispatch_authorized)
 check(identical(r,verify_pair(receipt=r,a,b,u,u,realize(a,x),realize(b,y))))
}
r<-pair(); check(identical(r$unit$study,identity$scope$study))
reordered<-u;reordered$study<-fn("sl_key_check")(u$study)
check(identical(r,pair(eu=reordered,su=reordered)))
bad<-u;bad$study<-key("study",u$study$id,"different-revision");err(pair(su=bad),"SE_UNIT")
bad<-u;bad$study<-key("study",path("other","study"),u$study$revision);err(pair(su=bad),"SE_UNIT")
bad<-r;bad$scientific_admission<-TRUE
err(verify_pair(receipt=bad,a,b,u,u,realize(a,2),realize(b,1)),"SE_REPLAY")
bad<-r;bad$preview$result$value<-FALSE
err(verify_pair(receipt=bad,a,b,u,u,realize(a,2),realize(b,1)),"SE_REPLAY")
bad<-u;bad$replicate<-2L;err(pair(su=bad),"SE_UNIT")
bad<-u;bad$replicate<-1;err(pair(su=bad),"INTEGER")
bad<-u;bad$scenario<-"other";err(pair(su=bad),"SE_UNIT")
err(pair(use="mcse"),"SE_USE")
err(pair(bb=se_role(ok)),"ESTIMATOR_ALIGNMENT")
err(pair(bb=se_role(ok,estimator=p0(reg,pk,"est"))),"SE_PORT")
err(pair(bb=se_role(out="est")),"SE_PORT")
err(pair(bb=se_role(out="absent")),"SE_DECLARATION")
id2<-z$scenarios[[names(z$scenarios)[2L]]][[token(mk)]]$outputs[["μ̂"]]$role$identity
err(pair(bb=se_role(id=id2)),"TARGET_ALIGNMENT")
err(pair(y=realize(a,1)),"SE_OUTCOME_ROLE")
bad<-realize(b,1);bad$payload$items[[1L]]$bits<-fn("sl_a4_hex")(-1)
err(pair(y=bad),"SE_OUTCOME_INTEGRITY")
r<-pair(y=fn("sl_a4_absent")(b,"fixture","DECLARED_FAILURE",reg))
check(r$status=="OperandUnavailable"&&is.null(r$preview)&&!r$scientific_admission)
r<-pair(x=fn("sl_a4_absent")(a,"fixture","PENDING_OPERAND",reg))
check(r$status=="OperandUnavailable"&&is.null(r$preview))
r<-pair(y=realize(b,"0.1","literal"))
check(r$status=="UnresolvedRepresentation"&&is.null(r$preview)&&!r$scientific_admission)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E6A-R2 SCOPED NATIVE STANDARD ERROR PAIR FIXTURE PASS; %d focused assertions; explicit declared paired ports, target and unit association, represented value integrity, no source numerical replay or scientific admission\n",k))
