args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E5B assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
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
z<-run();reg<-z$registry;keys<-c(token(mk),token(bk))
# Exact common signature, same registered operation in dependency and
# inference, no expansion of ordinary Estimate or local catalog scope.
sig<-fn("sl_c2_stat_signature")("interval")
check(identical(sig,fn("sl_c2_lookup")("call","interval","r1","canonical")))
check(!path("call","interval") %in% names(fn("sl_c_catalog")()))
ports<-z$information$ordinary$dependency$elaboration$ports
for(m in ports$inventory){
    rr<-m$ports$C$expression$references
    check(!length(rr$issues)&&any(vapply(rr$operations,function(o)
        identical(o$id,"interval")&&identical(o$revision,sig$revision)&&identical(o$form,"call"),logical(1))))
    check(!any(vapply(m$ports[["μ̂"]]$expression$references$operations,function(o)identical(o$id,"interval"),logical(1))))
}
err(run(sub("interval(a-1,a+1)","interval(hidden-1,a+1)",src,fixed=TRUE)),"TEMPLATE_BODY_REFERENCE")
err(run(sub("interval(a-1,a+1)","interval(sd(X)-1,a+1)",src,fixed=TRUE)),"TEMPLATE_BODY_REFERENCE")
err(run(sub("a = mean(X)","a = interval(0,1)",src,fixed=TRUE)),"TEMPLATE_BODY_REFERENCE")
err(run(sub("output μ̂ : Estimate(T) = a","output μ̂ : Estimate(T) = interval(0,1)",src,fixed=TRUE)),"TEMPLATE_BODY_REFERENCE")
check(length(z$inventory)==2L&&length(z$scenarios)==6L&&length(z$identity$metadata)==4L)
check(identical(z,run(m=md(es=rev(entries)),c=cm(es=rev(ces)))))
check(!z$scientific_admission&&!z$authorization_granted&&!z$runnable&&!z$dispatch_authorized)
levels<-lapply(c("0.95","0.90"),function(l)fn("sl_i3_canonical")(fn("sl_d_level")(l)))
for(sid in names(z$scenarios)){
 s<-z$scenarios[[sid]]
 for(j in 1:2){
  p<-s[[keys[j]]];e<-p$outputs[["μ̂"]];c0<-p$outputs$C;role<-c0$role
  check(identical(p$procedure_id,z$inventory[[keys[j]]]$procedure_id)&&p$applicability=="Unresolved")
  check(identical(role$role,"ConfidenceSet")&&identical(e$role$role,"Estimate"))
  check(identical(e$role$identity,role$identity)&&!identical(e$role$qualifiers$port,role$qualifiers$port))
  check(identical(role$qualifiers$level,levels[[j]])&&role$qualifiers$representation=="closed_interval")
  check(identical(fn("sl_key_check")(role$qualifiers$procedure),list(mk,bk)[[j]]))
  check(identical(role$carrier,fn("sl_d_set_type")(fn("sl_c_type")("Real")))&&isTRUE(fn("sl_d_role_check")(reg,role)))
  check(c0$procedure$nominal_only&&!c0$procedure$calibration_established&&!c0$procedure$scientific_admission)
  check(!c0$admitted&&is.null(c0$realized_value)&&c0$access=="authorized")
  check(identical(c0$information_origins,e$information_origins))
  check(identical(c0$specification$confidence$level,fn("sl_d_level")(ces[[j]]$level)))
 }
 check(identical(s[[keys[1]]]$outputs$C$role$identity,s[[keys[2]]]$outputs$C$role$identity))
 check(!identical(s[[keys[1]]]$outputs$C$role$qualifiers,s[[keys[2]]]$outputs$C$role$qualifiers))
}
check(all(vapply(z$inventory,function(p)is.null(p$outputs$C$role)&&!p$outputs$C$admitted,logical(1))))
verify<-function(q,m=md(),c=cm())fn("sl_c7_estimator_contracts_check_local")(q,raw(src),profile,"e5b","r1","CustomMetric",m,confidence_metadata=c)
check(isTRUE(verify(z)))
bad<-cm();bad$entries[[1L]]$level<-"0.90";q<-run(c=bad)
check(q$inventory[[keys[1]]]$procedure_id!=z$inventory[[keys[1]]]$procedure_id&&q$inventory[[keys[2]]]$procedure_id==z$inventory[[keys[2]]]$procedure_id)
check(identical(q$scenarios[[1L]][[keys[1]]]$outputs$C$role$identity,z$scenarios[[1L]][[keys[1]]]$outputs$C$role$identity))
for(l in list("0","1","1.1","-0.1",0.95)){bad<-cm();bad$entries[[1L]]$level<-l;err(run(c=bad))}
bad<-cm();bad$entries<-bad$entries[-1L];err(run(c=bad),"PROCEDURE_MISSING")
bad<-cm();bad$entries<-c(bad$entries,list(ces[[1L]]));err(run(c=bad),"PROCEDURE_PORT")
bad<-cm();bad$entries[[1L]]$target<-child("target",path("name","other"));err(run(c=bad),"PROCEDURE_TARGET")
bad<-cm();bad$entries[[1L]]$representation<-"finite_set";err(run(c=bad),"PROCEDURE_REPRESENTATION")
bad<-cm();extra<-ce(mk,"0.95");extra$port$output<-"μ̂";bad$entries<-c(bad$entries,list(extra));err(run(c=bad),"PROCEDURE_PORT")
bad<-cm();bad$source_sha256<-strrep("0",64);err(run(c=bad),"PROCEDURE_SOURCE")
err(run(c=NULL))
err(run(rev="r2"))
err(run(sub("interval(a-1,a+1)","a",src,fixed=TRUE)),"PROCEDURE_REPRESENTATION")
err(run(sub("interval(a-1,a+1)","interval(2,1)",src,fixed=TRUE)),"TEMPLATE_BODY_DOMAIN")
err(run(sub("estimate = Mean.μ̂","estimate = Mean.C",src,fixed=TRUE)),"METRIC_PORT")
err(run(o=list(list(method=mk))),"INFORMATION_CONTRACT")
bad<-z;bad$scenarios[[1L]][[keys[1]]]$outputs$C$admitted<-TRUE;err(verify(bad),"ESTIMATOR_REPLAY")
bad<-z;bad$scenarios[[1L]][[keys[1]]]$outputs$C$role<-z$scenarios[[1L]][[keys[2]]]$outputs$C$role;err(verify(bad),"ESTIMATOR_REPLAY")
q<-run(sub("[20, 50, 100]","[]",src,fixed=TRUE))
check(length(q$scenarios)==0L&&length(q$inventory)==2L)
# Public truth remains private to ordinary methods even for intervals.
truth<-sub("public(n)","public(n,μ)",src,fixed=TRUE)
truth<-gsub("X=observed.X,T=targets.center","X=observed.X,T=targets.center,k=context.μ",truth,fixed=TRUE)
truth<-sub("input X : ℝ(n)","input X : ℝ(n)\n input k : ℝ",truth,fixed=TRUE)
truth<-sub("interval(a-1,a+1)","interval(a+k-1,a+k+1)",truth,fixed=TRUE)
q<-run(truth)
check(all(vapply(q$inventory,function(p)p$information_status=="BlockedInformationAccess"&&p$outputs$C$access=="denied",logical(1))))
check(identical(before,seed())&&identical(kind,RNGkind()))
# Original W1D1 nominal route must remain qualified after metadata helper extraction.
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"verify_native_W1D1.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
cat(sprintf("C7.6E5B-R1 SCOPED NATIVE CONFIDENCE CONTRACT PASS; %d focused assertions plus original W1D1 nominal regression; reusable interval ports, exact level/producer/target and ordinary access, no calibration or admission\n",k))
