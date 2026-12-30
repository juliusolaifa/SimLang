args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E5A assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
raw<-function(s)charToRaw(enc2utf8(s))
txt<-rawToChar(sl_read(file.path(root,"wave2","CustomMetric.study.siml")));Encoding(txt)<-"UTF-8"
method0<-paste(c("    method Mean {","        output μ̂ : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-paste(c("    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)","    method Second = MeanTemplate(n=context.n,X=observed.X,T=targets.center)","    method Constant = ConstTemplate(k=1,T=targets.center)"),collapse="\n")
src<-paste(sub(method0,method1,txt,fixed=TRUE),
 "method MeanTemplate {\n input n : ℕ₊\n input X : ℝ(n)\n target T : ℝ\n a = mean(X)\n output μ̂ : Estimate(T) = a\n output shifted : Estimate(T) = a+1\n}",
 "method ConstTemplate {\n input k : ℝ\n target T : ℝ\n output est : Estimate(T) = k\n}",sep="\n")
key<-fn("sl_key");path<-fn("sl_i3_path");token<-fn("sl_key_token")
scope<-path("e5a","study","CustomMetric");mod<-path("e5a","module")
sk<-key("study",path("e5a","module","CustomMetric"),"r1")
child<-function(kind,n)key(kind,path(scope,kind,n),"r1")
mk<-child("method","Mean");bk<-child("method","Second");ck<-child("method","Constant")
tk<-child("target",path("name","center"))
# Module definition keys use the three separate path segments.
def<-key("method",path("e5a","module","MeanTemplate"),"r1");cd<-key("method",path("e5a","module","ConstTemplate"),"r1")
old_def<-key("method",path(mod,"MeanTemplate"),"r1")
check(!identical(def,old_def))
entry<-function(m,o,d)list(port=list(producer=m,output=o),target=tk,definition=d,basis="declared_estimator_comparison")
entries<-list(entry(mk,"μ̂",def),entry(mk,"shifted",def),entry(bk,"μ̂",def),entry(bk,"shifted",def),entry(ck,"est",cd))
md<-function(s=src,entries0=entries)list(schema="SimLang-C7-estimator-metadata-v0.1",source_sha256=digest::digest(raw(s),algo="sha256",serialize=FALSE),study=sk,entries=entries0)
run<-function(s=src,m=md(s),o=list(),kn=list(),rev="r1")fn("sl_c7_estimator_contracts_local")(raw(s),profile,"e5a",rev,"CustomMetric",m,o,kn)
z<-run();reg<-z$registry
check(length(z$inventory)==3L&&length(z$scenarios)==6L&&length(z$identity$metadata)==5L)
check(identical(z,run(m=md(entries0=rev(entries)))))
check(length(unique(vapply(z$inventory,function(m)m$procedure_id,character(1))))==3L)
check(!z$scientific_admission&&!z$authorization_granted&&!z$runnable&&!z$dispatch_authorized)
keys<-c(token(mk),token(bk),token(ck))
N<-path(token(child("design","component")),"factor","n")
O<-path(token(child("generator","component")),"observed","X")
M<-path(token(child("design","component")),"factor","μ")
toks<-z$information$ordinary$source_nodes
for(sid in names(z$scenarios)){
 s<-z$scenarios[[sid]]
 for(j in seq_along(keys)){
  p<-s[[keys[j]]];i<-z$inventory[[keys[j]]]
  check(identical(p$procedure_id,i$procedure_id)&&identical(p$identity,i$identity)&&p$scenario==sid)
  check(p$applicability=="Unresolved"&&p$information_status=="ConditionalInterfaceAuthorized"&&!p$runnable&&!p$scientific_admission)
  for(o in p$outputs){
   check(isTRUE(fn("sl_d_role_check")(reg,o$role))&&o$role$identity$scope$scenario==sid)
   check(identical(fn("sl_key_check")(o$role$qualifiers$port$producer),list(mk,bk,ck)[[j]]))
   check(identical(fn("sl_key_check")(o$role$identity$key),tk)&&!o$admitted&&is.null(o$realized_value))
   check(identical(o$procedure$target,o$role$identity)&&!o$procedure$scientific_admission)
   check(setequal(o$information_origins,if(j==3L)character()else unlist(toks[c(N,O)],use.names=FALSE)))
  }
 }
 check(identical(s[[keys[1]]]$outputs[["μ̂"]]$role$identity,s[[keys[2]]]$outputs[["μ̂"]]$role$identity))
}
check(all(vapply(z$inventory,function(m)all(vapply(m$outputs,function(o)is.null(o$role)&&is.null(o$realized_value),logical(1))),logical(1))))
check(isTRUE(fn("sl_c7_estimator_contracts_check_local")(z,raw(src),profile,"e5a","r1","CustomMetric",md())))
bad<-md();bad$entries<-bad$entries[-1L];err(run(m=bad),"ESTIMATOR_MISSING")
bad<-md();bad$entries<-c(bad$entries,list(entries[[1L]]));err(run(m=bad),"ESTIMATOR_PORT")
bad<-md();bad$entries[[1L]]$port$output<-"absent";err(run(m=bad),"ESTIMATOR_PORT")
bad<-md();bad$entries[[1L]]$definition<-cd;err(run(m=bad),"ESTIMATOR_DEFINITION")
bad<-md();bad$entries[[1L]]$definition<-old_def;err(run(m=bad),"ESTIMATOR_DEFINITION")
check(identical(fn("sl_key_check")(z$inventory[[keys[1]]]$identity$definition),def))
check(identical(fn("sl_key_check")(z$inventory[[keys[3]]]$identity$definition),cd))
bad<-md();bad$entries[[1L]]$target<-child("target",path("name","other"));err(run(m=bad),"ESTIMATOR_TARGET")
bad<-md();bad$source_sha256<-strrep("0",64);err(run(m=bad),"ESTIMATOR_METADATA")
err(run(rev="r2"),"ESTIMATOR_METADATA")
bad<-z;bad$scenarios[[1L]][[keys[1]]]$outputs[["μ̂"]]$admitted<-TRUE
err(fn("sl_c7_estimator_contracts_check_local")(bad,raw(src),profile,"e5a","r1","CustomMetric",md()),"ESTIMATOR_REPLAY")
bad<-md();bad$entries[[1L]]$basis<-"different_declared_basis";check(run(m=bad)$contract_id!=z$contract_id)
empty<-sub("[20, 50, 100]","[]",src,fixed=TRUE)
q<-run(empty);check(length(q$scenarios)==0L&&length(q$inventory)==3L)
# Same source and method identity, distinct scientific information regime.
truth<-sub("public(n)","public(n,μ)",src,fixed=TRUE)
truth<-gsub("X=observed.X,T=targets.center","X=observed.X,T=targets.center,k=context.μ",truth,fixed=TRUE)
truth<-sub("input X : ℝ(n)","input X : ℝ(n)\n input k : ℝ",truth,fixed=TRUE)
truth<-sub("a = mean(X)","a = mean(X)+k",truth,fixed=TRUE)
q<-run(truth);check(q$inventory[[keys[1]]]$information_status=="BlockedInformationAccess"&&q$inventory[[keys[2]]]$information_status=="BlockedInformationAccess")
og<-list(method=mk,input="k",source=M,reason="explicit_oracle_comparison")
o<-run(truth,o=list(og))
check(o$inventory[[keys[1]]]$information_status=="ConditionalInterfaceAuthorized"&&o$inventory[[keys[2]]]$information_status=="BlockedInformationAccess")
check(o$inventory[[keys[1]]]$procedure_id!=q$inventory[[keys[1]]]$procedure_id&&o$inventory[[keys[2]]]$procedure_id==q$inventory[[keys[2]]]$procedure_id)
check(!o$scientific_admission&&!o$authorization_granted)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E5A-R1 SCOPED NATIVE ESTIMATOR CONTRACT PASS; %d focused assertions; source-bound multi-method and multi-port identity, explicit input/access and target association, conditional oracle separation and unresolved applicability; no scientific admission\n",k))
