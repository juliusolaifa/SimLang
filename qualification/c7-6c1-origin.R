args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(x)get(x,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6C1 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),"error"))
seed<-function()if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE))get(".Random.seed",envir=.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
src<-sl_read(file.path(root,"wave5","ExtensionBase.study.siml"))
ex<-sl_read(file.path(root,"wave5","ExtensionBase.execute.siml"))
rp<-sl_read(file.path(root,"wave5","ExtensionBase.report.siml"))
store<-"results/10-extension-base";label<-"snapshot-001"
bind<-function(s=src,e=ex,r=rp,ns="wave5",rev="r1",st=store,lab=label)
 fn("sl_c7_origin_request_local")(s,e,r,profile,ns,rev,st,lab)
mut<-function(x,a,b){t<-rawToChar(x);Encoding(t)<-"UTF-8";v<-sub(a,b,t,fixed=TRUE);stopifnot(!identical(t,v));charToRaw(enc2utf8(v))}
z<-bind();h<-z$plan$identity;q<-z$identity$request;p<-q$periodic_policy
check(z$status=="ProspectiveOriginPolicyBound"&&!z$filesystem_action&&!z$scientific_admission&&!z$dispatch_authorized)
check(h$declared_units==4000L&&length(h$scenario_order)==2L&&h$replication$replicates==2000L)
check(identical(q$columns,c("R","C"))&&identical(q$keys,h$evaluations)&&identical(q$plan_id,z$plan$plan_id))
check(identical(p,list(checkpoint="every_100_recorded_units_r1",every=100L,unit="replicates",retain="replicate_results",backend="serial",scope="prospective_policy_binding_only")))
check(identical(q$execute_sha256,digest::digest(ex,algo="sha256",serialize=FALSE))&&identical(q$report_sha256,digest::digest(rp,algo="sha256",serialize=FALSE)))
check(identical(z$identity$source_sha256,digest::digest(src,algo="sha256",serialize=FALSE)))
check(identical(z$binding_id,fn("sl_w1e4_hash")(z$identity))&&identical(z,bind()))
check(identical(z$identity$origin_contract,z$contract$contract_id)&&!z$plan$registered_state_realized)
check(!identical(bind(rev="r2")$binding_id,z$binding_id))
check(!identical(bind(ns="another")$binding_id,z$binding_id))
small<-mut(src,"replicates = 2000","replicates = 2")
w<-bind(small);check(w$plan$identity$declared_units==4L&&!identical(w$binding_id,z$binding_id))
for(pair in list(c("every(100","every(99"),c("every(100","every(101"),c("every(100","every(0"),c("unit = replicates","unit = scenarios"),c("unit = replicates","unit = attempts"),c("unit = replicates","replicates"),c("retain = replicate_results","retain = none"),c("retain = replicate_results","retain = summaries"),c("checkpoint =","interval ="),c("execute ExtensionBase","execute Other"))){
 err(bind(e=mut(ex,pair[1],pair[2])))
}
err(bind(e=mut(ex,"retain = replicate_results","backend = parallel")))
err(bind(r=mut(rp,"table(R, C)","table(C, R)")))
err(bind(r=mut(rp,"table(R, C)","table(R)")))
err(bind(r=mut(rp,"report ExtensionBase","report Other")))
err(bind(st="wrong"));err(bind(lab="wrong"))
# Existing default binder must not silently accept periodic policy.
err(fn("sl_c6_request_local")(ex,rp,src,profile,z$plan,store,label))
plain<-charToRaw(enc2utf8('execute ExtensionBase {\n    store = "results/10-extension-base"\n}\n'))
legacy<-fn("sl_c6_request_local")(plain,rp,src,profile,z$plan,store,label)
check(is.null(legacy$periodic_policy)&&identical(legacy$columns,c("R","C")))
check(identical(names(legacy),c("schema","plan_id","execute_sha256","report_sha256","store","snapshot_label","columns","keys","path_resolution")))
err(bind(e=plain))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6C1 SCOPED NATIVE ORIGIN REQUEST CONTRACT PASS; %d focused assertions; original 4000-unit prospective roster, exact native checkpoint/retain and report binding, legacy refusal, source mutations; no actual execution, retention, public dispatch or RP10 closure\n",k))
