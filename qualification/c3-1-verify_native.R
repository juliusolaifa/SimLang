args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C3.1 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
run<-function(f)check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
# Frozen C2 full suite once; additional focused reference compatibility.
run("c2-8-verify_native.R")
old<-new.env(parent=ns)
for(p in c("roles.R","admission.R","w1d-admission.R"))sys.source(file.path(root,"c3-1-reference",p),old)
for(p in c("roles.R","admission.R","w1d-admission.R")){
  h<-readLines(file.path(root,"c3-1-reference","SHA256SUMS"))
  check(paste(digest::digest(file=file.path(root,"c3-1-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
}
profile<-fn("sl_installed_profile")();source<-sl_read(file.path(root,"NormalMean.study.siml"))
key<-function(kind,id,rev="r1")fn("sl_key")(kind,fn("sl_i3_path")("wave1","NormalMean",id),rev)
tab<-read.delim(file.path(root,"PROCEDURE_METADATA.tsv"),colClasses="character",check.names=FALSE)
metadata<-list(schema="SimLang-W1D1-metadata-v0.1",source_sha256=tab$source_sha256[1],study=key("study","study"),entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key("method",tab$method[i]),output=tab$output[i]),target=key("target",tab$target[i]),level=tab$level[i],representation=tab$representation[i],basis=tab$basis[i])))
p<-fn("sl_w1d1_contracts")(source,profile,"wave1","r1",metadata);r<-p$static$ir$rho
forms<-c("Exact","Bounded","Approximate","Estimated","Unknown")
check(identical(names(fn("sl_c3_reference_profiles")()),forms))
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
for(i in seq_along(p$scenarios)){
 sc<-p$scenarios[[i]];identity<-p$static$scenarios[[i]]$target
 for(form in forms){
   ref<-fn("sl_d_reference")(r,identity,form,"source_factor","source_design")
   check(identical(ref,old$sl_d_reference(r,identity,form,"source_factor","source_design")))
   a<-fn("sl_c3_reference_discovery")(r,ref,identity)
   check(identical(a$descriptor,ref)&&!a$scientific_admission&&!a$dispatch_authorized&&!a$profile$admission_authorized)
   check(identical(a$disposition,if(form=="Exact")"ExactCandidateNeedsSourceEvidence"else"ReferenceUnavailable"))
   q<-ref;q$admission<-"verified";check(err(fn("sl_c3_reference_discovery")(r,q,identity)))
   q<-ref;q$schema<-"fake";check(err(fn("sl_c3_reference_discovery")(r,q,identity)))
   q<-ref;q$form<-"UnknownForm";check(err(fn("sl_c3_reference_discovery")(r,q,identity)))
   other<-p$static$scenarios[[if(i==1L)2L else 1L]]$target
   check(err(fn("sl_c3_reference_discovery")(r,ref,other)))
 }
 n<-p$static$semantic$scenarios[[i]]$draw$count
 x<-as.double(seq_len(n))/n
 candidate<-fn("sl_w1d2_realize")(source,profile,"wave1","r1",metadata,sc$id,1L,x)
 a<-fn("sl_w1d3_admit_validated")(candidate,p,sc$id)
 check(identical(a,old$sl_w1d3_admit_validated(candidate,p,sc$id)))
 check(!a$registered_stochastic_admission&&!a$dispatch_authorized&&!a$aggregation_authorized)
}
t<-fn("sl_c_type")("Real")
for(v in c("0","1","-1","0.5","0.125","0.1","0.3","9007199254740993","1e-400","1e400")){
 a<-fn("sl_c3_reference_literal")(t,v,"source_factor")
 b<-fn("sl_a4_realize")(t,list(v),"literal","source_factor")
 check(identical(a$outcome,b))
 check(identical(a$exact,v %in% c("0","1","-1","0.5","0.125")))
}
run("verify_native_W1D3.R")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C3.1 SCOPED NATIVE REFERENCE EVIDENCE PASS; %d focused assertions plus C2.8 and W1D3; five distinct evidence forms, canonical identity and descriptor refusal, exact source literal controls and fixture replay; no new scientific admission\n",k))
