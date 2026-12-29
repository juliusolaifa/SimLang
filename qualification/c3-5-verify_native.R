args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C3.5 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
run<-function(f)check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
run("c3-4-verify_native.R")
old<-new.env(parent=ns)
for(p in c("roles.R","w1d-admission.R","admission.R")){
 h<-readLines(file.path(root,"c3-5-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c3-5-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c3-5-reference",p),old)
}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
profile<-fn("sl_installed_profile")()
for(kind in c("confidence","hypothesis")){
 isci<-kind=="confidence";wave<-if(isci)"wave1"else"wave2";study<-if(isci)"NormalMean"else"MeanTests"
 source<-sl_read(file.path(root,if(isci)"NormalMean.study.siml"else"wave2/MeanTests.study.siml"))
 tab<-read.delim(file.path(root,if(isci)"PROCEDURE_METADATA.tsv"else"wave2/MeanTests.nominal.tsv"),colClasses="character",check.names=FALSE)
 key<-function(k,id,rev="r1")fn("sl_key")(k,fn("sl_i3_path")(wave,study,id),rev)
 md<-list(schema=if(isci)"SimLang-W1D1-metadata-v0.1"else"SimLang-W2B1-metadata-v0.1",source_sha256=tab$source_sha256[1],study=key("study","study"),entries=lapply(seq_len(nrow(tab)),function(i){
  a<-list(port=list(producer=key("method",tab$method[i]),output=tab$output[i]),target=key("target",tab$target[i]),level=tab$level[i])
  if(isci)c(a,list(representation=tab$representation[i],basis=tab$basis[i]))else c(a,list(rule=tab$rule[i],boundary=tab$boundary[i]))
 }))
 z<-fn(if(isci)"sl_w1d1_contracts"else"sl_w2b1_contracts")(source,profile,wave,"r1",md);r<-z$static$ir$rho
 for(i in seq_along(z$scenarios)){
  sc<-z$scenarios[[i]];unit<-list(study=md$study,scenario=sc$id,replicate=1L)
  roles<-unlist(sc$roles,recursive=FALSE,use.names=FALSE)
  for(j in seq_along(roles)){
   role<-roles[[j]];p<-role$qualifiers$port
   other<-roles[[if(j==1L)2L else 1L]]
   for(status in c("Available","Unavailable","Blocked","Diagnostic")){
    receipt<-list(role=role,port=p,unit=unit,status=status,admission=TRUE)
    a<-fn("sl_c3_output_port_view")(r,role,receipt,unit)
    check(identical(a$role,role)&&identical(a$port,p)&&identical(a$unit,unit))
    check(identical(a$numerical_status,status)&&!a$scientific_admission&&!a$dispatch_authorized)
    bad<-receipt;bad$role<-other;check(err(fn("sl_c3_output_port_view")(r,role,bad,unit)))
    bad<-receipt;bad$port<-other$qualifiers$port;check(err(fn("sl_c3_output_port_view")(r,role,bad,unit)))
    bad<-receipt;bad$unit$replicate<-2L;check(err(fn("sl_c3_output_port_view")(r,role,bad,unit)))
    bad<-receipt;bad$status<-"Admitted";check(err(fn("sl_c3_output_port_view")(r,role,bad,unit)))
    bad<-receipt;bad$port$output<-"forged";check(err(fn("sl_c3_output_port_view")(r,role,bad,unit)))
   }
   bad<-role;bad$runnable<-TRUE
   check(err(fn("sl_c3_output_port_check")(r,bad,bad,p,"TEST","test")))
  }
  if(isci){
   n<-z$static$semantic$scenarios[[i]]$draw$count
   x<-as.double(seq_len(n))/n
   cand<-fn("sl_w1d2_realize")(source,profile,wave,"r1",md,sc$id,1L,x)
   a<-fn("sl_w1d3_admit_validated")(cand,z,sc$id)
   check(identical(a,old$sl_w1d3_admit_validated(cand,z,sc$id)))
   # Source-bound replay, not a caller flag, verifies fixture outcomes.
   bad<-cand;m<-names(bad$methods)[1];n0<-names(bad$methods[[m]]$outputs)[1]
   bad$methods[[m]]$outputs[[n0]]$port$output<-"forged"
   check(err(fn("sl_w1d3_admit_validated")(bad,z,sc$id)))
  }
 }
}
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C3.5 SCOPED NATIVE OUTPUT PORTS PASS; %d focused assertions; canonical role and producer port association, independent numerical dispositions, exact unit and mutation refusal, fixture parent replay; no scientific admission\n",k))
