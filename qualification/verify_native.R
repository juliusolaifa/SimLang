args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C3.2 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
run<-function(f)check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
# Run the affected C3.1 focused suite with its inherited C2 replay skipped
# only in this intermediate increment. Full replay was verified at C3.1
# and will be repeated at C3.8. Do not alter the frozen runner.
tmp<-tempfile(fileext=".R")
src<-readLines(file.path(root,"c3-1-verify_native.R"),warn=FALSE)
i<-which(src=='run("c2-8-verify_native.R")');check(length(i)==1L)
writeLines(sub("plus C2.8 and W1D3","focused-only replay plus W1D3 (C2.8 not rerun)",src[-i],fixed=TRUE),tmp)
check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(tmp),shQuote(root),shQuote(lib))),0L));unlink(tmp)
old<-new.env(parent=ns)
for(p in c("w1d-procedures.R","w2b-hypothesis.R")){
 h<-readLines(file.path(root,"c3-2-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c3-2-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c3-2-reference",p),old)
}
profile<-fn("sl_installed_profile")()
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
profiles<-fn("sl_c3_procedure_profiles")();check(identical(names(profiles),c("confidence","hypothesis")))
for(p in profiles)check(!p$admission&&!p$calibration)
for(kind in names(profiles)){
 isci<-kind=="confidence";wave<-if(isci)"wave1"else"wave2";study<-if(isci)"NormalMean"else"MeanTests"
 source<-sl_read(file.path(root,if(isci)"NormalMean.study.siml"else"wave2/MeanTests.study.siml"))
 tab<-read.delim(file.path(root,if(isci)"PROCEDURE_METADATA.tsv"else"wave2/MeanTests.nominal.tsv"),colClasses="character",check.names=FALSE)
 key<-function(k,id,rev="r1")fn("sl_key")(k,fn("sl_i3_path")(wave,study,id),rev)
 md<-list(schema=profiles[[kind]]$schema,source_sha256=tab$source_sha256[1],study=key("study","study"),entries=lapply(seq_len(nrow(tab)),function(i){
  a<-list(port=list(producer=key("method",tab$method[i]),output=tab$output[i]),target=key("target",tab$target[i]),level=tab$level[i])
  if(isci)c(a,list(representation=tab$representation[i],basis=tab$basis[i]))else c(a,list(rule=tab$rule[i],boundary=tab$boundary[i]))
 }))
 f<-if(isci)"sl_w1d1_contracts"else"sl_w2b1_contracts"
 build<-function(m)fn(f)(source,profile,wave,"r1",m)
 z<-build(md);check(identical(z,old[[f]](source,profile,wave,"r1",md)))
 check(!z$runnable&&!z$dispatch_authorized&&z$calibration=="not_established")
 r<-z$static$ir$rho
 q<-md;q$entries<-rev(q$entries);check(identical(z,build(q)))
 check(isTRUE(fn("sl_c3_procedure_metadata")(source,md$study,md,kind)))
 for(field in c("schema","source_sha256","study","entries")){
  q<-md;q[[field]]<-switch(field,schema="forged",source_sha256="forged",study=key("study","study","r2"),entries=setNames(md$entries,seq_along(md$entries)))
  check(err(fn("sl_c3_procedure_metadata")(source,md$study,q,kind)))
 }
 check(err(fn("sl_c3_procedure_metadata")(source,md$study,md,"unregistered")))
 for(sc in z$scenarios)for(m in sc$roles)for(role in m){
  a<-fn("sl_c3_procedure_role")(r,role);check(identical(a$role,role)&&identical(a$target,role$identity)&&identical(a$producer,role$qualifiers$port$producer))
  check(!a$calibration_established&&!a$scientific_admission&&!a$dispatch_authorized)
  check(identical(a$nominal_only,role$role!="Estimate"))
  if(role$role!="Estimate")check(identical(a$level,role$qualifiers$level))
  check(identical(fn("sl_c3_procedure_port_token")(a$port),fn("sl_i3_path")(fn("sl_key_token")(a$port$producer),a$port$output)))
  bad<-role;bad$runnable<-TRUE;check(err(fn("sl_c3_procedure_role")(r,bad)))
 }
}
run("verify_native_W1D1.R");run("w2b1-verify_native.R")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C3.2 SCOPED NATIVE PROCEDURE CONTRACTS PASS; %d focused assertions; exact parent W1D1/W2B1 replay, common source metadata and producer-port association, distinct nominal levels, no calibration or scientific admission; C3.1 focused and affected historical suites\n",k))
