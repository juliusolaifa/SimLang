args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C5.8 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("admission.R","w1d-admission.R","performance.R","w5d-execution.R","w5c-methods.R")){
 h<-readLines(file.path(root,"c5-8-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c5-8-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c5-8-reference",p),old)
}
profile<-fn("sl_installed_profile")()
src<-lapply(c("ExtensionBase","ExtensionNext"),function(n)sl_read(file.path(root,"wave5",paste0(n,".study.siml"))))
run<-function(src,os,ds,path=NULL,anchor=NULL)fn("sl_c5_extension_evaluate")(src[[1L]],src[[2L]],profile,"wave5","r1","r2",os,ds,path,anchor)
z<-run(src,c(0L,2000L),c(0L,1L,2000L,3000L,6000L))
check(length(z$admission$rows)==5L&&length(z$admission$rows[["1"]]$ports)==0L)
for(row in z$evaluation$results)for(e in row)check(e$status=="Withheld"&&is.null(e$denominator))
check(!z$general_scientific_admission&&!z$admission$ideal_law_exactness&&!z$evaluation$uncertainty_authorized)
# A separately source-derived small full cohort, not the original campaign.
mut<-function(s,a,b){t<-rawToChar(s);Encoding(t)<-"UTF-8";charToRaw(enc2utf8(sub(a,b,t,fixed=TRUE)))}
small<-list(mut(src[[1L]],"replicates = 2000","replicates = 2"),mut(src[[2L]],"replicates = 3000","replicates = 3"))
ctx<-fn("sl_w5d2_context")(small[[1L]],small[[2L]],profile,"wave5","r1","r2")
q<-run(small,0:3,0:8)
check(identical(unname(q$execution$identity$counts),c(4L,4L,5L,14L,4L,4L,0L)))
decode<-fn("sl_a4_unhex")
# Independent R reference from actual represented observations. Also
# compare C04 exact reference extraction with the unchanged parent fixture.
for(i in seq_along(ctx$destination$rows)){
 sid<-names(ctx$destination$rows)[[i]];ix<-as.character((i-1L)*3L+0:2)
 res<-q$evaluation$results[[i]]
 er<-numeric();coverS<-logical();coverN<-logical()
 for(j in ix){
  a<-q$execution$destination[[j]];row<-q$admission$rows[[j]]
  x<-vapply(a$observation$sample$payload$items,function(v)decode(v$bits),numeric(1))
  m<-mean(x);s<-sd(x)/sqrt(length(x));er<-c(er,m)
  coverS<-c(coverS,abs(m)<=qt(.975,length(x)-1L)*s);coverN<-c(coverN,abs(m)<=qnorm(.975)*s)
  v<-fn("sl_w5c2_values_local")(ctx$destination,small[[2L]],profile,sid,a$unit$replicate,a$observation)
  fixture<-old$sl_w1d3_admit_validated(v,ctx$destination$procedures,sid)
  check(identical(fixture$reference,row$reference))
  for(mn in names(row$ports))for(n in names(row$ports[[mn]])){
   b<-row$ports[[mn]][[n]];r<-fixture$rows[[mn]][[n]]
   check(identical(b$role,r$role)&&identical(b$relation,r$relation)&&b$status=="ScopedRepresentedAdmitted")
   if(b$role$role=="ConfidenceSet")check(identical(b$value,r$membership))
  }
 }
 check(all(vapply(res,function(e)e$status=="Available"&&e$denominator==3L,logical(1))))
 check(abs(res$R$value-sqrt(mean(er^2)))<1e-12&&res$C$value==mean(coverS)&&res$D$value==mean(coverN))
}
# Anchored retained evidence: no origin re-realization during continuation.
path<-tempfile("c5-8-")
anchor<-fn("sl_w5d2_publish")(path,small[[1L]],small[[2L]],profile,"wave5","r1","r2",0:3)
r<-run(small,integer(),0:8,path,anchor$sha256)
check(identical(unname(r$execution$identity$counts),c(0L,0L,5L,14L,4L,4L,0L)))
check(identical(r$evaluation$results,q$evaluation$results))
check(identical(r$admission$custody,"trusted_local_independent_anchor"))
check(err(run(small,integer(),0:8,path,paste(rep("0",64L),collapse=""))))
check(err(run(small,0L,0:8,path,anchor$sha256)))
# Internal structural mutation controls, not an external admission API.
rehash<-function(z){z$identity$destination_sha256<-fn("sl_w5d1_hash")(z$destination);z$execution_id<-fn("sl_w5d1_hash")(z$identity);z}
admit<-fn("sl_c5_extension_admit_local")
bad<-q$execution;bad$destination[["0"]]$methods$Student$projection[[1L]]$value$bits<-fn("sl_a4_hex")(999)
check(err(admit(ctx,rehash(bad))))
bad<-q$execution;bad$destination[["0"]]$methods$Student$roles<-ctx$origin$rows[[1L]]$methods$Student$roles
check(err(admit(ctx,rehash(bad))))
bad<-q$execution;bad$destination[["0"]]$unit$replicate<-2L
check(err(admit(ctx,rehash(bad))))
unlink(path)
cat("C5.8 ACTUAL SMALL COMPLETE COHORT: 9 destination units; 4 reused observations and methods; 5 new datasets; 14 new methods; 9 marginal evaluation cells; anchored restore zero origin calls; independent R and parent fixture parity\n");flush.console()
for(f in c("w5c2-verify_native.R","w1e2-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C5.8 SCOPED NATIVE DESTINATION REPRESENTED ADMISSION PASS; %d focused assertions; fresh and anchored local evidence, exact destination roles/reference, full reduced cohort and incomplete original roster withholding, independent R evaluation, mutation refusals and W5C2/W1E2 regression; no general admission or full campaign\n",k))
