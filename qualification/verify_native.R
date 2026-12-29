args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C3.3 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
run<-function(f)check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
run("c3-2-verify_native.R")
old<-new.env(parent=ns);p0<-file.path(root,"c3-3-reference","w2b-hypothesis.R")
check(identical(readLines(file.path(root,"c3-3-reference","SHA256SUMS")),paste(digest::digest(file=p0,algo="sha256",serialize=FALSE),"w2b-hypothesis.R",sep="  ")))
sys.source(p0,old)
profile<-fn("sl_installed_profile")();source<-sl_read(file.path(root,"wave2","MeanTests.study.siml"))
text<-rawToChar(source);Encoding(text)<-"UTF-8"
tab<-read.delim(file.path(root,"wave2","MeanTests.nominal.tsv"),colClasses="character",check.names=FALSE)
key<-function(k,id,rev="r1")fn("sl_key")(k,fn("sl_i3_path")("wave2","MeanTests",id),rev)
md<-list(schema="SimLang-W2B1-metadata-v0.1",source_sha256=tab$source_sha256[1],study=key("study","study"),entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key("method",tab$method[i]),output=tab$output[i]),target=key("target",tab$target[i]),level=tab$level[i],rule=tab$rule[i],boundary=tab$boundary[i])))
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
f<-fn("sl_c3_hypothesis_truth")
for(threshold in c("0","0.00","0.2","0.20","0.20000000000000001","0.5","-1")){
 t<-sub("μ == 0",paste("μ ==",threshold),text,fixed=TRUE)
 src<-charToRaw(enc2utf8(t));m<-md;m$source_sha256<-digest::digest(src,algo="sha256",serialize=FALSE)
 z<-fn("sl_w2b1_contracts")(src,profile,"wave2","r1",m)
 check(identical(z,old$sl_w2b1_contracts(src,profile,"wave2","r1",m)))
 reg<-z$static$ir$rho;bs<-z$static$semantic$structure$ast$tree$declarations[[1L]]$body
 pred<-bs[[which(vapply(bs,function(b)identical(b$tag,"targets"),logical(1)))]]$body[[1L]]$expression
 factor<-fn("sl_b_ungroup")(fn("sl_b_ungroup")(pred)$left)$name
 expected<-if(threshold %in% c("0","0.00"))0 else if(threshold %in% c("0.2","0.20"))0.2 else if(threshold=="0.5")0.5 else NA_real_
 for(i in seq_along(z$scenarios)){
  sc<-z$scenarios[[i]];sem<-z$static$semantic$scenarios[[i]];v<-sem$design[[factor]]
  a<-f(reg,sc$target,pred,v,sem$target$type)
  check(identical(a,sc$hypothesis_truth))
  check(identical(a$value,!is.na(expected)&&as.double(v$literal)==expected))
  check(a$authorized_for=="scientific_evaluation_only"&&a$scope=="scenario"&&a$basis=="exact_source_decimal_equality")
  check(is.null(a$decision)&&is.null(a$admission)&&is.null(a$calibration))
  for(role in sc$roles)for(q in role)check(identical(q$identity,sc$target)&&q$role=="TestDecision")
  bad<-v;bad$literal<-"17";check(err(f(reg,sc$target,pred,bad,sem$target$type)))
  bad<-v;bad$exact<-fn("sl_b_scalar")("17")$exact;check(err(f(reg,sc$target,pred,bad,sem$target$type)))
  bad<-fn("sl_b_ungroup")(pred);bad$operator<-">";check(err(f(reg,sc$target,bad,v,sem$target$type)))
  bad<-sc$target;bad$lineage<-"forged";check(err(f(reg,bad,pred,v,sem$target$type)))
  check(err(f(reg,sc$target,pred,v,fn("sl_c_type")("Real"))))
  # Same identity, different source predicate is not interchangeable.
  if(!threshold %in% c("0","0.00")){
    original<-fn("sl_parse")(source,profile,"module")$tree$declarations[[1L]]$body
    original<-original[[which(vapply(original,function(b)identical(b$tag,"targets"),logical(1)))]]$body[[1L]]$expression
    check(err(f(reg,sc$target,original,v,sem$target$type)))
  }
 }
 bad<-z;bad$scenarios[[1L]]$hypothesis_truth$value<-!bad$scenarios[[1L]]$hypothesis_truth$value
 check(err(fn("sl_w2b1_check")(bad,src,profile,"wave2","r1",m)))
}
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C3.3 SCOPED NATIVE HYPOTHESIS TRUTH PASS; %d focused assertions; exact parent replay, seven threshold spellings, immutable target and source predicate, exact decimal equality and evaluation-only truth; no general predicate, calibration or decision admission\n",k))
