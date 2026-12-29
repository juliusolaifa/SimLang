args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C3.4 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
run<-function(f)check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
run("c3-3-verify_native.R")
old<-new.env(parent=ns)
for(p in c("roles.R","w1d-admission.R","w2b-decisions.R")){
 h<-readLines(file.path(root,"c3-4-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c3-4-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c3-4-reference",p),old)
}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
hex<-fn("sl_a4_hex");cmp<-fn("sl_w2b2_compare_bits");mem<-fn("sl_w1d3_membership")
profiles<-fn("sl_c3_inferential_profiles")()
check(identical(names(profiles),c("p_le_alpha","p_lt_alpha","abs_stat_gt_quantile","closed_interval")))
check(identical(vapply(profiles,function(p)p$boundary,character(1),USE.NAMES=FALSE),c("reject_on_equality","retain_on_equality","retain_on_equality","include_both_endpoints")))
for(p in profiles)check(!p$calibration_established&&!p$scientific_admission&&!p$dispatch_authorized)
for(a in c(0,2^-1074,0.5,1,1+2^-52,2,1e300))for(b in c(2^-1074,0.5,1,1+2^-52,2,1e300)){
 x<-cmp(hex(a),hex(b))
 check(identical(x,old$sl_w2b2_compare_bits(hex(a),hex(b))))
 check(identical(x$decision,a>b)&&identical(x$equality,a==b)&&!x$ideal_comparison_certified)
 check(x$boundary=="retain_on_equality"&&x$scope=="represented_binary64_operands_only")
}
values<-c(-1e300,-1,-2^-1074,0,2^-1074,1,1+2^-52,1e300)
for(a in values)for(b in values)for(t in values){
 if(a>b){check(err(mem(hex(a),hex(b),hex(t))));next}
 x<-mem(hex(a),hex(b),hex(t))
 check(identical(x,old$sl_w1d3_membership(hex(a),hex(b),hex(t))))
 check(identical(x,as.integer(a<=t&&t<=b)))
}
for(h in c("not_hex","7ff0000000000000","7ff8000000000000")){
 check(err(cmp(h,hex(1))));check(err(mem(hex(0),hex(1),h)))
}
check(err(cmp(hex(-1),hex(1))));check(err(cmp(hex(1),hex(0))))
# Explicitly reconstruct a matching p-value association from source roles;
# the scientific role registry remains the only identity authority.
profile<-fn("sl_installed_profile")();source<-sl_read(file.path(root,"wave2","MeanTests.study.siml"))
tab<-read.delim(file.path(root,"wave2","MeanTests.nominal.tsv"),colClasses="character",check.names=FALSE)
key<-function(k,id,rev="r1")fn("sl_key")(k,fn("sl_i3_path")("wave2","MeanTests",id),rev)
md<-list(schema="SimLang-W2B1-metadata-v0.1",source_sha256=tab$source_sha256[1],study=key("study","study"),entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key("method",tab$method[i]),output=tab$output[i]),target=key("target",tab$target[i]),level=tab$level[i],rule=tab$rule[i],boundary=tab$boundary[i])))
z<-fn("sl_w2b1_contracts")(source,profile,"wave2","r1",md);r<-z$static$ir$rho
for(sc in z$scenarios)for(m in sc$roles)for(d in m){
 q<-d$qualifiers
 p<-fn("sl_d_role")(r,"PValue",d$identity,fn("sl_c_type")("Probability"),list(port=q$port,test=q$test,convention="two_sided"))
 for(rule in c("p_le_alpha","p_lt_alpha")){
  qual<-q;qual$level<-fn("sl_d_level_literal")(q$level);qual$rule<-rule;qual$boundary<-profiles[[rule]]$boundary
  a<-fn("sl_d_role")(r,"TestDecision",d$identity,d$carrier,qual)
  x<-fn("sl_d_test_relation")(r,p,a)
  check(identical(x,old$sl_d_test_relation(r,p,a))&&!x$runnable&&identical(x$identity,d$identity))
  qual$boundary<-if(rule=="p_le_alpha")"retain_on_equality"else"reject_on_equality"
  bad<-fn("sl_d_role")(r,"TestDecision",d$identity,d$carrier,qual)
  check(err(fn("sl_d_test_relation")(r,p,bad)))
 }
 check(err(fn("sl_d_test_relation")(r,p,d)))
}
run("w2b2-verify_native.R")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C3.4 SCOPED NATIVE INFERENTIAL SEMANTICS PASS; %d focused assertions; exact parent comparison and membership, finite represented boundary grid, p-value association and tie refusal, affected historical replay; no ideal comparison certification or calibration\n",k))
