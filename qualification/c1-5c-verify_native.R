args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.5C assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
resolve<-function(s,rev="r1")fn("sl_c15c_resolve")(raw(s),profile,"c15c",rev,"CustomMetric")
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-5b-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
txt<-rawToChar(sl_read(file.path(root,"wave2","CustomMetric.study.siml")));Encoding(txt)<-"UTF-8"
method0<-paste(c("    method Mean {","        output \u03bc\u0302 : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-"    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)"
src<-paste(sub(method0,method1,txt,fixed=TRUE),
    "method MeanTemplate {\n input n : \u2115\u208a\n input X : \u211d(n)\n target T : \u211d\n a = mean(X)\n output \u03bc\u0302 : Estimate(T) = a\n}",sep="\n")
q<-resolve(src);f<-q$full_gate;pre<-q$preflight
key<-fn("sl_key");path<-fn("sl_i3_path");token<-fn("sl_key_token")
sk<-key("study",path("c15c","module","CustomMetric"),"r1")
scope<-path("c15c","study","CustomMetric")
child<-function(kind,n)key(kind,path(scope,kind,n),"r1")
id<-function(k,...)path(token(k),...)
gk<-child("generator","component");mk<-child("method","Mean")
ek<-child("evaluation",path("name","R"));uk<-child("evaluation",path("name","U"))
IN<-id(mk,"input","n");IX<-id(mk,"input","X");L<-id(mk,"local","a");P<-id(mk,"port","\u03bc\u0302")
statusof<-function(z,n)z$full_gate$records[[n]]$status
check(identical(f$status,"blocked")&&identical(pre$status,"blocked"))
check(!q$runnable&&!q$dispatch_authorized&&!q$scientific_admission&&!q$authorization_granted)
check(identical(statusof(q,id(sk,"structure")),"satisfied"))
check(identical(statusof(q,id(sk,"nonempty_roster")),"satisfied"))
check(identical(statusof(q,id(sk,"serial_execution")),"unresolved"))
for(n in c(IN,IX,L,P))check(identical(statusof(q,path(n,"interface_access")),"satisfied"))
for(n in c("reference_admission","replication_contract","complete_eligible_cohort","qualified_reduction"))
    check(identical(statusof(q,id(ek,n)),"unresolved"))
for(n in c("complete_cohort","at_least_two_units","positive_mean_squared_error","finite_second_moment_of_contributions","iid_outer_unit_premise"))
    check(identical(statusof(q,id(uk,"uncertainty",n)),"unresolved"))
check(identical(statusof(q,id(gk,"sampler","X")),"unresolved"))
sid<-names(q$information$dependency$elaboration$scenarios)
check(length(sid)==6L)
for(s in sid){
    check(identical(statusof(q,id(mk,"input_type",s,"n")),"satisfied"))
    check(identical(statusof(q,id(mk,"input_type",s,"X")),"satisfied"))
    check(identical(statusof(q,id(gk,"observation_shape",s,"X")),"satisfied"))
    check(identical(statusof(q,id(mk,"realized_port",s,"\u03bc\u0302")),"unresolved"))
    b<-q$reported_expression_candidates[[id(mk,"local",s,"a")]]
    check(length(b$requirements)==1L)
    check(identical(b$reported_candidates[[1L]]$status,"satisfied")&&!b$reported_candidates[[1L]]$admitted)
    check(identical(statusof(q,b$requirements[[1L]]$id),"unresolved"))
}
check(length(unique(vapply(q$requirements,function(x)x$id,character(1))))==length(q$requirements))
check(all(vapply(q$mechanical_evidence,function(e)e$admitted&&e$basis=="mechanical",logical(1))))
check(identical(pre,fn("sl_e_gate")(token(sk),"execution_readiness","preflight",q$requirements,q$mechanical_evidence)))
check(identical(f,fn("sl_e_gate")(token(sk),"execution_readiness","report_policy",q$requirements,q$mechanical_evidence)))
check(length(pre$deferred)==0L&&length(f$deferred)==0L)
check(isTRUE(fn("sl_c15c_check")(q,raw(src),profile,"c15c","r1","CustomMetric")))
# Private-derived factor: denied interface is an explicit violated gate.
z<-resolve(sub("[20, 50, 100]","\u03bc+20",src,fixed=TRUE))
for(n in c(IN,IX,L,P))check(identical(statusof(z,path(n,"interface_access")),"violated"))
check(identical(z$full_gate$status,"blocked"))
# Empty design: retain static expression obligations, invent no scenario.
z<-resolve(sub("[20, 50, 100]","[]",src,fixed=TRUE))
check(identical(statusof(z,id(sk,"nonempty_roster")),"violated"))
check(length(z$information$dependency$elaboration$scenarios)==0L)
check(id(mk,"inventory_local","a") %in% names(z$reported_expression_candidates))
check(!any(vapply(z$requirements,function(r)identical(r$predicate$check,"conditional_input_compatibility"),logical(1))))
# A nonzero denominator obligation is not resolved by static typing.
z<-resolve(sub("a = mean(X)","a = mean(X)/mean(X)",src,fixed=TRUE))
for(s in names(z$information$dependency$elaboration$scenarios)){
    b<-z$reported_expression_candidates[[id(mk,"local",s,"a")]]
    r<-Filter(function(x)identical(x$predicate$code,"NONZERO"),b$requirements)
    check(length(r)==1L&&identical(statusof(z,r[[1L]]$id),"unresolved"))
}
mut<-q;mut$full_gate$status<-"pass_relative_to_admitted_evidence"
err(fn("sl_c15c_check")(mut,raw(src),profile,"c15c","r1","CustomMetric"),"VALIDATION_REPLAY")
err(fn("sl_c15c_check")(q,raw(src),profile,"c15c","r2","CustomMetric"),"VALIDATION_REPLAY")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.5C SCOPED NATIVE SCIENTIFIC VALIDATION PASS; %d focused assertions plus inherited C1 and W2E1; source-bound I3E requirements, scoped mechanical receipts, retained unadmitted expression obligations, blocked readiness and replay; no execution or scientific admission\n",k))
