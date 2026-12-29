args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.6C assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
resolve<-function(s,rev="r1")fn("sl_c16a_elaborate")(raw(s),profile,"c16c",rev,"CustomMetric")
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-6a-r3-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
txt<-rawToChar(sl_read(file.path(root,"wave2","CustomMetric.study.siml")));Encoding(txt)<-"UTF-8"
method0<-paste(c("    method Mean {","        output \u03bc\u0302 : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-"    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)"
src<-paste(sub(method0,method1,txt,fixed=TRUE),
    "method MeanTemplate {\n input n : \u2115\u208a\n input X : \u211d(n)\n target T : \u211d\n a = mean(X)\n output \u03bc\u0302 : Estimate(T) = a\n}",sep="\n")
q<-resolve(src);ir<-q$ir;reg<-ir$rho
key<-fn("sl_key");path<-fn("sl_i3_path");token<-fn("sl_key_token")
scope<-path("c16c","study","CustomMetric")
child<-function(kind,n)key(kind,path(scope,kind,n),"r1")
tk<-child("target",path("name","center"));mk<-child("method","Mean")
ek<-child("evaluation",path("name","R"))
boundary<-fn("sl_c16c_boundary")
verified<-function(x,s=src,rev="r1")fn("sl_c16c_verified_ir")(x,raw(s),profile,"c16c",rev,"CustomMetric")
check(identical(q$authority,fn("sl_c16c_authority")()))
check(identical(q$authority$normalized_contract,"ir.rho")&&!q$authority$fallback)
check(isTRUE(boundary(q)))
check(identical(verified(q),ir))
check(identical(sl_compile(raw(src),"c16c","r1",study="CustomMetric"),q))
idx<-q$source_custody$syntax_index
check(identical(idx$status,"unelaborated")&&!idx$runnable)
check(!identical(fn("sl_reg_get")(reg,tk)$payload,fn("sl_reg_get")(idx$registry,tk)$payload))
err(fn("sl_reg_extend")(reg,idx$registry),"REVISION_CONFLICT")
err(verified(idx),"IR_AUTHORITY")
err(verified(reg),"IR_AUTHORITY")
err(verified(ir),"IR_AUTHORITY")
bad<-q;bad$authority$normalized_contract<-"source_custody.syntax_index.registry"
err(verified(bad),"IR_AUTHORITY")
bad<-q;bad$ir$rho<-idx$registry
err(verified(bad),"IR_REPLAY")
bad<-q;bad$source_custody$syntax_index$status<-"elaborated"
err(boundary(bad),"IR_CUSTODY")
bad<-q;bad$runnable<-TRUE
err(boundary(bad),"IR_READINESS")
bad<-q;bad$computational$order<-rev(bad$computational$order)
err(boundary(bad),"IR_GRAPH")
bad<-q;bad$policy$lineage<-"another_lineage"
err(boundary(bad),"IR_POLICY")
bad<-q;bad$validation$full_gate$status<-"pass_relative_to_admitted_evidence"
err(boundary(bad),"IR_VALIDATION")
bad<-q;bad$source_custody$source_sha256<-paste(rep("0",64L),collapse="")
err(verified(bad),"IR_REPLAY")
sid<-names(q$scenarios)[[1L]]
bad<-q;bad$scenarios[[sid]]$methods[[token(mk)]]$ports[["\u03bc\u0302"]]$admitted<-TRUE
err(boundary(bad),"IR_PORT")
bad<-q;bad$scenarios[[sid]]$evaluations[[token(ek)]]$reference_admitted<-TRUE
err(boundary(bad),"IR_EVALUATION")
err(verified(q,rev="r2"),"IR_REPLAY")
b<-sl_read(system.file("examples","normal-baseline.sim",package="SimLang"))
legacy<-sl_compile(b,"legacy","r1")
check(identical(legacy,fn("sl_f_elaborate")(b,profile,"legacy","r1")))
err(verified(legacy),"IR_AUTHORITY")
err(sl_compile(raw(src),"c16c","r1",study="missing"),"TEMPLATE_STUDY")
err(sl_compile(raw(txt),"c16c","r1",study="CustomMetric"),"TEMPLATE_METHOD_PROFILE")
err(sl_compile(raw(sub("Mean.\u03bc\u0302","Mean.missing",src,fixed=TRUE)),"c16c","r1",study="CustomMetric"),"METRIC_PORT")
denied_src<-sub("[20, 50, 100]","\u03bc+20",src,fixed=TRUE)
z<-resolve(denied_src)
inid<-path(path(token(mk),"input","n"),"interface_access")
check(identical(z$validation$full_gate$records[[inid]]$status,"violated"))
check(identical(verified(z,denied_src),z$ir)&&!z$runnable)
empty_src<-sub("[20, 50, 100]","[]",src,fixed=TRUE)
z<-resolve(empty_src)
check(length(z$scenarios)==0L&&identical(verified(z,empty_src),z$ir)&&!z$runnable)
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.6C SCOPED NATIVE ARCHITECTURAL RECONCILIATION PASS; %d focused assertions plus inherited C1 and W2E1; normalized authority, source-bound verified IR handoff, final-registry policy/graph/validation/port consistency, no fallback, refusal and replay controls; no general runtime migration or admission\n",k))
