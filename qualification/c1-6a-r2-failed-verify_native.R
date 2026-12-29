args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.6A assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
resolve<-function(s,rev="r1")fn("sl_c16a_elaborate")(raw(s),profile,"c16a",rev,"CustomMetric")
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-5c-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
txt<-rawToChar(sl_read(file.path(root,"wave2","CustomMetric.study.siml")));Encoding(txt)<-"UTF-8"
method0<-paste(c("    method Mean {","        output \u03bc\u0302 : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-"    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)"
src<-paste(sub(method0,method1,txt,fixed=TRUE),
    "method MeanTemplate {\n input n : \u2115\u208a\n input X : \u211d(n)\n target T : \u211d\n a = mean(X)\n output \u03bc\u0302 : Estimate(T) = a\n}",sep="\n")
q<-resolve(src);ir<-q$ir;reg<-ir$rho
key<-fn("sl_key");path<-fn("sl_i3_path");token<-fn("sl_key_token")
sk<-key("study",path("c16a","module","CustomMetric"),"r1")
scope<-path("c16a","study","CustomMetric")
child<-function(kind,n)key(kind,path(scope,kind,n),"r1")
getrec<-function(k)fn("sl_reg_get")(reg,k)$payload
check(identical(names(ir),c("v","s","rho","B"))&&identical(ir$v,"0.1")&&identical(ir$s,sk))
check(identical(names(ir$B),c("A","D","G","T","M","E","R")))
check(identical(unname(lengths(ir$B)),c(1L,1L,1L,1L,1L,2L,1L)))
check(isTRUE(fn("sl_reg_check")(reg)))
for(n in names(ir$B))for(contract_key in ir$B[[n]])check(identical(fn("sl_reg_get")(reg,contract_key)$key,contract_key))
check(identical(fn("sl_i3_canonical")(ir$B),getrec(sk)$responsibilities))
dk<-child("design","component");gk<-child("generator","component")
tk<-child("target",path("name","center"));mk<-child("method","Mean")
ek<-child("evaluation",path("name","R"));uk<-child("evaluation",path("name","U"))
rk<-child("replication","component")
d<-getrec(dk);g<-getrec(gk);m<-getrec(mk);r<-getrec(rk)
# Registry dependencies are unnamed sequences, not named formal-slot maps.
deps<-fn("sl_reg_get")(reg,mk)$dependencies
check(is.null(names(deps))&&length(deps)==4L)
md<-key("method",path("c16a","module","MeanTemplate"),"r1")
edge<-fn("sl_edge")
want<-list(edge("template",md),edge("data",dk),edge("data",gk),edge("descriptive",tk))
edgeid<-function(e)path(e$relation,token(e$key))
check(identical(vapply(deps,edgeid,character(1)),sort(vapply(want,edgeid,character(1)),method="radix")))
check(all(vapply(reg$records,function(x)is.null(names(x$dependencies)),logical(1))))
err(fn("sl_record")(mk,m,setNames(want,c("a","b","c","T"))),"EDGE")
check(identical(fn("sl_record")(mk,m,want),fn("sl_reg_get")(reg,mk)))

check(length(d$assignments)==6L&&identical(names(d$assignments),names(q$scenarios)))
check(identical(g$observation_names,list("X"))&&identical(g$draws$X$realization,"pending"))
check(identical(fn("sl_key_token")(m$ports[["\u03bc\u0302"]]$target),token(tk)))
check(identical(r$policy,"fixed")&&identical(r$seed,2026L)&&identical(r$replicates,2000L))
check(identical(r$dependence,"pending_qualification"))
check(identical(getrec(ek)$population,"eligible")&&identical(fn("sl_key_token")(getrec(uk)$operand),token(ek)))
check(identical(q$validation$full_gate$status,"blocked")&&identical(q$validation$preflight$status,"blocked"))
check(!q$runnable&&!q$dispatch_authorized&&!q$scientific_admission&&!q$authorization_granted)
check(identical(q$source_custody$source_sha256,digest::digest(raw(src),algo="sha256",serialize=FALSE)))
for(sid in names(q$scenarios)){
    z<-q$scenarios[[sid]];role<-z$methods[[token(mk)]]$ports[["\u03bc\u0302"]]$role
    check(isTRUE(fn("sl_d_role_check")(reg,role)))
    check(identical(role$identity,z$instances[[token(tk)]]))
    check(identical(role$identity$scope$scenario,sid))
    check(!z$evaluations[[token(ek)]]$reference_admitted)
}
check(identical(q,sl_compile(raw(src),"c16a","r1",study="CustomMetric")))
check(isTRUE(fn("sl_c16a_check")(q,raw(src),profile,"c16a","r1","CustomMetric")))
# Existing compiler is unchanged on the installed frozen baseline.
b<-sl_read(system.file("examples","normal-baseline.sim",package="SimLang"))
check(identical(sl_compile(b,"legacy","r1"),fn("sl_f_elaborate")(b,profile,"legacy","r1")))
err(sl_compile(raw(src),"c16a","r1",study="missing"),"TEMPLATE_STUDY")
# Named actual argument order must not change the normalized registry.
z<-resolve(sub("n=context.n,X=observed.X,T=targets.center","T=targets.center,X=observed.X,n=context.n",src,fixed=TRUE))
check(identical(z$ir,q$ir))
check(!identical(z$source_custody$source_sha256,q$source_custody$source_sha256))
z<-resolve(sub("[20, 50, 100]","[]",src,fixed=TRUE))
check(length(z$scenarios)==0L&&length(fn("sl_reg_get")(z$ir$rho,dk)$payload$assignments)==0L&&!z$runnable)
z<-resolve(sub("[20, 50, 100]","\u03bc+20",src,fixed=TRUE))
check(identical(z$validation$full_gate$status,"blocked"))
inid<-path(token(mk),"input","n","interface_access")
check(identical(z$validation$full_gate$records[[inid]]$status,"violated"))
bad<-q;bad$ir$B$T<-list()
err(fn("sl_c16a_check")(bad,raw(src),profile,"c16a","r1","CustomMetric"),"IR_REPLAY")
err(fn("sl_c16a_check")(q,raw(src),profile,"c16a","r2","CustomMetric"),"IR_REPLAY")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.6A SCOPED NATIVE COMMON ELABORATION PASS; %d focused assertions plus inherited C1 and W2E1; seven-role normalized root, closed selected registry, public opt-in and legacy parity, named actual invariance, denied/empty and replay controls; no general normalization, admission or execution\n",k))
