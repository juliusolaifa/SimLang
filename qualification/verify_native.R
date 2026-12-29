args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
nassert<-0L
check<-function(ok){if(!isTRUE(ok))stop(sprintf("C2.2 assertion %d failed: %s",nassert+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);nassert<<-nassert+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c2-1-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
old<-new.env(parent=ns)
hashes<-c("scalar.R"="44902459a4ea33223c3f5ac5756dbcc4a00a8f4e750663f8f463392bdafd38b2","arrays.R"="83ab8e3e956ead7b6b85f98a695031c759dba643e8d17eee9f01e5669bf470b9")
for(p in names(hashes)){
 f<-file.path(root,"c2-2-reference",p)
 check(identical(digest::digest(file=f,algo="sha256",serialize=FALSE),unname(hashes[[p]])))
 sys.source(f,envir=old)
}
prim<-fn("sl_c4_primitive");guard<-fn("sl_c2_primitive_guard");value<-fn("sl_c2_primitive_value")
capture<-function(f,form,op,x,e)tryCatch(f(form,op,x,e),error=function(z)list(error=z$code,message=conditionMessage(z)))
# Independent integer/dyadic reference formulas; bounded exact arithmetic.
for(a in -6:6)for(b in -6:6){
 for(op in c("+","-","*","/","<","<=",">",">=","==","!=")){
  x<-list(as.double(a),as.double(b));e<-c(TRUE,TRUE)
  r<-capture(prim,"binary",op,x,e)
  check(identical(r,capture(old$sl_c4_primitive,"binary",op,x,e)))
  if(op=="/"&&b==0){check(identical(r$error,"MATHEMATICAL_DOMAIN"));next}
  expected<-switch(op,"+"=a+b,"-"=a-b,"*"=a*b,"/"=a/b,"<"=a<b,"<="=a<=b,">"=a>b,">="=a>=b,"=="=a==b,"!="=a!=b)
  check(isTRUE(all.equal(r$value,expected,tolerance=0)))
  if(op!="/"||a%%b==0)check(isTRUE(r$exact))
 }
}
for(a in -4:4)for(b in -3:3)for(e in list(c(TRUE,TRUE),c(TRUE,FALSE),c(FALSE,TRUE),c(FALSE,FALSE))){
 x<-list(as.double(a),as.double(b))
 check(identical(capture(prim,"binary","^",x,e),capture(old$sl_c4_primitive,"binary","^",x,e)))
}
for(op in c("sqrt","log","exp","abs"))for(a in c(-1000,-4,-1,0,1,4,1000))for(e in c(TRUE,FALSE)){
 check(identical(capture(prim,"call",op,list(a),e),capture(old$sl_c4_primitive,"call",op,list(a),e)))
}
check(identical(prim("binary","*",list(2^1000,2^1000),c(TRUE,TRUE))$code,"NONFINITE_REPRESENTATION"))
check(identical(prim("binary","*",list(2^-1000,2^-1000),c(TRUE,TRUE))$code,"NONZERO_UNDERFLOW"))
check(identical(guard("binary","==",list(1,1),c(TRUE,FALSE))$code,"UNRESOLVED_COMPARISON"))
check(identical(guard("binary","/",list(1,0),c(TRUE,FALSE))$code,"UNRESOLVED_DOMAIN"))
check(identical(value("call","sqrt",list(4),TRUE),list(value=2,exact=TRUE)))
check(identical(value("call","exp",list(0),TRUE),list(value=1,exact=TRUE)))
# Full outcome and trace parity with isolated parent evaluator definitions.
profile<-fn("sl_installed_profile")()
scalar<-fn("sl_b4_evaluate");array<-fn("sl_c4_evaluate")
cases<-c("1 + 2","2 - 5","6 / 2","1 / 3","2 ^ 4","sqrt(4)","log(1)","exp(0)","abs(-3)","1 < 2","1 == 2","1 / 0","sqrt(-1)","exp(1000)","exp(-1000)","0.1 == 0.1")
for(s in cases){
 check(identical(scalar(s,profile),old$sl_b4_evaluate(s,profile)))
 check(identical(array(s,profile),old$sl_c4_evaluate(s,profile)))
}
for(s in c("1 + 2","6 / 2","sqrt(4)","exp(0)"))check(scalar(s,profile)$status=="Available"&&array(s,profile)$status=="Available")
# Native typed inputs with explicit row-major shape, no implicit repair.
typ<-fn("sl_c_type");dimn<-fn("sl_c_dim");realize<-fn("sl_c4_realize")
mk<-function(domain,d)typ(domain,lapply(d,dimn))
mat<-mk("Real",c(2L,2L));vec<-mk("Real",2L)
env<-list(A=fn("sl_c4_binding")(mat,TRUE),B=fn("sl_c4_binding")(mat,TRUE),v=fn("sl_c4_binding")(vec,TRUE))
store<-list(A=realize(mat,as.list(c(1,2,3,4)),"native","A",c(2L,2L)),B=realize(mat,as.list(c(2,0,0,2)),"native","B",c(2L,2L)),v=realize(vec,as.list(c(1,2)),"native","v",2L))
for(z in store)check(z$status=="Available")
refs<-list("A + B"=c(3,2,3,6),"transpose(A)"=c(1,3,2,4),"A @ B"=c(2,4,6,8),"det(A)"=-2,"inverse(B)"=c(.5,0,0,.5),"trace(A)"=5)
for(s in names(refs)){
 r<-array(s,profile,env,store);check(identical(r,old$sl_c4_evaluate(s,profile,env,store)))
 check(r$status=="Available")
 check(isTRUE(all.equal(fn("sl_c4_values")(r$outcome),refs[[s]],tolerance=0)))
}
r<-array("A + v",profile,env,store);check(r$status=="Diagnostic")
sing<-store;sing$A<-realize(mat,as.list(c(1,2,2,4)),"native","A",c(2L,2L))
check(array("inverse(A)",profile,env,sing)$status=="Diagnostic")
psd<-mk("PSD",c(2L,2L));pd<-mk("PD",c(2L,2L))
check(realize(psd,as.list(c(1,1,1,1)),"native","P",c(2L,2L))$status=="Available")
check(realize(pd,as.list(c(1,1,1,1)),"native","P",c(2L,2L))$status=="Diagnostic")
check(realize(psd,as.list(c(1,2,2,1)),"native","P",c(2L,2L))$status=="Diagnostic")
check(realize(psd,as.list(c(1,0,1,1)),"native","P",c(2L,2L))$status=="Diagnostic")
check(realize(psd,as.list(c(1.5,0,0,1.5)),"native","P",c(2L,2L))$status=="Unavailable")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C2.2 SCOPED NATIVE SCALAR ARRAY STRUCTURED MATHEMATICS PASS; %d focused assertions plus C2.1 inherited; shared primitives, exact parent replay, row-major matrix references, domain and structured refusal; no new carriers, algorithms or scientific admission\n",nassert))
