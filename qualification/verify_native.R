args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.3E assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
design<-function(n,lines)paste(c(paste("design",n,"{"),lines,"}"),collapse="\n")
module<-function(...)paste(...,sep="\n")
resolve<-function(s,name="D",rev="r1",max_rows=256L,kind="template")fn("sl_c13e_resolve")(raw(s),profile,"c13e",rev,name,kind,max_rows)
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-3d-r2-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
decode<-function(v)if(v$kind=="boolean")v$value else as.numeric(v$literal)
tuple<-function(q,n)sort(vapply(q$assignments,function(r)paste(vapply(r[n],function(x)as.character(decode(x)),character(1)),collapse=":"),character(1),USE.NAMES=FALSE))
factor<-function(n,values,public=FALSE)design(n,c(paste0("x : Real = [",paste(values,collapse=","),"]"),if(public)"public(x)"))
# Independent base set comparisons over small finite exact integer assignments.
subsets<-list(integer(),1L,2L,3L,c(1L,2L),c(2L,3L),1:3)
for(a in subsets)for(b in subsets)for(op in c("union","intersect","difference")){
    ss<-module(factor("A",a,TRUE),factor("B",b),paste0("design D = ",op,"(A,B)"))
    z<-resolve(ss)
    ref<-switch(op,union=unique(c(a,b)),intersect=a[a %in% b],difference=a[!a %in% b])
    check(identical(tuple(z,"x"),sort(as.character(ref))))
    check(length(z$composition$operand$lineage)==length(ref)&&identical(z$public_requested,list()))
    check(all(vapply(z$composition$operand$lineage,function(v)!is.null(v$left)||!is.null(v$right),logical(1))))
}
A<-design("A",c("x : Real = [1,2,3]","n : Natural = [1,2]","public(x,n)"))
B<-design("B",c("n : Natural = [2,3]","x : Real = [2,3,4]","public(x)"))
ss<-module(A,B,"design D = union(A,B)")
q<-resolve(ss)
check(length(q$assignments)==10L&&identical(q$public_requested,list("x")))
check(identical(q$assignments,resolve(module(A,B,"design D = union(B,A)"))$assignments))
check(length(resolve(module(A,B,"design D = intersect(A,B)"))$assignments)==2L)
check(length(resolve(module(A,B,"design D = difference(A,B)"))$assignments)==4L)
check(identical(q$assignments,resolve(module(A,B,"design D = union(difference(A,B),union(intersect(A,B),difference(B,A)))"))$assignments))
check(!q$scientific_ir&&!q$scientific_admission&&!q$authorization_granted&&!q$runnable&&!q$dispatch_authorized)
check(isTRUE(fn("sl_c13e_check")(q,raw(ss),profile,"c13e","r1","D")))
for(n in 1:6)for(p in 1:5){
    ss0<-module(design("A",c(paste0("n : Natural = [",paste(seq_len(n),collapse=","),"]"),
       paste0("p : Natural = [",paste(seq_len(p),collapse=","),"]"),"public(n,p)")),
       'design D = project(A, factors=["n"])')
    z<-resolve(ss0)
    check(identical(tuple(z,"n"),sort(as.character(seq_len(n)))))
    check(all(lengths(z$composition$operand$lineage)==p))
    check(identical(z$public_requested,list("n"))&&identical(names(z$types),"n"))
    check(length(unique(unlist(z$composition$operand$lineage,use.names=FALSE)))==n*p)
}
z<-resolve(module(A,'design D = project(A, factors=["x","n"])'))
a<-resolve(module(A,'design D = project(A, factors=["n","x"])'))
check(identical(z$assignments,a$assignments))
z<-resolve(module(A,'design D = project(A, factors=[])'))
check(length(z$assignments)==1L&&identical(z$assignments[[1L]],list())&&identical(z$types,list()))
check(identical(z$public_requested,list())&&length(z$composition$operand$lineage[[1L]])==6L)
check(identical(resolve(module(A,'design D = cross(A,project(A,factors=[]))'))$assignments,resolve(A,name="A")$assignments))
z<-resolve(module(factor("A",integer()),'design D = project(A, factors=[])'))
check(length(z$assignments)==0L&&identical(z$types,list())&&identical(z$status,"empty_assignment_set"))
z<-resolve(module(A,B,'design D = union(project(A,factors=[]),project(B,factors=[]))'))
check(length(z$assignments)==1L&&identical(z$assignments[[1L]],list()))
z<-resolve(module(design("A","x : Real = [1,1.00000000000000000000001]"),
                  design("B","x : Real = 1.0"),"design D = difference(A,B)"))
check(length(z$assignments)==1L&&identical(z$assignments[[1L]]$x$exact,fn("sl_b_scalar")("1.00000000000000000000001")$exact))
err(resolve(module(factor("A",integer()),design("B","x : Natural = 1"),"design D = union(A,B)")),"DESIGN_SCHEMA")
err(resolve(module(A,design("B","x : Real = 1"),"design D = difference(A,B)")),"DESIGN_SCHEMA")
err(resolve(module(factor("A",1:2),factor("B",3:4),"design D = union(A,B)"),max_rows=3L),"DESIGN_RESOURCE")
err(resolve(module(A,'design D = project(A,factors=["missing"])')),"DESIGN_SCHEMA")
err(resolve(module(A,'design D = project(A,factors=["n","n"])')),"DESIGN_SCHEMA")
err(resolve(module(A,'design D = project(A,factors=[n])')),"DESIGN_ARGUMENT")
err(resolve(module(A,'design D = project(A,["n"])')),"DESIGN_ARGUMENT")
err(resolve(module(A,"design D = union(A,D)")),"DESIGN_CYCLE")
bad<-q;bad$composition$operand$lineage[[1L]]$left<-"forged"
err(fn("sl_c13e_check")(bad,raw(ss),profile,"c13e","r1","D"),"DESIGN_REPLAY")
err(fn("sl_c13e_check")(q,raw(ss),profile,"c13e","r2","D"),"DESIGN_REPLAY")
# R1: independent empty-schema identity, all cardinality cases for
# zero-coordinate set algebra, cross/join, projection and nonempty parity.
token<-fn("sl_c13a_row_token")
check(identical(token(list(),list()),"8:scenario"))
check(identical(token(list(x=fn("sl_b_scalar")("1")),list()),"8:scenario"))
for(l in c(FALSE,TRUE))for(r in c(FALSE,TRUE))for(op in c("cross","join","union","intersect","difference")){
    ss1<-module(factor("A",if(l)1:2 else integer()),factor("B",if(r)3:4 else integer()),
        'design L = project(A,factors=[])','design R = project(B,factors=[])',
        paste0("design D = ",op,"(L,R)"))
    e<-resolve(ss1)
    expected<-switch(op,cross=l&&r,join=l&&r,union=l||r,intersect=l&&r,difference=l&&!r)
    check(identical(e$types,list())&&identical(e$public_requested,list()))
    check(identical(e$assignments,if(expected)setNames(list(list()),"8:scenario")else list()))
    check(identical(e$status,if(expected)"finite_assignment_set_candidate"else"empty_assignment_set"))
    check(length(e$composition$operand$lineage)==as.integer(expected))
    check(!e$runnable&&!e$authorization_granted&&!e$scientific_admission)
    check(isTRUE(fn("sl_c13e_check")(e,raw(ss1),profile,"c13e","r1","D")))
}
for(op in c("cross","join"))for(side in c("left","right")){
    expr<-if(side=="left")paste0(op,"(E,A)")else paste0(op,"(A,E)")
    ss1<-module(A,'design E = project(A,factors=[])',paste0("design D = ",expr))
    e<-resolve(ss1);original<-resolve(A,name="A")
    check(identical(e$assignments,original$assignments)&&identical(e$types,original$types))
    check(identical(e$public_requested,original$public_requested))
    check(length(e$composition$operand$lineage)==6L)
}
ss1<-module(A,'design E = project(A,factors=[])','design D = project(E,factors=[])')
e<-resolve(ss1)
check(identical(e$assignments,setNames(list(list()),"8:scenario")))
check(identical(e$composition$operand$lineage[[1L]],list("8:scenario")))
# All eight adopted Book II mathematical domains and ASCII aliases.
# Unicode escapes keep the test source portable while actual DSL bytes
# are UTF-8 mathematical glyphs. Compare types and exact row IDs.
pairs<-list(c("\u211d","Real","[-1,0,1.5]"),
 c("\u211d\u208a","PositiveReal","[0.5,2]"),
 c("\u211d\u2080\u208a","NonnegativeReal","[0,0.5]"),
 c("\u2124","Integer","[-2,0,3]"),
 c("\u2115","Natural","[0,1,2]"),
 c("\u2115\u208a","PositiveInteger","[1,2]"),
 c("\u211a","Rational","[-0.5,0.25]"),
 c("\U0001d539","Boolean","[true,false]"))
for(v in pairs){
    a0<-design("A",paste0("x : ",v[1L]," = ",v[3L]))
    a1<-design("A",paste0("x : ",v[2L]," = ",v[3L]))
    u<-resolve(a0,name="A");w<-resolve(a1,name="A")
    check(identical(u$types,w$types))
    check(identical(u$assignments,w$assignments))
    check(!identical(u$declaration$source_sha256,w$declaration$source_sha256))
    b<-design("B",paste0("x : ",v[2L]," = ",v[3L]))
    j<-resolve(module(a0,b,"design D = intersect(A,B)"))
    check(identical(j$assignments,u$assignments))
}
a0<-design("A",c("n : \u2115\u208a = [50,100]","p : \u2115\u208a = [2,5,10]","public(n,p)"))
a1<-design("A",c("n : PositiveInteger = [50,100]","p : PositiveInteger = [2,5,10]","public(n,p)"))
u<-resolve(module(a0,'design D = project(A,factors=["n"])'))
w<-resolve(module(a1,'design D = project(A,factors=["n"])'))
check(identical(u$types,w$types)&&identical(u$assignments,w$assignments))
check(identical(tuple(u,"n"),c("100","50"))&&identical(u$public_requested,list("n")))
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.3E SCOPED NATIVE DESIGN SET ALGEBRA PASS; %d focused assertions plus inherited C1.3D/C/B/A C1.2 C1.1; exact common-schema set operations, projection collapse, empty-schema identity, conservative requests and source replay; no authorization or execution\n",k))
