args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.3D assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
design<-function(n,lines)paste(c(paste("design",n,"{"),lines,"}"),collapse="\n")
module<-function(...)paste(...,sep="\n")
resolve<-function(s,name="D",rev="r1",max_rows=256L,kind="template")fn("sl_c13d_resolve")(raw(s),profile,"c13d",rev,name,kind,max_rows)
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-3c-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
decode<-function(v)if(v$kind=="boolean")v$value else as.numeric(v$literal)
tuple<-function(q,n)sort(vapply(q$assignments,function(r)paste(vapply(r[n],function(x)as.character(decode(x)),character(1)),collapse=":"),character(1),USE.NAMES=FALSE))
src<-module("design D = cross(Sizes, Effects)",design("Sizes",c("n : PositiveInteger = [50,100,500]","public(n)")),
    design("Effects","beta : Real = [0,0.5,1]"))
# Regression for the original fixture failure: paste(collapse=...) without
# sep joins multiple scalar arguments with a space, not a logical newline.
old_module<-function(...)paste(...,collapse="\n")
bad_source<-old_module("design D = cross(Sizes, Effects)",
    design("Sizes",c("n : PositiveInteger = [50,100,500]","public(n)")),
    design("Effects","beta : Real = [0,0.5,1]"))
bad_parse<-tryCatch(sl_parse_source(raw(bad_source),"module"),error=function(e)e)
check(inherits(bad_parse,"simlang_parse_error")&&identical(bad_parse$code,"EXPECTED_TOKEN"))
check(bad_parse$line==1L&&bad_parse$column==34L&&bad_parse$byte_start==33L)
check(identical(bad_parse$actual_value,"design"))
parsed<-sl_parse_source(raw(src),"module")
check(length(parsed$tree$declarations)==3L)
check(identical(vapply(parsed$tree$declarations,function(x)x$name,character(1)),c("D","Sizes","Effects")))
q<-resolve(src)
check(length(q$assignments)==9L)
check(identical(tuple(q,c("n","beta")),sort(as.vector(outer(c(50,100,500),c(0,0.5,1),function(x,y)paste(x,y,sep=":"))))))
check(identical(q$public_requested,list("n")))
check(identical(q$composition$operand$form,"cross"))
check(length(q$composition$operand$lineage)==9L)
check(!q$scientific_ir&&!q$scientific_admission&&!q$authorization_granted&&!q$runnable&&!q$dispatch_authorized)
check(isTRUE(fn("sl_c13d_check")(q,raw(src),profile,"c13d","r1","D")))
a<-resolve(sub("cross(Sizes, Effects)","cross(Effects, Sizes)",src,fixed=TRUE))
check(identical(q$assignments,a$assignments)&&identical(q$public_requested,a$public_requested))
# Natural join over exact shared factor; only jointly requested shared public.
L<-design("A",c("n : PositiveInteger = [1,2,3]","x : Real = [10,20]","public(n,x)"))
R<-design("B",c("n : PositiveInteger = [2,3,4]","y : Real = [5,6]","public(y)"))
src2<-module("design D = join(A,B)",L,R)
z<-resolve(src2)
check(length(z$assignments)==8L)
check(identical(z$public_requested,list("x","y")))
check(identical(z$composition$operand$shared,list("n")))
check(identical(tuple(z,c("n","x","y")),sort(with(expand.grid(n=2:3,x=c(10,20),y=5:6),paste(n,x,y,sep=":")))))
p<-resolve(module("design D = join(A,B)",L,sub("public(y)","public(n,y)",R,fixed=TRUE)))
check(identical(p$public_requested,list("n","x","y")))
check(identical(p$assignments,z$assignments))
for(a in 1:6)for(b in 1:6){
    aa<-design("A",c(paste0("n : Natural = [",paste(1:a,collapse=","),"]"),"x : Real = [1,2]"))
    bb<-design("B",c(paste0("n : Natural = [",paste(2:(b+1L),collapse=","),"]"),"y : Real = [3,4]"))
    v<-resolve(module(aa,bb,"design D = join(A,B)"))
    nn<-intersect(1:a,2:(b+1L))
    ref<-expand.grid(n=nn,x=1:2,y=3:4)
    ex<-sort(if(nrow(ref))with(ref,paste(n,x,y,sep=":"))else character())
    check(identical(tuple(v,c("n","x","y")),ex))
    check(length(v$assignments)==length(nn)*4L)
    check(length(v$composition$operand$lineage)==length(v$assignments))
}
# R2 focused regressions: empty cross/join on either/both operands,
# nonmatching nonempty operands, restriction-created emptiness and nesting.
for(op in c("cross","join"))for(side in c("left","right","both")){
    shared<-op=="join"
    l<-design("A",c(paste0("n : Natural = ",if(side %in% c("left","both"))"[]"else"[1,2]"),"public(n)"))
    rn<-if(shared)"n"else"x"
    r<-design("B",c(paste0(rn," : Natural = ",if(side %in% c("right","both"))"[]"else"[1,2]"),paste0("public(",rn,")")))
    ss<-module(l,r,paste0("design D = ",op,"(A,B)"))
    e<-resolve(ss)
    check(identical(e$assignments,list())&&identical(e$composition$operand$lineage,list()))
    check(identical(e$status,"empty_assignment_set")&&!e$runnable&&!e$authorization_granted)
    check(identical(names(e$types),if(shared)"n"else c("n","x")))
    check(identical(e$public_requested,if(shared)list("n")else list("n","x")))
    check(length(e$composition$operand$operands)==2L)
    check(isTRUE(fn("sl_c13d_check")(e,raw(ss),profile,"c13d","r1","D")))
}
ss<-module(design("A",c("n : Natural = 1","public(n)")),
    design("B","n : Natural = 2"),"design D = join(A,B)")
e<-resolve(ss)
check(identical(e$assignments,list())&&identical(e$composition$operand$lineage,list()))
check(identical(e$public_requested,list())&&identical(names(e$types),"n"))
check(all(vapply(e$composition$operand$operands,function(x)length(x$assignments)==1L,logical(1))))
check(isTRUE(fn("sl_c13d_check")(e,raw(ss),profile,"c13d","r1","D")))
ss<-module(design("A",c("n : Natural = [1,2]","where false","public(n)")),
    design("B","x : Real = 1"),design("C","y : Real = 2"),
    "design D = cross(cross(A,B),C)")
e<-resolve(ss)
check(identical(e$assignments,list())&&identical(e$composition$operand$lineage,list()))
check(identical(names(e$types),c("n","x","y"))&&identical(e$public_requested,list("n")))
check(length(e$composition$operand$operands[[1L]]$operands[[1L]]$source_contract$unrestricted_assignments)==2L)
check(isTRUE(fn("sl_c13d_check")(e,raw(ss),profile,"c13d","r1","D")))
# Multi-key and exact decimal equality, including near binary64 ties.
v<-resolve(module(design("A",c("n : Natural = [1,2]","x : Real = [1,1.00000000000000000000001]","flag : Boolean = [true,false]")),
    design("B",c("x : Real = 1.0","flag : Boolean = true","y : Real = 5")),"design D = join(A,B)"))
check(length(v$assignments)==2L)
check(all(vapply(v$assignments,function(r)identical(r$x$exact,fn("sl_b_scalar")("1")$exact)&&r$flag$value,logical(1))))
# Nested composition and aliases retain exact assignment and source ownership.
v<-resolve(module("design D = C","design C = join(cross(A,B),E)",
    design("A","n : Natural = [1,2]"),design("B","x : Real = [0,1]"),design("E",c("n : Natural = 2","y : Real = 3"))))
check(identical(tuple(v,c("n","x","y")),c("2:0:3","2:1:3")))
check(identical(v$composition$operand$form,"reference"))
v<-resolve(module(design("A","n : Real = []"),design("B","x : Real = [1,2]"),"design D = cross(A,B)"))
check(length(v$assignments)==0L&&identical(v$status,"empty_assignment_set")&&identical(names(v$types),c("n","x")))
v<-resolve(module(design("A","n : Real = [1,2]"),design("B","x : Real = [3,4]"),"design D = join(A,B)"))
check(length(v$assignments)==4L)
# Restrictions remain source-bound and no unselected assignment enters composition.
v<-resolve(module(design("A",c("n : Natural = [1,2,3]","where n>1")),design("B","x : Real = [1,2]"),"design D = cross(A,B)"))
check(identical(tuple(v,c("n","x")),c("2:1","2:2","3:1","3:2")))
err(resolve(module(L,R,"design D = cross(A,B)")),"DESIGN_SCHEMA")
err(resolve(module(design("A","n : Real = []"),design("B","n : Natural = 1"),"design D = join(A,B)")),"DESIGN_SCHEMA")
err(resolve(module(design("A","x : Real = [1,2]"),design("B","y : Real = [3,4]"),"design D = cross(A,B)"),max_rows=3L),"DESIGN_RESOURCE")
err(resolve(module(L,"design D = join(A,Missing)")),"DESIGN_REFERENCE")
err(resolve(module(L,"design D = join(A,D)")),"DESIGN_CYCLE")
err(resolve(module(L,"design D = cross(A)")),"DESIGN_ARGUMENT")
err(resolve(module(L,R,"design D = cross(left=A,right=B)")),"DESIGN_ARGUMENT")
err(resolve(module(L,R,"design D = union(A,B)")),"DESIGN_OPERATOR")
bad<-q;bad$composition$operand$lineage[[1L]]$left<-"forged"
err(fn("sl_c13d_check")(bad,raw(src),profile,"c13d","r1","D"),"DESIGN_REPLAY")
err(fn("sl_c13d_check")(q,raw(src),profile,"c13d","r2","D"),"DESIGN_REPLAY")
# Attach exact reusable design to original NormalMean study via design reference.
z0<-sl_read(file.path(root,"c1-1","book-13-source.qmd"));ll<-strsplit(rawToChar(z0),"\n",fixed=TRUE)[[1L]]
fence<-strrep(intToUtf8(96L),3L);i<-which(ll==paste0(fence,"simlang"))[1L];j<-which(seq_along(ll)>i&ll==fence)[1L]
normal<-paste(ll[seq.int(i+1L,j-1L)],collapse="\n")
normal<-sub("design[[:space:]]*\\{[^}]*\\}","design = D",normal)
v<-resolve(module(src,normal),name="NormalMean",kind="inline")
check(identical(v$assignments,q$assignments))
check(identical(v$owner,v$declaration$roots[[1L]]$B$D[[1L]]))
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.3D SCOPED NATIVE CROSS JOIN PASS; %d focused assertions plus inherited C1.3C/B/A C1.2 C1.1; exact typed composition, operand and assignment lineage, conservative public requests, source replay; no authorization or execution\n",k))
