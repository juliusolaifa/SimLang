args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.3A assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s));make<-function(lines)paste(c("design D {",lines,"}"),collapse="\n")
resolve<-function(s,name="D",kind="template",rev="r1",max_rows=256L)fn("sl_c13a_resolve")(raw(s),profile,"c13a",rev,name,kind,max_rows)
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-2c-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
# Independent expected values from exact small integer / decimal fixtures,
# not from the candidate row-token function.
decode<-function(v)if(v$kind=="boolean")v$value else as.numeric(v$literal)
pair<-function(q,a,b)sort(vapply(q$assignments,function(r)paste(decode(r[[a]]),decode(r[[b]]),sep=":"),character(1),USE.NAMES=FALSE))
src<-make(c("n : PositiveInteger = [20,50,20.0,5e1]","mu : Real = [0,0.5,1,0.50,-0]","public(n)"))
q<-resolve(src)
check(length(q$assignments)==6L)
check(identical(q$custody$n$source_count,4L)&&q$custody$n$unique_count==2L&&q$custody$n$duplicate_count==2L)
check(q$custody$mu$source_count==5L&&q$custody$mu$unique_count==3L&&q$custody$mu$duplicate_count==2L)
check(identical(pair(q,"n","mu"),sort(c("20:0","20:0.5","20:1","50:0","50:0.5","50:1"))))
check(identical(q$public_requested,list("n")))
check(!q$scientific_ir&&!q$scientific_admission&&!q$authorization_granted&&!q$runnable&&!q$dispatch_authorized)
check(isTRUE(fn("sl_c13a_check")(q,raw(src),profile,"c13a","r1","D")))
reordered<-resolve(make(c("mu : Real = [1,5e-1,0]","public(n)","n : PositiveInteger = [50,20]")))
check(identical(q$assignments,reordered$assignments))
check(identical(q$types,reordered$types))
check(!identical(q$declaration$source_sha256,reordered$declaration$source_sha256))
check(identical(resolve(make("a : Real = 2"))$assignments,resolve(make("a : Real = [2.0]"))$assignments))
z<-resolve(make(c("flag : Boolean = [true,false,true]","n : Natural = [0,1]")))
check(identical(pair(z,"flag","n"),sort(c("TRUE:0","TRUE:1","FALSE:0","FALSE:1"))))
check(z$custody$flag$duplicate_count==1L)
# Exact decimal identity distinguishes close decimals even if binary64
# rounds them to one payload; no tolerance or numeric conversion in identity.
z<-resolve(make("x : Real = [1,1.00000000000000000000001,1.0]"))
check(length(z$assignments)==2L)
check(length(unique(names(z$assignments)))==2L)
for(a in 1:8)for(b in 1:7){
    z<-resolve(make(c(paste0("x : PositiveInteger = [",paste(c(seq_len(a),1L),collapse=","),"]"),
                     paste0("y : Natural = [",paste(c(0:(b-1L),0L),collapse=","),"]"))))
    expect<-sort(as.vector(outer(seq_len(a),0:(b-1L),function(x,y)paste(x,y,sep=":"))))
    check(length(z$assignments)==a*b)
    check(identical(pair(z,"x","y"),expect))
    check(z$custody$x$duplicate_count==1L&&z$custody$y$duplicate_count==1L)
}
z<-resolve(make(c("x : Real = [1,2,3]","y : Real = []")),max_rows=1L)
check(length(z$assignments)==0L&&identical(z$status,"empty_assignment_set")&&!z$runnable)
err(resolve(make(c("x : Real = [1,2]","y : Real = [3,4]")),max_rows=3L),"DESIGN_RESOURCE")
check(length(resolve(make(c("x : Real = [1,2]","y : Real = [3,4]")),max_rows=4L)$assignments)==4L)
err(resolve(make("x : Real = 1"),max_rows=0L),"DESIGN_RESOURCE")
err(resolve(make("x : PositiveInteger = 0")),"DESIGN_MEMBERSHIP")
err(resolve(make("x : Natural = -1")),"DESIGN_MEMBERSHIP")
err(resolve(make("x : Probability = 1.01")),"DESIGN_MEMBERSHIP")
err(resolve(make("x : Boolean = 1")),"DESIGN_MEMBERSHIP")
err(resolve(make(c("x : Real = 1","x : Real = 2"))),"DUPLICATE_FACTOR")
err(resolve(make(c("x : Real = 1","public(y)"))),"DESIGN_PUBLIC")
err(resolve(make(c("x : Real = 1","public(x,x)"))),"DESIGN_PUBLIC")
err(resolve(make(c("x : Real = [1,2]","where x > 1"))),"DESIGN_PROFILE")
err(resolve(make(c("x : Real = [1,2]","y : Real = x"))),"LITERAL_PROFILE")
bad<-q;bad$assignments[[1L]]$n<-fn("sl_b_scalar")("999")
err(fn("sl_c13a_check")(bad,raw(src),profile,"c13a","r1","D"),"DESIGN_REPLAY")
err(fn("sl_c13a_check")(q,raw(src),profile,"c13a","r2","D"),"DESIGN_REPLAY")
# Inline original NormalMean design, compare legacy numeric scenario IDs
# through independently qualified W1 static elaboration (not a new executor).
z0<-sl_read(file.path(root,"c1-1","book-13-source.qmd"));ll<-strsplit(rawToChar(z0),"\n",fixed=TRUE)[[1L]]
fence<-strrep(intToUtf8(96L),3L);i<-which(ll==paste0(fence,"simlang"))[1L];j<-which(seq_along(ll)>i&ll==fence)[1L]
normal<-paste(ll[seq.int(i+1L,j-1L)],collapse="\n")
a<-resolve(normal,"NormalMean","inline")
check(length(a$assignments)==6L)
legacy<-fn("sl_w1b_semantics")(raw(normal),profile,"c13a","r1")
check(identical(sort(names(a$assignments),method="radix"),sort(vapply(legacy$scenarios,function(x)x$id,character(1)),method="radix")))
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.3A SCOPED NATIVE LITERAL DESIGN PASS; %d focused assertions plus inherited C1.2/C1.1; exact typed assignment identity, Cartesian enumeration, duplicate collapse, empty/resource distinctions and source replay; no dependent designs, authorization or execution\n",k))
