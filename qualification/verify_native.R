args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.1 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
u<-function(...)intToUtf8(as.integer(c(...)))
lex<-function(s)fn("sl_lex")(if(is.raw(s))s else raw(s),profile)
parse<-function(s,mode="expression")sl_parse_source(if(is.raw(s))s else raw(s),mode)
tree<-function(s)parse(s)$tree
strip<-function(x){if(!is.list(x))return(x);if(!is.null(names(x)))x<-x[names(x)!="span"];lapply(x,strip)}
sig<-function(x){
 if(x$tag=="group")return(sig(x$expression))
 if(x$tag=="binary")return(paste0("(",x$operator," ",sig(x$left)," ",sig(x$right),")"))
 if(x$tag=="unary")return(paste0("(",x$operator," ",sig(x$operand),")"))
 if(x$tag=="superscript_power")return(paste0("(^ ",sig(x$base)," ",x$exponent,")"))
 if(x$tag=="call")return(paste0("call:",sig(x$callee),"(",paste(vapply(x$arguments,function(a)if(is.null(a$name))sig(a$expression)else paste0(a$name,"=",sig(a$expression)),character(1)),collapse=","),")"))
 if(x$tag=="index")return(paste0("index:",sig(x$object),"[",paste(vapply(x$selectors,sig,character(1)),collapse=","),"]"))
 if(x$tag=="field")return(paste0(sig(x$object),".",x$name))
 if(x$tag=="all")return(":")
 if(x$tag=="qualified")return(paste0(x$namespace,"::",x$name))
 if(x$tag %in% c("name","math_callable"))return(x$name)
 if(x$tag %in% c("number","domain","infinity","string"))return(x$value)
 stop("unexpected AST in independent fixture: ",x$tag)
}
bad<-function(s,code,mode="expression",lexer=FALSE){
 z<-tryCatch(if(lexer)lex(s)else parse(s,mode),error=function(e)e)
 check(inherits(z,if(lexer)"simlang_lex_error"else "simlang_parse_error")&&identical(z$code,code))
 check(is.numeric(z$byte_start)&&is.numeric(z$byte_end)&&z$byte_start<=z$byte_end&&z$line>=1&&z$column>=1)
}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
check(identical(profile$ucd,"15.1.0"))
# Byte-exact source provenance: Git blob identity calculated independently by installed digest.
p<-file.path(root,"c1-1","book-13-source.qmd")
z<-sl_read(p)
blob<-digest::digest(c(charToRaw(paste0("blob ",length(z))),as.raw(0L),z),algo="sha1",serialize=FALSE)
check(identical(blob,"e12acacc932fb6ad929c43a2f013f3dea40718fb"))
lines<-strsplit(rawToChar(z),"\n",fixed=TRUE)[[1L]]
beg<-which(lines=="```simlang")
blocks<-lapply(beg,function(i){j<-which(seq_along(lines)>i&lines=="```")[1L];stopifnot(!is.na(j));paste0(paste(lines[seq.int(i+1L,j-1L)],collapse="\n"),"\n")})
index<-read.delim(file.path(root,"c1-1","corpus-index.tsv"),stringsAsFactors=FALSE,quote="",check.names=FALSE)
check(length(blocks)==39L&&nrow(index)==39L)
allnodes<-list()
for(i in seq_along(blocks)){
 s<-blocks[[i]];a<-parse(s,"module");ds<-a$tree$declarations
 actual<-paste(vapply(ds,function(d)paste(sub("_declaration$","",d$tag),d$name,sep=":"),character(1)),collapse=";")
 check(identical(actual,index$declarations[i]))
 check(identical(a,fn("sl_parse")(raw(s),profile,"module")))
 check(identical(strip(a),strip(parse(gsub("\n","\r\n",s,fixed=TRUE),"module"))))
 check(a$tree$span$byte_start==0L&&a$tree$span$byte_end<=length(raw(s)))
 allnodes<-c(allnodes,ds)
}
check(length(allnodes)==40L)
combined<-parse(paste(blocks,collapse="\n"),"module")
check(identical(strip(combined$tree$declarations),strip(allnodes)))
cat("C1.1 CORPUS: 39 exact Book II blocks, 40 declarations, CRLF AST parity and public/internal parse parity\n");flush.console()
# Independent byte-span reference: BOM, decomposed identifier, CRLF and Greek name.
s<-paste0(u(65279),"cafe",u(769),"\r\n",u(946)," + 2")
t<-lex(s)
check(identical(t$kind,c("NAME","NEWLINE","NAME","OP","NUMBER","EOF")))
check(identical(t$value,c(paste0("caf",u(233)),"\n",u(946),"+","2","")))
check(identical(t$byte_start,c(3L,9L,11L,14L,16L,17L)))
check(identical(t$byte_end,c(9L,11L,13L,15L,17L,17L)))
check(identical(t$line,c(1L,1L,2L,2L,2L,2L)))
check(identical(t$column,c(1L,6L,1L,3L,5L,6L)))
for(i in seq_len(nrow(t)-1L))check(identical(raw(t$raw[i]),raw(s)[seq.int(t$byte_start[i]+1L,t$byte_end[i])]))
check(identical(strip(tree(paste0("cafe",u(769)))),strip(tree(paste0("caf",u(233))))))
check(!identical(tree(paste0('"cafe',u(769),'"'))$value,tree(paste0('"caf',u(233),'"'))$value))
check(identical(tree(paste0(u(946,8321)))$name,u(946,8321)))
check(identical(tree(paste0(u(8477),"value"))$tag,"name"))
check(identical(tree(u(8477,8330))$value,"PositiveReal"))
check(identical(tree("PositiveReal")$value,"PositiveReal"))
for(v in c("operation","input","target","metric","public","observe","until","parameter","model"))
 check(identical(tree(v)$name,v))
# Direct syntax fixtures, expectations explicitly encoded rather than derived from parser.
cases<-list(
 c("-x^2","(- (^ x 2))"),c("x^-2","(^ x (- 2))"),c("2^3^2","(^ 2 (^ 3 2))"),
 c("a+b*c@d","(+ a (@ (* b c) d))"),c("a-b-c","(- (- a b) c)"),
 c("not x == y","(not (== x y))"),c("a or b and c","(or a (and b c))"),
 c("x not in A","(not in x A)"),c(paste0("A",u(8746),"B",u(8745),"C"),"(union_infix A (intersect_infix B C))"),
 c(paste0("-x",u(178)),"(- (^ x 2))"),c(paste0("x",u(8315,178)),"(^ x -2)"),
 c(paste0("(x",u(178),")^3"),"(^ (^ x 2) 3)"),c(paste0("x^(2",u(178),")"),"(^ x (^ 2 2))"),
 c("f(1,n=2)","call:f(1,n=2)"),c("stats::lm(x)","call:stats::lm(x)"),
 c("X[:,2]","index:X[:,2]"),c("A.B[1]","index:A.B[1]"),c("f(\n1,\n2\n)","call:f(1,2)"),
 c(paste0(u(8721),"(x,over=i,domain=I)"),"call:sum(x,over=i,domain=I)"),
 c(paste0(u(120124),"(x)"),"call:expectation(x)"),c(paste0(u(8473),"(x)"),"call:probability(x)"))
for(v in cases)check(identical(sig(tree(v[1L])),v[2L]))
pairs<-list(c("x <= y",paste0("x ",u(8804)," y")),c("x != y",paste0("x ",u(8800)," y")),
 c("x * y",paste0("x ",u(215)," y")),c("x / y",paste0("x ",u(247)," y")),
 c("x - y",paste0("x ",u(8722)," y")),c("x and y",paste0("x ",u(8743)," y")),
 c("x not in A",paste0("x ",u(8713)," A")),c("1e-2",paste0("1e",u(8722),"2")))
for(v in pairs)check(identical(strip(tree(v[1L])),strip(tree(v[2L]))))
check(identical(strip(tree("f(1,2)")),strip(tree(" f( 1, # comment\n 2 ) "))))
check(identical(parse("design D {\n x =\n 1\n}","module")$tree$declarations[[1L]]$body[[1L]]$expression$value,"1"))
check(identical(parse("generate G {\n input n : Natural\n X ~ Normal(0,1) : n\n observe(X)\n}","module")$tree$declarations[[1L]]$body[[1L]]$tag,"input_slot"))
check(identical(parse("method M {\n target T : Real\n output a : Estimate(T) = 1\n}","module")$tree$declarations[[1L]]$body[[1L]]$tag,"target_slot"))
# Negative controls from explicit lexical and syntax restrictions.
for(b in list(c(192,175),c(237,160,128),c(244,144,128,128),c(226,130),c(128)))
 bad(as.raw(b),"INVALID_UTF8",lexer=TRUE)
for(cp in c(0x202E,0x200D,0x034F,0xFE0F,0x180F,0xFEFF)){
 for(s in c(paste0("#",u(cp)),paste0('"',u(cp),'"')))bad(s,"FORBIDDEN_CODEPOINT",lexer=TRUE)
}
for(s in c("2x","1e+","1.","2.3.4"))bad(s,"NUMERIC_BOUNDARY",lexer=TRUE)
bad(".5","LEADING_DECIMAL_POINT",lexer=TRUE)
for(s in c("x<-1","x**2","x&&y","x||y","x%*%y"))bad(s,"UNSUPPORTED_OPERATOR",lexer=TRUE)
bad(paste0("x",u(8315)),"SUPERSCRIPT_SIGN",lexer=TRUE)
bad(paste0("x",u(178),"y"),"SUPERSCRIPT_BOUNDARY",lexer=TRUE)
bad(paste0("x ",u(178)),"DETACHED_SUPERSCRIPT")
bad(paste0("x",u(178),"^3"),"MIXED_POWER")
bad(paste0("x^2",u(178)),"MIXED_POWER")
bad("0 < p < 1","TRAILING_TOKEN")
bad("f(x=1,x=2)","DUPLICATE_ARGUMENT")
bad("f(x=1,2)","ARGUMENT_ORDER")
bad("f(1)(2)","INDIRECT_CALL")
bad(u(8473),"MATH_CALL_REQUIRED")
bad("study X {}","STUDY_COMPONENTS","module")
bad('"study" X {}',"EXPECTED_DECLARATION","module")
bad("design D { x = 1 y = 2 }","EXPECTED_TOKEN","module")
bad("design D { Real = 1 }","EXPECTED_TOKEN","module")
bad("design D { x = 1 +\n2 }","EXPECTED_EXPRESSION","module")
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C1.1 SCOPED NATIVE GRAMMAR RECONCILIATION PASS; %d assertions; 39 exact source blocks, 40 declarations; selected lexical, AST, metamorphic and negative controls; no scientific elaboration, execution or universal Unicode qualification\n",k))
