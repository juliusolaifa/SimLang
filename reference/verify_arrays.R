args <- commandArgs(TRUE)
stopifnot(length(args)==2L)
root <- normalizePath(args[1])
library(SimLang,lib.loc=normalizePath(args[2]))
fn <- function(x)get(x,asNamespace("SimLang"))
p <- fn("sl_installed_profile")()
read <- function(n)read.delim(file.path(root,n),colClasses="character",check.names=FALSE,quote="",comment.char="",na.strings=NULL,fileEncoding="UTF-8")
reg <- read("array-register.tsv"); ctl <- read("array-controls.tsv")
k <- 0L
check <- function(ok,label){if(!isTRUE(ok))stop(sprintf("Array reference assertion %d: %s",k+1L,label),call.=FALSE);k<<-k+1L}
keys <- function(x)vapply(x,function(y)paste(y$signature$form,y$signature$id,sep=":"),character(1),USE.NAMES=FALSE)
extra <- setdiff(keys(fn("sl_c4_catalog")()),keys(fn("sl_b4_catalog")()))
check(nrow(reg)==13L&&!anyDuplicated(reg$id)&&setequal(extra,paste(reg$form,reg$operation,sep=":")),"complete additional array catalog")
t <- fn("sl_c_type")("Real",lapply(c(2L,2L,2L),fn("sl_c_dim")))
env <- list(A3=fn("sl_c4_binding")(t,authorized=TRUE))
store <- list(A3=fn("sl_c4_realize")(t,as.list(as.double(1:8)),"native","A3",c(2L,2L,2L)))
check(store$A3$status=="Available","tensor fixture available")
ints <- function(x)if(!nzchar(x))integer()else as.integer(strsplit(x,",",fixed=TRUE)[[1]])
nums <- function(x)if(!nzchar(x))numeric()else as.numeric(strsplit(x,",",fixed=TRUE)[[1]])
seed <- function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before <- seed(); kind <- RNGkind()
verify <- function(id,expr,status,shape,values,binding=""){
    z <- fn("sl_c4_evaluate")(enc2utf8(expr),p,if(binding=="tensor")env else list(),if(binding=="tensor")store else list())
    check(identical(z$status,status),paste(id,"status",z$status,"expected",status))
    check(identical(z$scientific_admission,"not_established")&&identical(z$dispatch_authorized,FALSE),paste(id,"no admission or dispatch"))
    if(status=="Available"){
        q<-z$outcome$payload
        d<-as.integer(unlist(q$shape,use.names=FALSE))
        check(identical(d,ints(shape)),paste(id,"shape",paste(d,collapse=",")))
        check(identical(q$order,if(length(d))"row-major"else"scalar"),paste(id,"order"))
        a<-vapply(q$items,function(x)fn("sl_a4_unhex")(x$bits),numeric(1),USE.NAMES=FALSE)
        b<-nums(values)
        check(length(a)==length(b)&&all(is.finite(a))&&all(abs(a-b)<=2e-15*pmax(1,abs(b))),paste(id,"numeric reference",paste(a,collapse=",")))
    }
    cat("ARRAY REFERENCE CASE:",id,status,"\n")
}
for(i in seq_len(nrow(reg)))verify(reg$id[i],reg$expression[i],"Available",reg$shape[i],reg$values[i])
for(i in seq_len(nrow(ctl)))verify(ctl$id[i],ctl$expression[i],ctl$status[i],ctl$shape[i],ctl$values[i],ctl$binding[i])
check(identical(before,seed())&&identical(kind,RNGkind()),"ambient RNG unchanged")
cat(sprintf("STL-R3 SCOPED NATIVE ARRAY REFERENCE PASS; %d assertions; %d additional forms; %d controls; no general tensor or scientific dispatch qualification\n",k,nrow(reg),nrow(ctl)))
