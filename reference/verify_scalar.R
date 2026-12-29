args <- commandArgs(TRUE)
stopifnot(length(args)==2L)
root <- normalizePath(args[1])
library(SimLang, lib.loc=normalizePath(args[2]))
fn <- function(x) get(x, asNamespace("SimLang"))
p <- fn("sl_installed_profile")()
evaluate <- fn("sl_b4_evaluate")
decode <- fn("sl_a4_unhex")
reg <- read.delim(file.path(root,"scalar-register.tsv"), colClasses="character", check.names=FALSE, quote="", comment.char="", na.strings=NULL, fileEncoding="UTF-8")
ctl <- read.delim(file.path(root,"scalar-controls.tsv"), colClasses="character", check.names=FALSE, quote="", comment.char="", na.strings=NULL, fileEncoding="UTF-8")
k <- 0L
check <- function(ok, label) {
    if (!isTRUE(ok)) stop(sprintf("Scalar reference assertion %d: %s", k+1L,label),call.=FALSE)
    k <<- k+1L
}
cat("SCALAR REFERENCE CATALOG AND NATIVE EXPRESSIONS\n")
cat0 <- fn("sl_b4_catalog")()
keys <- vapply(cat0,function(x) paste(x$signature$form,x$signature$id,sep=":"),character(1),USE.NAMES=FALSE)
check(nrow(reg)==20L && !anyDuplicated(reg$id) && setequal(keys,paste(reg$form,reg$operation,sep=":")),"exact scalar backend catalog coverage")
rng <- RNGkind()
seed <- function() if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) get(".Random.seed",.GlobalEnv) else NULL
before <- seed()
verify <- function(expr,status,kind,value,label,evidence="") {
    z <- evaluate(enc2utf8(expr),p)
    check(identical(z$status,status),paste(label,"status",z$status,"expected",status))
    check(identical(z$scientific_admission,"not_established") && identical(z$dispatch_authorized,FALSE),paste(label,"no admission or dispatch"))
    if(status=="Available"){
        x <- z$outcome$payload$items[[1L]]
        if(kind=="boolean"){
            check(identical(x$kind,"boolean")&&identical(x$value,value=="true"),paste(label,"Boolean reference"))
        }else{
            check(identical(x$kind,"binary64"),paste(label,"finite numeric carrier"))
            expected <- as.numeric(value)
            actual <- decode(x$bits)
            check(is.finite(actual)&&abs(actual-expected)<=2e-15*max(1,abs(expected)),paste(label,"numeric reference"))
        }
    }
    if(evidence=="short_circuit"){
        events <- vapply(z$trace,function(t)t$event,character(1))
        check("short_circuit" %in% events && !("invoke" %in% events),paste(label,"right branch not invoked"))
    }else if(nzchar(evidence)) check(identical(z$evidence,evidence),paste(label,"evidence status"))
    cat("SCALAR REFERENCE CASE:",label,status,"\n")
}
for(i in seq_len(nrow(reg))) verify(reg$expression[i],"Available",reg$expected_kind[i],reg$expected_value[i],reg$id[i])
for(i in seq_len(nrow(ctl))) verify(ctl$expression[i],ctl$status[i],ctl$kind[i],ctl$value[i],ctl$id[i],ctl$evidence_or_event[i])
check(identical(rng,RNGkind())&&identical(before,seed()),"no ambient RNG change")
cat(sprintf("STL-R2 SCOPED NATIVE SCALAR REFERENCE PASS; %d assertions; %d operation forms; %d control cases; no scientific admission or study execution\n",k,nrow(reg),nrow(ctl)))
