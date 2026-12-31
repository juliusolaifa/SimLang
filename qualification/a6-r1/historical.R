args<-commandArgs(TRUE)
stopifnot(length(args)==2L)
root<-normalizePath(args[[1L]])
lib<-normalizePath(args[[2L]])
library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang")
for(n in c("sl_5b_step","sl_5e_run","sl_rc2_unit_local","sl_m1_unit_local","sl_w4d3_unit_local")){
    if(exists(n,ns,inherits=FALSE))suppressMessages(trace(n,
        tracer=substitute(stop(paste("forbidden regression dispatch",name),call.=FALSE),list(name=n)),
        where=ns,print=FALSE))
}
q<-file.path(root,"qualification")
legacy<-new.env()
legacy$commandArgs<-function(...)c(q,lib)
run_slice<-function(file,lines,environment){
    source<-readLines(file.path(q,file),warn=FALSE)
    eval(parse(text=source[lines]),environment)
}
run_slice("c6-6-verify_native.R",1:21,legacy)
stopifnot(legacy$k==4L)
cat("C6.6 HISTORICAL SOURCE-PAIR REQUEST SLICE PASS.",legacy$k,"assertions.\n")

# Retain the exact original profile selection, start, and typed-record
# parity assertions. Check export/verify at each empty starting boundary.
legacy<-new.env()
legacy$commandArgs<-function(...)c(q,lib,"non-rp09")
source<-readLines(file.path(q,"c6-7-verify_native.R"),warn=FALSE)
stopifnot(grepl('act("run",0L)',source[[42L]],fixed=TRUE))
extra<-c(
    ' anchor<-export("publish")',
    ' check(identical(anchor$snapshot_id,r0$identity$snapshot_id))',
    ' check(identical(readRDS(f)$report,r0)&&isTRUE(export("verify",anchor=anchor)$verified))',
    ' if(cap=="nested_bootstrap"){',
    '  seals<-tempfile();dir.create(seals)',
    '  s<-sl_snapshot(src,ex,rp,w,"r1",cap,store,label,seals,"seal",live)',
    '  file<-tempfile();a<-export("publish",file=file,path=NULL,seals=seals,sa=s)',
    '  check(isTRUE(export("verify",file=file,anchor=a,path=NULL,seals=seals,sa=s)$verified))',
    '  unlink(c(seals,file),recursive=TRUE)',
    ' }',
    ' unlink(c(f,live),recursive=TRUE)',
    '}',
    'check(identical(before,seed())&&identical(kind,RNGkind()))')
eval(parse(text=c(source[1:41],extra)),legacy)
cat("C6.7 HISTORICAL REPORT AND EMPTY EXPORT SLICE PASS.",legacy$k,"assertions across four non-RP09 profiles.\n")
