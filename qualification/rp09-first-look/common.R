reading <- function(n, where=out) readRDS(file.path(where,n))
write_table <- function(x,n,where=out) write.table(x,file.path(where,n),sep="\t",quote=FALSE,row.names=FALSE,na="")
put <- function(x,n,where=out) {
    path <- file.path(where,n)
    tmp <- tempfile(".rp09-evidence-",tmpdir=dirname(path))
    on.exit(unlink(tmp))
    saveRDS(x,tmp,version=3)
    stopifnot(file.rename(tmp,path))
}
f <- function(n) get(n,asNamespace("SimLang"),inherits=FALSE)
sha <- function(path) digest::digest(file=path,algo="sha256",serialize=FALSE)
hash <- function(x) digest::digest(serialize(x,NULL,version=3),algo="sha256",serialize=FALSE)
checks <- 0L
need <- function(test,label){
    if(!isTRUE(test)) stop(sprintf("Assertion %d: %s",checks+1L,label),call.=FALSE)
    checks <<- checks+1L
    invisible(TRUE)
}
eq <- function(x,y,label) need(identical(x,y),label)
near <- function(x,y,label) need(is.numeric(x)&&length(x)==length(y)&&
    all(is.finite(c(x,y)))&&all(abs(x-y)<=5e-12*pmax(1,abs(y))),label)
num <- function(bits){
    stopifnot(is.character(bits),length(bits)==1L,!is.na(bits),grepl("^[0-9a-f]{16}$",bits))
    at <- seq.int(1L,15L,2L)
    readBin(as.raw(strtoi(substring(bits,at,at+1L),16L)),"double",n=1L,size=8L,endian="big")
}
scalar <- function(result) num(result[["outcome"]][["payload"]][["items"]][[1L]][["bits"]])
hex <- function(x) paste(sprintf("%02x",as.integer(writeBin(as.double(x),raw(),size=8L,endian="big"))),collapse="")
words <- function(x) paste(sprintf("%.0f",x),collapse=",")
grid <- function(N,K){
    j <- as.double(0:10000); m <- as.double(N)/1000; d <- 10*as.double(K)-m*j
    good <- j[1000*(d*d-60*abs(d))<=18*m*j*(10000-j)]
    lower <- as.integer(max(0,min(good)-1)); upper <- as.integer(min(10000,max(good)+1))
    list(N=N,K=K,lower=lower,upper=upper,width=upper-lower)
}
frozen <- file.path(root,"qualification","wave4",paste0("PrecisionStudy.",c("study","execute","report"),".siml"))
source_hashes <- unname(vapply(frozen,sha,character(1L)))
api <- c(setNames(lapply(frozen,sl_read),c("source","execute_source","report_source")),
         list(namespace="wave4",revision="r1",capability="sequential_precision",
              store="results/09-precision",snapshot_label="snapshot-001"))
invoke <- function(fun,...) do.call(fun,c(api,list(...)))
source_contract <- function(){
    eq(as.character(packageVersion("SimLang")),"0.0.0.9214","exact package version")
    eq(sha(f("sl_installed_manifest")()),"78d8190c4015164b357052a5e2cff0700b9baa082b3a4d2271d0855f38d20883","installed source manifest")
    eq(source_hashes,c("c1d1bb407ce3862eeeb0dc582c1b6fd3e3bf1d5bd6ea307d03165ed0a6198901",
        "cbb5ad9fdaa48e8492fa1c16fcc938a8cf8add972944c88731271b4a64c78203",
        "ed344f09dd391545fb5668a1029192bfb31512e903681528899c7b6e9a644f38"),"frozen native source requests")
    ctx <- invoke(sl_bind_requests)
    eq(ctx[["status"]],"RequestsBound","registered native requests")
    eq(ctx[["request"]][["columns"]],c("C","U"),"registered evaluation columns")
    eq(ctx[["request"]][["summary"]],"precision","registered adaptive summary")
    p <- ctx[["validation"]][["contract"]]; h <- p[["identity"]]
    eq(h[["declared_units"]],600000L,"original unreduced six-scenario plan")
    eq(h[["declared_minimum"]],6000L,"original minimum");
    eq(h[["declared_streams"]],600000L,"original allocation capacity")
    eq(h[["config"]][["seed"]],2026L,"original master seed")
    eq(h[["namespace"]],"wave4","original namespace")
    eq(h[["roster_per_scenario"]],100000L,"original cap per scenario")
    eq(h[["replication"]][["monitor_every"]],1000L,"original look spacing")
    eq(h[["replication"]][["scope"]],"per_scenario","per-scenario scope")
    eq(h[["replication"]][["looks"]],as.list(seq.int(1000L,100000L,1000L)),"original monitoring schedule")
    eq(h[["replication"]][["width_goal_ticks"]],100L,"original goal width")
    eq(h[["replication"]][["grid_denominator"]],10000L,"original grid")
    need(!isTRUE(p[["dispatch_authorized"]]),"static binding grants no dispatch")
    p
}
argv <- commandArgs(TRUE)
