args <- commandArgs(TRUE)
stopifnot(length(args)>=2L)
root <- normalizePath(args[[1L]])
library(SimLang,lib.loc=normalizePath(args[[2L]]))
fn <- function(name) get(name,asNamespace("SimLang"))
need <- function(ok) stopifnot(isTRUE(ok))
refuse <- function(expr,code=NULL) {
    e <- tryCatch(force(expr),error=identity)
    need(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))
}
bytes <- function(text) charToRaw(enc2utf8(text))
file <- file.path(root,"SimLang","inst","examples","m2","BivariateNormalMoments.siml")
src <- sl_read(file)
text <- rawToChar(src)
study <- "BivariateNormalMoments"
namespace <- "m2-qualification"
revision <- "approved-r1"
compile <- function(s=src,r=revision) fn("sl_m2_compile")(s,namespace,r,study)
ir <- compile()
need(identical(ir$schema,"SimLang-M2-static-v1"))
need(all(!unlist(ir[c("runnable","dispatch_authorized","authorization_granted","scientific_admission")])))
sl_check <- fn("sl_c16a_check")
profile <- fn("sl_installed_profile")()
need(sl_check(ir,src,profile,namespace,revision,study,m1=TRUE,m2=TRUE))
forged <- ir
forged$dispatch_authorized <- TRUE
refuse(fn("sl_c16c_boundary")(forged,m1=TRUE,m2=TRUE),"IR_READINESS")
refuse(sl_check(ir,src,profile,namespace,"stale-r2",study,m1=TRUE,m2=TRUE),"IR_REPLAY")
scenario <- ir$scenarios[[1L]]
reg <- ir$ir$rho
need(length(scenario$instances)==2L&&length(scenario$methods)==2L&&length(scenario$evaluations)==2L)
for(m in scenario$methods) {
    target <- fn("sl_d_instance_check")(reg,m$targets$T$identity)
    ids <- target$m2_axes
    port <- m$ports$standard_error$role
    need(identical(port$qualifiers$estimator,m$ports$estimate$role$qualifiers$port))
    need(identical(fn("sl_d_array_shape")(port$carrier),list(length(ids$se_order))))
    need(identical(m$ports$estimate$role$carrier,target$carrier))
    if(target$carrier$domain=="PSD"){
        need(identical(ids$order,as.list(c("11","12","21","22"))))
        need(identical(ids$se_order,as.list(c("11","12","22"))))
        need(identical(ids$aliases,list("21"="12")))
    } else need(identical(ids$order,as.list(c("1","2"))))
}
refuse(compile(bytes(sub("n : ℕ₊ = 4","n : ℕ₊ = 5",text,fixed=TRUE))))
refuse(compile(bytes(sub("uncertainty = none","uncertainty = delta",text,fixed=TRUE))),"M2_UNCERTAINTY")
refuse(compile(bytes(sub("T = targets.location","T = targets.dispersion",text,fixed=TRUE))),"M2_TARGET_LAW")
cat("M2A PASS: verified common target, port and reference normalization, exact coordinate and SE layouts, static refusals\n")
if(length(args)==3L&&args[[3L]]=="A") quit(status=0L)

close <- function(x,y) need(length(x)==length(y)&&all(abs(x-y)<=5e-12*pmax(1,abs(y))))
oracle_out <- system2("python3",shQuote(file.path(root,"qualification","m2","oracle.py")),stdout=TRUE)
need(is.null(attr(oracle_out,"status")))
oracle <- utils::read.delim(text=paste(oracle_out,collapse="\n"),header=FALSE)
ctx <- fn("sl_m1_context_local")(src,namespace,revision,study,m2=TRUE)
p <- fn("sl_m2_plan")(src,namespace,revision,study,ir)
need(identical(ctx$plan,p)&&identical(p$identity$declared_units,4L)&&!p$dispatch_authorized)
forged <- ir
forged$source_custody$source_sha256 <- paste(rep("1",64L),collapse="")
refuse(fn("sl_m2_plan")(src,namespace,revision,study,forged),"IR_REPLAY")
refuse(fn("sl_m2_plan")(bytes(sub("replicates = 4","replicates = 3",text,fixed=TRUE)),
    namespace,revision,study),"M2_ROSTER")
observe <- function(slot) fn("sl_m1_observe_local")(ctx,slot)
observations <- lapply(0:3,observe)
need(identical(lapply(c(3L,0L),observe),observations[c(4L,1L)]))
check_observation <- function(slot,o,replay=FALSE)
    fn("sl_m1_observation_check_local")(ctx,slot,o,replay)
for(slot in 0:3){
    o <- observations[[slot+1L]]
    need(check_observation(slot,o,TRUE))
    expected <- as.double(oracle[slot+1L,])
    sample <- o$sample
    need(identical(sample$primitive_steps,16L)&&identical(sample$payload$shape,list(4L,2L)))
    need(identical(sample$start$state,expected[2:7])&&identical(sample$cursor$state,expected[8:13]))
    need(identical(sample$numerators,expected[14:29]))
    close(fn("sl_w3c2_decode")(sample,list(4L,2L)),expected[30:37])
}
refuse(check_observation(1L,observations[[1L]]),"M1_OBSERVATION_CUSTODY")
bad_axes <- observations[[1L]]
bad_axes$identity$axes$features <- rev(bad_axes$identity$axes$features)
bad_axes$receipt_sha256 <- fn("sl_w1e4_hash")(bad_axes$identity)
refuse(check_observation(0L,bad_axes),"M1_OBSERVATION_CUSTODY")
need(sum(vapply(observations,function(o)o$sample$primitive_steps,integer(1)))==64L)
cat("M2B PASS: four fixed allocations, 64 exact CMRG numerators, exact start/end states and row-major reference draws\n")
if(length(args)==3L&&args[[3L]]=="B") quit(status=0L)

realize <- function(context,slot,o,x=NULL,rounded=TRUE) {
    task <- fn("sl_m1_task_local")(context$plan,slot)
    if(is.null(x)) x <- fn("sl_w3c2_decode")(o$sample,list(4L,2L))
    lapply(context$plan$identity$methods,function(key)
        fn("sl_m1_realize_method_local")(context,task,key,x,o$receipt_sha256,rounded))
}
method_values <- function(method,port) {
    result <- method$outputs[[port]]$record$result
    need(identical(result$status,"Available"))
    fn("sl_c4_values")(result$outcome)
}
numerical <- function(methods,x){
    z <- matrix(x,4,2,byrow=TRUE)
    S <- stats::cov(z)
    appropriate <- list(mean=list(estimate=colMeans(z),se=sqrt(diag(S)/4)),
        covariance=list(estimate=as.vector(t(S)),
            se=sqrt(c(2*S[1,1]^2,S[1,1]*S[2,2]+S[1,2]^2,2*S[2,2]^2)/3)))
    for (m in methods) {
        need(identical(m$executor,"m1-common-w1c-r1"))
        ref <- appropriate[[m$outputs$estimate$record$procedure$witness$estimand]]
        close(method_values(m,"estimate"),ref$estimate)
        close(method_values(m,"standard_error"),ref$se)
    }
}
fixture <- c(1,2,3,0,5,4,7,2)
fixed <- realize(ctx,0L,observations[[1L]],fixture,rounded=FALSE)
numerical(fixed,fixture)
close(method_values(fixed[[1L]],"estimate"),c(4,2))
close(method_values(fixed[[2L]],"estimate"),c(20,4,4,8)/3)
close(method_values(fixed[[1L]],"standard_error"),sqrt(c(5,2)/3))
close(method_values(fixed[[2L]],"standard_error"),sqrt(c(800,176,128)/27))
for(slot in 0:3){
    o <- observations[[slot+1L]]
    methods <- realize(ctx,slot,o)
    need(all(vapply(methods,function(m)identical(m$observation_sha256,o$receipt_sha256),logical(1))))
    numerical(methods,fn("sl_w3c2_decode")(o$sample,list(4L,2L)))
}
cat("M2C PASS: shared W1C source-expression loop, deterministic rational fixture and independent statistics of four generated matrices\n")
if(length(args)==3L&&args[[3L]]=="C") quit(status=0L)
