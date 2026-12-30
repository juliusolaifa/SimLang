args <- commandArgs(TRUE)
stopifnot(length(args)>=2L)
root <- normalizePath(args[[1L]])
library(SimLang,lib.loc=normalizePath(args[[2L]]))
fn <- function(name) get(name,asNamespace("SimLang"))
need <- function(ok) {
    if(!isTRUE(ok))stop("M2 assertion failed: ",paste(deparse(substitute(ok)),collapse=" "),call.=FALSE)
    invisible(TRUE)
}
refuse <- function(expr,code=NULL) {
    e <- tryCatch(force(expr),error=identity)
    if(!inherits(e,"error"))stop("expected refusal: ",paste(deparse(substitute(expr)),collapse=" "),call.=FALSE)
    if(!is.null(code)&&!identical(e$code,code))
        stop("expected ",code,", got ",e$code,": ",conditionMessage(e),call.=FALSE)
}
rng_seed <- function() if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))
    get(".Random.seed",.GlobalEnv,inherits=FALSE) else NULL
rng_before <- RNGkind()
seed_before <- rng_seed()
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

psd_text <- system2("python3",c(shQuote(file.path(root,"qualification","m2","oracle.py")),"psd"),stdout=TRUE)
need(is.null(attr(psd_text,"status")))
psd_cases <- utils::read.delim(text=paste(psd_text,collapse="\n"),header=FALSE,colClasses="character")
unhex <- fn("sl_a4_unhex")
psd <- fn("sl_m2_psd2_local")
for(k in seq_len(nrow(psd_cases))){
    row <- psd_cases[k,]
    values <- vapply(row[2:5],unhex,numeric(1),USE.NAMES=FALSE)
    got <- psd(values,c(2L,2L))
    if(!identical(got,row[[6L]]))stop(row[[1L]],": expected ",row[[6L]],", got ",got)
}
need(identical(psd(c(1,0,0,1),c(1L,4L)),"invalid"))
need(identical(psd(c(1,0),c(2L,2L)),"invalid"))
tiny <- .Machine$double.xmin * .Machine$double.eps
need(tiny*tiny-(tiny*2)^2==0&&psd(c(tiny,tiny*2,tiny*2,tiny),c(2L,2L))=="violated")
need(is.nan(.Machine$double.xmax^2-(.Machine$double.xmax/2)^2))
need(psd(c(.Machine$double.xmax,.Machine$double.xmax/2,.Machine$double.xmax/2,.Machine$double.xmax),c(2L,2L))=="satisfied")

unit <- fn("sl_m1_unit_local")(ctx,0L)
need(fn("sl_m1_unit_check_local")(ctx,0L,unit))
methods <- unit$record$methods
need(all(vapply(methods,function(m)all(vapply(m$admission,function(port)port$status=="Admitted",logical(1))),logical(1))))
task <- fn("sl_m1_task_local")(p,0L)
cov <- methods[[2L]]
outputs <- cov$outputs
replace_payload <- function(receipt,values){
    for(i in seq_along(values))
        receipt$record$result$outcome$payload$items[[i]]$bits <- fn("sl_a4_hex")(values[[i]])
    receipt$sha256 <- fn("sl_w1e4_hash")(receipt$record)
    receipt
}
outputs$estimate <- replace_payload(outputs$estimate,c(1,2,2,1))
admit <- function(m,outputs,rounded=TRUE) fn("sl_m1_admit_method_local")(ctx,task,m$invocation,outputs,
    unit$record$observation$receipt_sha256,rounded)
rejected <- admit(cov,outputs)
need(identical(rejected$estimate$reason,"PSD_MEMBERSHIP_VIOLATION"))
need(identical(rejected$estimate$represented_status,"Available"))
need(identical(rejected$standard_error$reason,"ESTIMATOR_ASSOCIATION_UNAVAILABLE"))
need(identical(methods[[1L]]$admission$estimate$status,"Admitted"))
outputs <- cov$outputs
outputs$standard_error <- replace_payload(outputs$standard_error,c(0,1,1))
partial <- admit(cov,outputs)
need(identical(partial$estimate$status,"Admitted")&&identical(partial$standard_error$reason,"UNRESOLVED_ZERO_SE"))
cat("M2D PASS:",nrow(psd_cases),"Python exact rational PSD references, refusal shapes, and independent per-port dispositions\n")
if(length(args)==3L&&args[[3L]]=="D") quit(status=0L)

evidence <- Sys.getenv("M2_EVIDENCE_DIR",unset="")
if(!nzchar(evidence))evidence <- tempfile("m2-evidence-")
dir.create(evidence,recursive=TRUE,showWarnings=FALSE)
ledger <- file.path(evidence,"original-ledger")
execute <- function(action,slots=NULL,retry=FALSE,reason=NULL)
    sl_m2_execute(src,namespace,revision,study,ledger,action,slots,retry,reason)
report <- function() sl_m2_report(src,namespace,revision,study,ledger)
cells <- function(x) x$rows[[1L]]$cells
invisible(execute("start"))
empty <- report()
need(all(vapply(cells(empty),function(c)c$status=="Withheld"&&c$pending==4L,logical(1))))
invisible(execute("run",2L))
partial_report <- report()
need(all(vapply(cells(partial_report),function(c)
    c$status=="Withheld"&&is.null(c$denominator)&&c$declared==4L&&c$evaluable==1L,logical(1))))
checkpoint <- file.path(evidence,"checkpoint")
dir.create(checkpoint)
checkpoint_anchor <- sl_m2_export(src,namespace,revision,study,ledger,checkpoint)
need(identical(sl_m2_inspect_export(src,namespace,revision,study,checkpoint,checkpoint_anchor),partial_report))
invisible(execute("run",c(0L,3L,1L)))
snapshot <- report()
state <- execute("restore")
need(sum(state$attempts)==4L&&all(state$status=="Recorded"))
means <- covariances <- list()
for(i in seq_along(state$terminal)){
    unit_result <- state$terminal[[i]]$record
    x <- matrix(fn("sl_w3c2_decode")(unit_result$observation$sample,list(4L,2L)),4,2,byrow=TRUE)
    sp <- stats::cov(x)-diag(2L)
    means[[i]] <- colMeans(x)
    covariances[[i]] <- c(sp[1,1],sp[1,2],sp[2,2])
    for(j in 1:2){
        cell <- cells(snapshot)[[j]]
        contribution <- cell$contributions[[i]]
        need(identical(contribution$error$role,"Error")&&
             identical(contribution$error$signed$outcome$type$domain,"Real")&&
             identical(contribution$error$reference_sha256,cell$reference$sha256))
        close(contribution$value,if(j==1L)means[[i]]else covariances[[i]])
        close(fn("sl_c4_values")(contribution$error$signed$outcome),
              if(j==1L)means[[i]]else as.vector(t(sp)))
    }
}
for(c in cells(snapshot)){
    need(c$status=="Available"&&c$declared==4L&&c$denominator==4L&&c$evaluable==4L&&c$pending==0L)
    need(c$uncertainty=="NotRequested"&&c$reference$record$admission=="Admitted")
}
close(cells(snapshot)[[1L]]$value,colMeans(do.call(rbind,means)))
close(cells(snapshot)[[2L]]$value,colMeans(do.call(rbind,covariances)))
need(identical(sl_m2_inspect_export(src,namespace,revision,study,checkpoint,checkpoint_anchor),partial_report))
cat("M2E PASS: signed ordinary Real error carriers, exact scoped references, covariance aliases and complete first moments\n")
if(length(args)==3L&&args[[3L]]=="E") quit(status=0L)

source(file.path(root,"qualification","m2","integration-controls.R"),local=TRUE)
