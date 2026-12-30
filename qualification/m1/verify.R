args <- commandArgs(TRUE)
stopifnot(length(args) == 3L)
root <- normalizePath(args[[1]])
library(SimLang, lib.loc=args[[2]])
stage <- match.arg(args[[3]], c("A", "B", "C", "D", "E"))
fn <- function(name) get(name, asNamespace("SimLang"))
check <- function(value, label=deparse(substitute(value))) {
    if (!isTRUE(value)) stop(" M1 qualification failed: ", paste(label, collapse=" "), call.=FALSE)
    invisible(TRUE)
}
refuse <- function(expr, code) {
    result <- tryCatch(force(expr), error=identity)
    check(inherits(result, "error") && identical(result$code, code),
        paste("expected", code, "got", result$code, if(inherits(result,"error"))conditionMessage(result)))
}
study <- "NormalLocationAndVariance"
source <- sl_read(file.path(root, "SimLang", "inst", "examples", "m1", paste0(study, ".siml")))
profile <- fn("sl_installed_profile")()
namespace <- "sc2"
revision <- "r1"
seed_before <- if (exists(".Random.seed", .GlobalEnv, inherits=FALSE)) get(".Random.seed", .GlobalEnv) else NULL
rng_before <- RNGkind()
check(digest::digest(source, algo="sha256", serialize=FALSE) ==
    "8a84aa63ec9a1102fdae0d721007283159adda904abab56b46f3d2ef17ce8182")
ir <- sl_m1_compile(source, namespace, revision, study)
check(identical(ir$schema,"SimLang-M1-static-v1"))
check(all(vapply(ir[c("scientific_admission","runnable","dispatch_authorized","authorization_granted")],isFALSE,logical(1))))
check(identical(ir$validation$preflight$status,"blocked"))
check(identical(ir$validation$full_gate$status,"blocked"))
check(length(ir$scenarios)==2L && length(ir$ir$B$M)==2L && length(ir$ir$B$E)==3L)
check(identical(fn("sl_m1_verified_ir_local")(ir,source,profile,namespace,revision,study),ir$ir))
bad <- ir
bad$dispatch_authorized <- TRUE
refuse(fn("sl_m1_verified_ir_local")(bad,source,profile,namespace,revision,study),"IR_READINESS")
refuse(sl_compile(source,namespace,revision,study),"TEMPLATE_BODY_REFERENCE")
for (key in ir$ir$B$M) {
    method <- fn("sl_reg_get")(ir$ir$rho,key,"method")$payload
    check(identical(method$procedure$source_sha256,fn("sl_m1_source_hash")(source)))
    check(identical(method$ports$standard_error$standard_error,method$ports$estimate$port))
}
mutate <- function(raw, pattern, replacement) charToRaw(sub(pattern,replacement,rawToChar(raw),fixed=TRUE))
refuse(sl_m1_compile(mutate(source,"mean(X)","mean(X) + 1"),namespace,revision,study),"M1_PROCEDURE_UNSUPPORTED")
refuse(sl_m1_compile(mutate(source,"uncertainty = none","uncertainty = delta"),namespace,revision,study),"M1_UNCERTAINTY")
check(identical(seed_before, if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL))
check(identical(rng_before,RNGkind()))
cat("M1A PASS: checked adopted bytes, common static IR replay, typed producer and SE association, explicit uncertainty, legacy refusal and negative witnesses.\n")
if (stage=="A") quit(save="no")
context <- fn("sl_m1_context_local")(source,namespace,revision,study,ir)
plan <- context$plan
check(identical(plan$identity$declared_units,8L))
check(identical(length(plan$identity$allocation$records),8L))
check(!plan$dispatch_authorized && !plan$registered_state_realized)
check(all(vapply(plan$identity$allocation$records,function(a)a$request$address$role=="data",logical(1))))
near <- function(a,b) check(length(a)==length(b) && all(abs(a-b)<=5e-12*pmax(1,abs(b))))
reference_uniforms <- function(seed,slot,n) {
    oldkind <- RNGkind()
    oldseed <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
    on.exit({
        do.call(RNGkind,as.list(oldkind))
        if(is.null(oldseed))rm(".Random.seed",envir=.GlobalEnv)else assign(".Random.seed",oldseed,.GlobalEnv)
    })
    RNGkind("L'Ecuyer-CMRG")
    set.seed(seed)
    state <- get(".Random.seed", .GlobalEnv)
    for(i in seq_len(slot)) state <- parallel::nextRNGStream(state)
    assign(".Random.seed",state,.GlobalEnv)
    runif(2L*n)
}
check_observation <- function(a,slot,n) {
    check(identical(a$identity$slot,slot))
    check(identical(a$sample$primitive_steps,2L*n))
    check(identical(a$sample$start$record$slot, slot))
    u <- reference_uniforms(2026L,slot,n)
    check(identical(a$sample$numerators,round(u*4294967088)))
    x <- vapply(a$sample$payload$items,function(i) fn("sl_a4_unhex")(i$bits),numeric(1))
    odd <- seq.int(1L,2L*n,by=2L)
    near(x,2*sqrt(-2*log(u[odd]))*cos(2*pi*u[odd+1L]))
    x
}
if (stage=="B") {
    for (slot in c(0L,4L)) {
        a <- fn("sl_m1_observe_local")(context,slot)
        check_observation(a,slot,if(slot==0L)4L else 8L)
        check(fn("sl_m1_observation_check_local")(context,slot,a,replay=TRUE))
        refuse(fn("sl_m1_observation_check_local")(context,slot+1L,a),"M1_OBSERVATION_CUSTODY")
    }
    refuse(sl_m1_plan(source,namespace,"r2",study,ir),"IR_REPLAY")
    check(identical(seed_before, if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL))
    check(identical(rng_before,RNGkind()))
    cat("M1B PASS: eight exact planned reservations, two independent Normal/CMRG probes, selected replay and custody refusal.\n")
    quit(save="no")
}
