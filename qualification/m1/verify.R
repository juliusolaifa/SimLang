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
