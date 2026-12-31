library(SimLang,lib.loc=normalizePath(commandArgs(TRUE)[[2L]]))
for (name in c("sl_rc2_unit_local","sl_rc2_sample_local","sl_5b_step","sl_regression_host_local"))
    suppressMessages(trace(name,where=asNamespace("SimLang"),print=FALSE,
        tracer=quote(stop("historical scope excludes scientific dispatch and new adapter work"))))
