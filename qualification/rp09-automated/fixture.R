# Only supplied coverage counts enter the adopted native decision routine.
a <- commandArgs(TRUE)
stopifnot(length(a)==4L)
library(SimLang, lib.loc=a[[1L]])
n <- as.integer(a[[2L]])
k <- as.integer(a[[3L]])
ns <- asNamespace("SimLang")
block <- function(...) stop("Fixture attempted scientific execution.",call.=FALSE)
for (name in c("sl_w4d2_core_local","sl_fixed_normal_sample_local","sl_5b_step",
               "sl_w2f2_method_local","sl_regression_host_local","sl_c5_event_append_local"))
    suppressMessages(trace(name,tracer=block,where=ns,print=FALSE))
seed <- get0(".Random.seed",.GlobalEnv,inherits=FALSE)
decide <- get("sl_w4c3_decision_local",ns,inherits=FALSE)
d <- decide(n,k)
s <- d[["set"]]
row <- data.frame(N=n,K=k,lower=s[["lower_tick"]],upper=s[["upper_tick"]],
    disposition=d[["status"]],next_look=if(is.null(d[["next_look"]]))NA_integer_ else d[["next_look"]])
write.table(row,a[[4L]],sep="\t",row.names=FALSE,quote=FALSE,na="")
stopifnot(identical(get0(".Random.seed",.GlobalEnv,inherits=FALSE),seed))
print(row)
