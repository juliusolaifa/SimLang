# Observe the package's trusted dispatch boundary. Leave all functions in
# the registered stats implementation untouched.
stats_implementations <- function() {
    names <- c("lm","lm.fit","summary.lm","glm","glm.fit","poisson","make.link")
    c(mget(names,asNamespace("stats"),inherits=FALSE),
        mget(c("qr.default","qr.R","chol2inv"),baseenv(),inherits=FALSE))
}

trusted_profiles <- function()c(f("sl_regression_registry_local")(),f("sl_regression_registry_local")(TRUE))

record_host_entry <- function(entry,formula,data) {
    check(isTRUE(meter$dispatch)&&!isTRUE(meter$replaying)&&is.null(meter$host)&&
        !is.null(meter$observation),"active attempt with independently verified observations")
    check(identical(stats_implementations(),pristine$stats)&&
        identical(entry,h$trusted_adapters[[entry$key]])&&identical(entry,trusted_profiles()[[entry$key]]))
    slot <- meter$active_slot
    a <- meter$observation
    check(identical(names(data),c("x","y"))&&identical(data$x,a$x)&&identical(data$y,a$y))
    check(exists_finite(a$scenario,a$y,!identical(entry$key,"poisson_intercept_inference")))
    check(identical(deparse1(formula),entry$formula)&&identical(environment(formula),baseenv()))
    binding <- paste(slot,entry$key,sep="/")
    check(is.null(meter$host_calls[[binding]]),"exactly one native fitting entry per registered fit")
    bump("native_fits")
    meter$host <- binding
    meter$host_calls[[binding]] <- data.frame(slot=slot,profile=entry$key,formula=entry$formula,
        entry_sha256=hash(entry),operand_sha256=hash(list(data$x,data$y)),returned=FALSE)
    cat("A4 native host fit",meter$used[["native_fits"]],"slot",slot,"profile",entry$key,"\n")
}

record_host_exit <- function(value) {
    binding <- meter$host
    if(is.null(binding))return(invisible(NULL))
    meter$host_calls[[binding]]$returned <- inherits(value,"lm")
    meter$host <- NULL
    invisible(NULL)
}

install_host_meter <- function() {
    before <- f("sl_regression_host_local")
    suppressMessages(trace("sl_regression_host_local",where=ns,print=FALSE,
        tracer=quote(record_host_entry(entry,formula,data)),
        exit=quote(record_host_exit(returnValue()))))
    observed <- f("sl_regression_host_local")
    wrapper <- as.list(body(observed))
    invocation <- as.list(wrapper[[3L]])
    entry_hook <- quote(.doTrace(record_host_entry(entry,formula,data)))
    exit_hook <- quote(on.exit(.doTrace(record_host_exit(returnValue()))))
    check(identical(methods::slot(observed,"original"),before)&&identical(formals(observed),formals(before))&&
        identical(environment(observed),environment(before))&&
        length(wrapper)==3L&&identical(wrapper[[2L]],exit_hook)&&
        length(invocation)==3L&&identical(invocation[[2L]],entry_hook)&&
        identical(invocation[[3L]],body(before)),
        "meter must retain the original delegated fitting body, arguments and environment")
}
