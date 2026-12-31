# Observe the package's trusted dispatch boundary. Leave all functions in
# the registered stats implementation untouched.
stats_implementations <- function() {
    names <- c("lm","lm.fit","summary.lm","glm","glm.fit","poisson","make.link")
    c(mget(names,asNamespace("stats"),inherits=FALSE),
        mget(c("qr.default","qr.R","chol2inv"),baseenv(),inherits=FALSE))
}

trusted_profiles <- function()c(f("sl_regression_registry_local")(),f("sl_regression_registry_local")(TRUE))

record_host_entry <- function(entry,formula,data) {
    check(isTRUE(meter$dispatch)&&!isTRUE(meter$replaying)&&meter$fits<5L&&is.null(meter$host))
    check(identical(stats_implementations(),pristine$stats)&&
        identical(entry,h$trusted_adapters[[entry$key]])&&identical(entry,trusted_profiles()[[entry$key]]))
    slot <- meter$active_slot
    task <- f("sl_rc2_task_local")(l$context$plan,slot)
    a <- expect(task)
    check(identical(names(data),c("x","y"))&&identical(data$x,a$x)&&identical(data$y,a$y))
    check(identical(deparse1(formula),entry$formula)&&identical(environment(formula),baseenv()))
    binding <- paste(slot,entry$key,sep="/")
    check(is.null(meter$host_calls[[binding]])&&
        (!identical(entry$key,"poisson_full_inference")||a$valid_full))
    meter$fits <- meter$fits+1L
    meter$host <- binding
    meter$host_calls[[binding]] <- data.frame(slot=slot,profile=entry$key,formula=entry$formula,
        entry_sha256=hash(entry),operand_sha256=hash(list(data$x,data$y)),returned=FALSE)
    cat("A4-R1 native host fit",meter$fits,"slot",slot,"profile",entry$key,"\n")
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

reconcile_retained_plan <- function(current,path,allowed) {
    previous <- readRDS(path)
    check(identical(names(previous$identity),names(current$identity)))
    changed <- names(Filter(identity,Map(function(x,y)!identical(x,y),previous$identity,current$identity)))
    check(all(changed%in%allowed),paste("unexplained inherited plan differences",paste(setdiff(changed,allowed),collapse=", ")))
    check(identical(current$identity$allocation,previous$identity$allocation))
    list(retained=previous$plan_id,pristine=current$plan_id,changed=paste(changed,collapse=","))
}
