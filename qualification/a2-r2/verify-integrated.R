source(file.path(commandArgs(TRUE)[[1L]],"qualification/a2-r1/helpers.R"))
check(as.character(packageVersion("SimLang"))=="0.0.0.9209")
check(Sys.info()[["sysname"]]=="Linux"&&as.character(getRversion())=="4.5.2")
check(identical(digest::digest(file=f("sl_installed_manifest")(),algo="sha256",serialize=FALSE),
    Sys.getenv("SIMLANG_APPROVED_MANIFEST")))
script <- file.path(fixtures,"verify-custody.R")
fixture <- file.path(fixtures,"StructuredDeterministicCustody.siml")
check(identical(digest::digest(file=script,algo="sha256",serialize=FALSE),
    "348e6b139395baa964f5f6dce7ddb206f6949703fc9ad31b65501de7fdefa6fc"))
check(identical(digest::digest(file=fixture,algo="sha256",serialize=FALSE),
    "86d3372eabe04e4ef80894f7d948d9824109bf4e31a058924f60da44f543aca7"))
check(!file.exists(file.path(out,"custody-ledger")))

# Fail at the first unexpectedly unavailable result, before a later slot.
r2_stop <- function(reason,evidence){
    saveRDS(evidence,file.path(out,"unexpected-computational-result.rds"))
    cat("R2D dispatch stopped:",reason,"\n")
    stop(reason,call.=FALSE)
}
suppressMessages(trace("sl_rc1_shared_read_local",where=ns,print=FALSE,exit=quote({
    returned <- returnValue()
    if(!identical(returned$result$status,"Available"))
        r2_stop("unavailable shared output",returned)
})))
suppressMessages(trace("sl_m1_admit_method_local",where=ns,print=FALSE,exit=quote({
    returned <- returnValue()
    if(length(returned)!=1L||!identical(returned$point$status,"Admitted"))
        r2_stop("unavailable method output",returned)
})))
suppressMessages(trace("sl_rc2_unit_local",where=ns,print=FALSE,exit=quote({
    returned <- returnValue()
    if(!identical(returned$record$status,"Recorded")||length(returned$record$shared)!=1L||
        !all(vapply(returned$record$methods,function(x)identical(x$admission$point$status,"Admitted"),logical(1))))
        r2_stop("incomplete scientific unit",returned)
})))
done("R2D exact approved package and fixture")
tryCatch(sys.source(script,envir=.GlobalEnv),finally={
    if(exists("meter",envir=.GlobalEnv,inherits=FALSE)){
        measured <- as.list(meter)
        save_table(as.data.frame(measured[c("samples","observations","elements","shared","methods")]),
            "attempt-meters.tsv")
    }
})

checks <- 0L
payload <- readRDS(file.path(out,"DETERMINISTIC_CUSTODY.rds"))
p <- payload$plan
ledger <- file.path(out,"custody-ledger")
continued <- file.path(out,"custody-continued")
files <- sort(list.files(ledger),method="radix")
hashes <- function(path) vapply(file.path(path,files),
    function(file)digest::digest(file=file,algo="sha256",serialize=FALSE),character(1),USE.NAMES=FALSE)
check(length(files)==17L&&identical(files,sort(list.files(continued),method="radix"))&&
    identical(hashes(ledger),hashes(continued)))
save_table(data.frame(path=files,bytes=file.info(file.path(ledger,files))$size,sha256=hashes(ledger)),
    "ledger-inventory.tsv")
units <- list()
values <- list()
for(i in seq_along(payload$receipt)){
    receipt <- payload$receipt[[i]]
    rec <- receipt$record
    task <- f("sl_rc2_task_local")(p,as.integer(i-1L))
    check(identical(rec$unit,task$unit)&&identical(rec$plan_id,p$plan_id))
    x <- rec$observation$record$observed$X
    q <- f("sl_c4_shape")(x$outcome$type)[[2L]]
    obs <- matrix(value(x),2L,q,byrow=TRUE)
    near(obs,matrix(1,2L,q),tol=0)
    avg <- colMeans(obs)
    port <- rec$shared[[1L]]$record$ports$average
    check(identical(port$result$status,"Available")&&identical(f("sl_c4_shape")(port$type),q))
    near(value(port$result),avg,tol=0)
    ref <- list(SampleMean=avg,Uniform=.8*avg,Coordinate=c(.8*avg[[1L]],avg[-1L]))
    for(m in rec$methods){
        n <- names(ref)[endsWith(m$invocation$id,names(ref))]
        check(length(n)==1L&&identical(m$admission$point$status,"Admitted"))
        result <- m$outputs$point$record$result
        check(identical(result$status,"Available")&&identical(f("sl_c4_shape")(result$outcome$type),q))
        near(value(result),ref[[n]])
        values[[length(values)+1L]] <- data.frame(slot=rec$slot,width=q,method=n,
            coordinate=seq_len(q),observed=value(result),expected=ref[[n]],receipt_sha256=m$outputs$point$sha256)
    }
    units[[i]] <- data.frame(slot=rec$slot,width=q,scenario=rec$unit$scenario,replicate=rec$unit$replicate,
        receipt_sha256=receipt$sha256,observations=nrow(obs),coordinates=length(obs),shared=length(rec$shared),
        methods=length(rec$methods))
}
units <- do.call(rbind,units)
check(identical(sort(units$width),rep(2:3,each=4L)))
check(sum(units$observations)==16L&&sum(units$coordinates)==40L&&sum(units$shared)==8L&&sum(units$methods)==24L)
save_table(units,"r2-completed-units.tsv")
save_table(do.call(rbind,values),"r2-independent-method-values.tsv")
done("R2D retained unit and method calculations")
