source(file.path(commandArgs(TRUE)[[1L]],"qualification/a2-r1/helpers.R"))
sha_file <- function(path)digest::digest(file=path,algo="sha256",serialize=FALSE)
check(Sys.info()[["sysname"]]=="Linux"&&as.character(getRversion())=="4.5.2")
check(as.character(packageVersion("SimLang"))=="0.0.0.9208")
check(identical(sha_file(f("sl_installed_manifest")()),Sys.getenv("CANDIDATE_MANIFEST")))
fixture <- file.path(fixtures,"StructuredDeterministicCustody.siml")
script <- file.path(fixtures,"verify-custody.R")
check(identical(sha_file(fixture),"86d3372eabe04e4ef80894f7d948d9824109bf4e31a058924f60da44f543aca7"))
check(identical(sha_file(script),"348e6b139395baa964f5f6dce7ddb206f6949703fc9ad31b65501de7fdefa6fc"))
source_bytes <- sl_read(fixture)
resources <- policy(2,8,16,40,0,6,24,8)
current <- f("sl_rc2_lifecycle_local")(source_bytes,"a2r1-custody","r1",resources=resources)
failed_ledger <- normalizePath("retained-failed")
archived_empty <- normalizePath("retained-corrected-empty")
old_header <- readRDS(file.path(failed_ledger,"header.rds"))
empty_header <- readRDS(file.path(archived_empty,"header.rds"))
check(identical(current$header,empty_header))
check(identical(old_header$request,current$header$request)&&
    !identical(old_header$plan_id,current$header$plan_id))
scan <- function(path,plan,header,validator)f("sl_c5_event_scan_local")(
    path,plan,header,validator,f("sl_c5_event_apply_local"),f("sl_c5_event_base"))
never_terminal <- function(...)stop("unexpected historical terminal receipt")
old <- scan(failed_ledger,list(plan_id=old_header$plan_id),old_header,never_terminal)
check(old$sequence==2L&&sum(old$attempts)==1L&&old$attempts[[8L]]==1L&&
    identical(old$status[[8L]],"Interrupted")&&all(vapply(old$terminal,is.null,logical(1))))
interrupt <- readRDS(file.path(failed_ledger,"e-000002.rds"))
check(identical(interrupt$record$detail$reason,"executor_error:RC1_SHARED_CARRIER"))
refuse(scan(failed_ledger,current$context$plan,current$header,current$validator),"LEDGER_HEADER")
empty <- scan(archived_empty,current$context$plan,current$header,never_terminal)
check(empty$sequence==0L&&all(empty$status=="Pending")&&all(empty$attempts==0L))
slot <- f("sl_rc2_task_local")(current$context$plan,7L)
check(identical(f("sl_c4_shape")(slot$streams$X$type),c(2L,3L))&&slot$unit$replicate==4L)
save_table(data.frame(section=c("failed interruption","corrected empty"),
    plan_id=c(old_header$plan_id,current$header$plan_id),
    events=c(old$sequence,empty$sequence),attempts=c(sum(old$attempts),sum(empty$attempts)),
    completed=c(0L,0L),disposition=c("excluded by LEDGER_HEADER","identical candidate empty prefix")),
    "compatibility.tsv")
done("retained build and ledger compatibility")
stopifnot(!file.exists(file.path(out,"custody-ledger")))

# The pinned verifier owns the sampler, shared producer and method caps.
# Capture its meters even when a subsequent test exits before accounting.
tryCatch(sys.source(script,envir=.GlobalEnv),finally={
    if(exists("meter",envir=.GlobalEnv,inherits=FALSE)){
        meters <- as.list(meter)
        save_table(as.data.frame(meters[c("samples","observations","elements","shared","methods")]),
            "attempt-meters.tsv")
    }
})

# Independently check every retained method output and report quantity
# from the fixture's two rows of ones and its three declared estimators.
checks <- 0L
result <- readRDS(file.path(out,"DETERMINISTIC_CUSTODY.rds"))
original <- file.path(out,"custody-ledger")
continued <- file.path(out,"custody-continued")
ledger_files <- sort(list.files(original),method="radix")
check(length(ledger_files)==17L&&identical(ledger_files,sort(list.files(continued),method="radix")))
check(identical(vapply(file.path(original,ledger_files),sha_file,character(1),USE.NAMES=FALSE),
    vapply(file.path(continued,ledger_files),sha_file,character(1),USE.NAMES=FALSE)))
event_paths <- file.path(original,grep("^e-",ledger_files,value=TRUE))
events <- lapply(event_paths,readRDS)
check(identical(sort(vapply(Filter(function(e)e$record$kind=="finish",events),
    function(e)e$record$slot,integer(1))),0:7))
save_table(data.frame(file=ledger_files,bytes=file.info(file.path(original,ledger_files))$size,
    sha256=vapply(file.path(original,ledger_files),sha_file,character(1),USE.NAMES=FALSE)),
    "ledger-inventory.tsv")
ids <- character()
receipts <- list()
quantities <- list()
measurements <- list()
for(i in seq_along(result$receipt)){
    rec <- result$receipt[[i]]
    r <- rec$record
    task <- f("sl_rc2_task_local")(result$plan,as.integer(i-1L))
    check(identical(r$unit,task$unit)&&identical(r$plan_id,result$plan$plan_id)&&
        identical(r$slot,as.integer(i-1L))&&identical(rec$sha256,f("sl_w1e4_hash")(r)))
    key <- f("sl_w1e4_hash")(r$unit)
    ids <- c(ids,key)
    q <- f("sl_c4_shape")(task$streams$X$type)[[2L]]
    x <- matrix(value(r$observation$record$observed$X),2L,q,byrow=TRUE)
    near(x,matrix(1,2L,q),tol=0)
    mean <- colMeans(x)
    shared <- r$shared[[1L]]
    port <- shared$record$ports$average
    check(length(r$shared)==1L&&identical(shared$record$unit,r$unit)&&
        identical(shared$record$observation_sha256,r$observation$sha256))
    check(identical(f("sl_c4_shape")(port$type),q))
    near(value(port$result),mean,tol=0)
    estimates <- list(SampleMean=mean,Uniform=.8*mean,Coordinate=c(.8*mean[[1L]],mean[-1L]))
    check(length(r$methods)==length(estimates))
    names_seen <- character()
    for(m in r$methods){
        names_match <- names(estimates)[endsWith(m$invocation$id,names(estimates))]
        check(length(names_match)==1L,m$invocation$id)
        method <- names_match[[1L]]
        names_seen <- c(names_seen,method)
        reading <- m$shared_inputs$statistic
        output <- m$outputs$point
        check(identical(reading$port,port$port)&&identical(reading$producer_sha256,shared$sha256)&&
            identical(reading$result_sha256,port$result_sha256)&&
            identical(m$admission$point$status,"Admitted")&&
            identical(output$record$unit,r$unit)&&identical(f("sl_c4_shape")(output$record$result$outcome$type),q))
        actual <- value(output$record$result)
        near(actual,estimates[[method]])
        quantities[[length(quantities)+1L]] <- data.frame(slot=i-1L,unit=key,
            method=method,coordinate=seq_len(q),observed=actual,expected=estimates[[method]],
            output_sha256=output$sha256)
    }
    check(setequal(names_seen,names(estimates))&&!anyDuplicated(names_seen))
    receipts[[i]] <- data.frame(slot=i-1L,unit=key,scenario=r$unit$scenario,replicate=r$unit$replicate,
        width=q,observations=nrow(x),shared=1L,methods=length(names_seen),receipt_sha256=rec$sha256)
}
check(length(ids)==8L&&!anyDuplicated(ids))
units <- do.call(rbind,receipts)
check(identical(sort(units$width),rep(2:3,each=4L)))
check(sum(units$observations)==16L&&sum(units$width*units$observations)==40L&&sum(units$methods)==24L)
for(row in result$report$rows) {
    records <- units[units$scenario==row$scenario,]
    check(nrow(records)==4L&&identical(records$replicate,1:4))
    q <- records$width[[1L]]
    known <- rep(1,q)
    est <- list(Mean=known,Uniform=.8*known,Coordinate=c(.8,known[-1L]))
    cells <- row$cells
    emit <- function(quantity,actual,expected){
        near(actual,expected)
        measurements[[length(measurements)+1L]] <<- data.frame(scenario=row$scenario,width=q,
            quantity=quantity,index=seq_along(expected),observed=as.double(actual),expected=as.double(expected))
    }
    for(method in names(est)){
        err <- est[[method]]-known
        mse <- outer(err,err)
        risk <- sum(diag(mse))
        bias_name <- paste0(method,"Bias")
        mse_name <- paste0(method,"MSE")
        rmse_name <- paste0(method,"RMSE")
        emit(bias_name,cells[[bias_name]]$value,err)
        emit(mse_name,cells[[mse_name]]$value,mse)
        emit(paste0(method,"QuadraticRisk"),cells[[rmse_name]]$quadratic_risk,risk)
        emit(rmse_name,cells[[rmse_name]]$value,sqrt(risk))
    }
    emit("UniformMinusMean",cells$UniformMinusMean$value,est$Uniform-est$Mean)
    emit("CoordinateMinusMean",cells$CoordinateMinusMean$value,est$Coordinate-est$Mean)
    emit("CoordinateMinusUniform",cells$CoordinateMinusUniform$value,est$Coordinate-est$Uniform)
    withholding <- cells[endsWith(names(cells),"MCSE")]
    check(length(withholding)==12L&&all(vapply(withholding,function(z)
        identical(z$status,"Withheld")&&is.null(z$value)&&is.null(z$denominator),logical(1))))
}
save_table(units,"completed-units.tsv")
save_table(do.call(rbind,quantities),"independent-method-values.tsv")
save_table(do.call(rbind,measurements),"independent-report-values.tsv")
save_table(data.frame(phase=c("original interrupted","corrected completed","aggregate"),
    attempts=c(1,8,9),completed=c(0,8,8),vector_observations=c(2,16,18),
    coordinates=c(6,40,46),shared=c(1,8,9),method_evaluations=c(0,24,24),
    primitive_transitions=0L,fits=0L),"aggregate-accounting.tsv")
done("independent scientific and computational custody")
