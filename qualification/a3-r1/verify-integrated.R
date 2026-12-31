source(file.path(commandArgs(TRUE)[[1L]],"qualification/a3-r1/helpers.R"))
stage <- "Q5"
check(identical(Sys.info()[["sysname"]],"Linux"))
manifest <- Sys.getenv("SIMLANG_APPROVED_MANIFEST")
check(nchar(manifest)==64L&&identical(digest::digest(file=f("sl_installed_manifest")(),
    algo="sha256",serialize=FALSE),manifest))
check(identical(as.character(packageVersion("SimLang")),"0.0.0.9210"))
ctx <- ctx_make(source_custody,TRUE)
h <- ctx$plan$identity
check(h$declared_units==4L&&h$declared_streams==4L&&h$resources$roster$max_events==8&&
    h$resources$declared_work$elements==160&&h$resources$declared_work$primitives==0&&
    h$resources$declared_work$fits==8)
check(all(vapply(h$allocation$records,function(z)z$request$budget==1L,logical(1))))
p <- policy(TRUE)
store <- "results/a3-regression-deterministic"
label <- "a3-regression-deterministic"
public <- list(source_custody,NULL,NULL,"a3-r1-custody","r1","common_probability",store,label)
ledger <- file.path(out,"ledger")
seal_store <- file.path(out,"checkpoint")
dir.create(seal_store)
continued <- file.path(out,"continued")
export <- file.path(out,"report-export.rds")
run <- function(path,action,...)do.call(sl_execute,c(public,list(path=path,action=action,resources=p,...)))
report <- function(path)do.call(sl_report,c(public,list(path=path,resources=p)))
seal <- function(action,...)do.call(sl_snapshot,c(public,list(seal_store=seal_store,resources=p,action=action,...)))
measure <- function(label,expr){
    time <- system.time(x<-force(expr))
    write_tsv(data.frame(stage=label,elapsed_seconds=time[["elapsed"]],object_bytes=as.double(object.size(x)),
        ledger_bytes=sum(file.size(list.files(ledger,recursive=TRUE,full.names=TRUE))),
        checkpoint_bytes=sum(file.size(list.files(seal_store,recursive=TRUE,full.names=TRUE)))),
        paste0(label,"-resources.tsv"))
    x
}
expect <- function(task){
    x <- rep(c(-1,1),each=10L)
    family <- if(values(list(outcome=task$premises$model$outcome))==1)"Normal"else"Poisson"
    left <- values(list(outcome=task$premises$left_count$outcome))
    right <- values(list(outcome=task$premises$right_count$outcome))
    y <- rep(c(left,right),each=10L)+if(family=="Normal")rep(c(-0.5,0.5),10L)else 0
    available <- if(family=="Normal")c(TRUE,TRUE)else c(left>0&&right>0,left>0||right>0)
    list(x=x,y=y,family=family,available=available)
}
check_unit <- function(unit){
    r <- unit$record
    task <- f("sl_rc2_task_local")(ctx$plan,r$slot)
    expected <- expect(task)
    check(identical(r$status,"Recorded")&&identical(r$unit,task$unit)&&identical(r$plan_id,task$plan_id))
    obs <- r$observation
    near(values(obs$record$observed$x),expected$x,0)
    near(values(obs$record$observed$y),expected$y,0)
    draw <- obs$record$records$y$sample
    check(identical(draw$start$record,task$streams$y$record)&&draw$primitive_steps==0L&&
        identical(draw$start,draw$cursor)&&length(draw$numerators)==0L)
    for(m in r$methods){
        full <- length(m$admission$point$coefficient_layout$estimated)==2L
        success <- expected$available[[if(full)1L else 2L]]
        fit <- m$adapter_fits[[1L]]
        check(identical(m$observation_sha256,obs$sha256)&&identical(fit$record$observation_sha256,obs$sha256))
        check(identical(fit$record$fit$host_attempted,success))
        if(success){
            check(identical(m$admission$point$status,"Admitted")&&identical(m$admission$se$status,"Admitted"),
                fit$record$fit$reason)
        }else{
            check(identical(m$admission$point$status,"TerminalScientificFailure")&&
                identical(fit$record$fit$reason,"poisson_finite_mle_nonexistent")&&
                identical(m$admission$se$status,"Withheld"),fit$record$fit$reason)
        }
    }
}
run_stage <- function(){
    on.exit(budget_report())
    prevent(c("sl_5b_step","sl_w3d3_fit_local"))
    meter_fit(5L,8L,5L)
    meter$limits <- c(meter$limits,unit=4L,method=8L,draw=4L)
    suppressMessages(trace("sl_rc2_unit_local",where=ns,print=FALSE,
        tracer=quote(increment("unit")),exit=quote(check_unit(returnValue()))))
    suppressMessages(trace("sl_m1_realize_method_local",where=ns,print=FALSE,tracer=quote(increment("method"))))
    suppressMessages(trace("sl_rc2_sample_local",where=ns,print=FALSE,tracer=quote({
        check(identical(D$type$law,"PointMass")&&D$payload$rc2$steps==0L&&count==1L)
        check(identical(f("sl_c4_shape")(t),20L))
        increment("draw")
        meter$rows <- meter$rows+20L
    })))
    init <- measure("start",run(ledger,"start"))
    check(init$declared==4L&&init$attempts==0L)
    first <- measure("batch-one",run(ledger,"run",slots=c(0L,1L)))
    check(first$recorded==2L&&first$attempts==2L&&first$state$sequence==4L)
    first_report <- measure("partial-report",report(ledger))
    check(sum(vapply(first_report$rows,function(r)r$cells$FullFailure$status=="Available",logical(1)))==2L)
    anchor <- measure("checkpoint-seal",seal("seal",path=ledger))
    check(identical(measure("checkpoint-restore",seal("restore",anchor=anchor)),first_report))
    check(identical(measure("checkpoint-continue",seal("continue",anchor=anchor,path=continued)),first_report))
    check(identical(report(continued),first_report))
    bad <- anchor
    bad$sha256 <- strrep("0",64L)
    refuse(seal("restore",anchor=bad),"SEAL_DIGEST")
    finished <- measure("batch-two",run(continued,"run",slots=c(2L,3L)))
    check(finished$recorded==4L&&finished$attempts==4L&&finished$state$sequence==8L)
    view <- measure("final-report",report(continued))
    rows <- list()
    for(i in seq_along(finished$state$terminal)){
        rec <- finished$state$terminal[[i]]
        check_unit(rec)
        task <- f("sl_rc2_task_local")(ctx$plan,as.integer(i-1L))
        expected <- expect(task)
        case <- Filter(function(r)identical(r$scenario,task$unit$scenario),view$rows)[[1L]]
        errors <- list()
        for(m in rec$record$methods){
            full <- length(m$admission$point$coefficient_layout$estimated)==2L
            name <- if(full)"Full"else"Restricted"
            success <- expected$available[[if(full)1L else 2L]]
            cell <- function(s)case$cells[[paste0(name,s)]]
            failure <- cell("Failure")
            check(identical(failure$status,"Available")&&failure$denominator==1L&&failure$value==!success)
            for(metric in c("Bias","MSE","RMSE")){
                uncertainty <- cell(paste0(metric,"MCSE"))
                check(uncertainty$status%in%c("Withheld","PointUnavailable","InsufficientUnits"),uncertainty$status)
            }
            if(success){
                ref <- reference_fit(expected$x,expected$y,expected$family,full)
                point <- values(m$outputs$point$record$result)
                err <- ref$point-c(0.5,0.5)
                errors[[name]] <- err
                near(point,ref$point)
                near(values(m$outputs$se$record$result),ref$se)
                near(cell("Bias")$value,err)
                near(cell("MSE")$value,tcrossprod(err))
                near(cell("RMSE")$quadratic_risk,sum(err^2))
                near(cell("RMSE")$value,sqrt(sum(err^2)))
            }else for(metric in c("Bias","MSE","RMSE")){
                c <- cell(metric)
                check(identical(c$status,"Withheld")&&is.null(c$value)&&is.null(c$denominator))
            }
            rows[[length(rows)+1L]] <- data.frame(slot=task$slot,scenario=task$unit$scenario,family=expected$family,
                invocation=name,status=m$admission$point$status,host_attempted=m$adapter_fits[[1L]]$record$fit$host_attempted,
                observation_sha256=rec$record$observation$sha256,fit_sha256=m$adapter_fits[[1L]]$sha256)
        }
        paired <- case$cells$BiasDifference
        if(length(errors)==2L)near(paired$value,errors$Full-errors$Restricted)
        else check(identical(paired$status,"Withheld")&&is.null(paired$value))
        check(!identical(case$cells$BiasDifferenceMCSE$status,"ModelBasedMCSEAvailable"))
    }
    bad <- finished$state$terminal[[1L]]
    k <- names(bad$record$methods)[[1L]]
    name <- names(bad$record$methods[[k]]$adapter_fits)[[1L]]
    mut <- bad$record$methods[[k]]$adapter_fits[[name]]
    mut$record$invocation$revision <- "stale"
    mut$sha256 <- hash(mut$record)
    bad$record$methods[[k]]$adapter_fits[[name]] <- mut
    bad$sha256 <- hash(bad$record)
    refuse(f("sl_rc2_receipt_check_local")(ctx,0L,bad),"RC2_ADAPTER_CUSTODY")
    for(i in seq_along(finished$state$terminal)){
        original <- finished$state$terminal[[i]]
        y <- original$record$observation$record$observed$y$outcome$payload$items
        if(identical(y,rev(y)))next
        bad <- original
        bad$record$observation$record$observed$y$outcome$payload$items <- rev(y)
        bad$record$observation$sha256 <- hash(bad$record$observation$record)
        bad$sha256 <- hash(bad$record)
        refuse(f("sl_rc2_receipt_check_local")(ctx,as.integer(i-1L),bad),"RC2_OBSERVATION_CUSTODY")
    }
    a <- do.call(sl_export_report,c(public,list(export_path=export,action="publish",path=continued,resources=p)))
    v <- do.call(sl_export_report,c(public,list(export_path=export,action="verify",path=continued,resources=p,anchor=a)))
    check(isTRUE(v$verified)&&identical(v$anchor,a))
    check(meter$host==5L&&meter$fit_boundary==8L&&meter$independent==5L&&meter$unit==4L&&
        meter$draw==4L&&meter$rows==80L&&meter$method==8L)
    write_tsv(do.call(rbind,rows),"Q5-final-unit-index.tsv")
    saveRDS(list(plan=ctx$plan,units=finished$state$terminal,report=view,checkpoint=anchor,export=a),
        file.path(out,"Q5-retained-evidence.rds"))
    done()
}
run_stage()
