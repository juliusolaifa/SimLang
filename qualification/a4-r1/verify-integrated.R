source(file.path(commandArgs(TRUE)[[1L]],"qualification/a4-r1/helpers.R"))
check(identical(Sys.info()[["sysname"]],"Linux"),"Linux deterministic custody gate required")
check(file.exists(file.path(evidence,"SUPPLIED_PASS")),"supplied qualification gate required")
check(identical(readLines(file.path(evidence,"SUPPLIED_PASS")),
    sha(f("sl_installed_manifest")())),"supplied gate must bind exact package manifest")
l <- ctx(TRUE)
h <- l$context$plan$identity
check(h$declared_units==4L&&h$resources$declared_work$fits==6&&h$resources$declared_work$primitives==0)
meter <- new.env(parent=emptyenv())
meter$unit <- 0L
meter$recorded <- 0L
meter$boundary <- 0L
meter$fits <- 0L
meter$host_depth <- 0L
meter$optimizers <- 0L
meter$optimizer_kernels <- 0L
meter$draws <- 0L
meter$rows <- 0L
meter$active_slot <- NA_integer_
meter$procedures <- 0L
report_work <- function()write_tsv(data.frame(attempts=meter$unit,recorded_units=meter$recorded,fit_boundaries=meter$boundary,
    native_fit_calls=meter$fits,numerical_optimizer_calls=meter$optimizers,optimizer_kernel_calls=meter$optimizer_kernels,independent_optimizer_calls=0L,
    draws=meter$draws,response_rows=meter$rows,primitive_transitions=0L,procedures=meter$procedures,
    replacement_datasets=0L,scientific_replays=0L),"INTEGRATED_ATTEMPTED_WORK.tsv")
expect <- function(task) {
    model <- values(list(outcome=task$premises$model$outcome))
    truth <- values(list(outcome=task$premises$beta1$outcome))
    x <- rep(c(-1,1),each=10L)
    y <- if(model==1)0.5+(0.46875+0.4375*truth)*x+(1-truth)*rep(c(-1,1),10L) else
        rep(c(2*truth,2+2*truth),each=10L)
    list(x=x,y=y,model=model,truth=truth,valid_full=model==1||truth==0.5)
}
cell_value <- function(x)f("sl_m1_numeric_bits_local")(x$record$result,"A4_R1_NUMERICAL")
report_rows<-list()
verify_unit <- function(result) {
    r<-result$record
    check(identical(r$status,"Recorded")&&identical(r$slot,meter$active_slot))
    task<-f("sl_rc2_task_local")(l$context$plan,r$slot)
    a<-expect(task)
    obs<-r$observation
    near(values(obs$record$observed$x),a$x,0)
    near(values(obs$record$observed$y),a$y,0)
    check(obs$record$records$y$sample$primitive_steps==0L&&
        identical(obs$record$records$y$sample$start,obs$record$records$y$sample$cursor))
    m<-r$methods[[1L]]
    ass<-m$admission
    out<-m$outputs
    check(length(out)==10L&&sum(vapply(ass,function(z)z$status!="NotApplicable",logical(1)))==if(a$model==1)8L else 7L)
    check(length(m$adapter_fits)==if(a$model==1)1L else 2L)
    check(identical(ass$point$fit_sha256,ass$model_se$fit_sha256))
    inactive<-if(a$model==1)c("lr_probability","lr_decision")else
        c("student_probability","student_decision","student_interval")
    check(all(vapply(ass[inactive],function(z)identical(z$status,"NotApplicable"),logical(1))))
    if(!a$valid_full){
        check(all(vapply(ass[c("point","wald_probability","wald_decision","wald_interval","lr_probability","lr_decision")],
            function(z)identical(z$status,"TerminalScientificFailure"),logical(1))))
        check(m$adapter_fits$full$record$fit$reason=="poisson_finite_mle_nonexistent"&&
            !m$adapter_fits$full$record$fit$host_attempted)
        check(m$adapter_fits$restricted$record$fit$host_attempted)
    }else{
        check(all(vapply(ass[setdiff(names(out),inactive)],function(z)
            identical(z$status,"Admitted"),logical(1))))
        b<-if(a$model==1)mean(a$x*a$y)else diff(log(c(mean(a$y[a$x==-1]),mean(a$y[a$x==1]))))/2
        se<-if(a$model==1)sqrt(sum((a$y-mean(a$y)-a$x*b)^2)/(20*18))else
            sqrt(sum(1/c(sum(a$y[a$x==-1]),sum(a$y[a$x==1])))/4)
        represented_b<-values(out$point$record$result)[[2L]]
        represented_se<-values(out$model_se$record$result)[[2L]]
        near(represented_b,b)
        near(represented_se,se)
        z<-represented_b/represented_se
        near(values(out$wald_probability$record$result$proof$statistic),z,1e-12)
        expected_wald<-2*pnorm(-abs(z))
        near(cell_value(out$wald_probability),expected_wald,1e-12)
        check(identical(out$wald_decision$record$result$outcome$payload$items[[1L]]$value,expected_wald<0.05))
        bounds<-function(v){a<-v$record$result$outcome$payload
            unname(vapply(a[c("lower_bits","upper_bits")],f("sl_a4_unhex"),numeric(1)))}
        near(bounds(out$wald_interval),represented_b+c(-1,1)*qnorm(.975)*represented_se,1e-12)
        if(a$model==1){
            expected<-2*pt(-abs(z),18)
            near(values(out$student_probability$record$result$proof$statistic),z,1e-12)
            near(cell_value(out$student_probability),expected,1e-12)
            near(bounds(out$student_interval),represented_b+c(-1,1)*qt(.975,18)*represented_se,1e-12)
            check(identical(out$student_decision$record$result$outcome$payload$items[[1L]]$value,expected<.05))
            check(m$adapter_fits$full$record$fit$inference$residual_df==18L)
            check(identical(ass$student_probability$fit_sha256,ass$wald_probability$fit_sha256))
        }else{
            totals<-c(sum(a$y[a$x==-1]),sum(a$y[a$x==1]))
            lr<-2*sum(totals*log(2*totals/sum(totals)))
            near(values(out$lr_probability$record$result$proof$statistic),lr,1e-10)
            near(cell_value(out$lr_probability),pchisq(lr,df=1,lower.tail=FALSE),1e-12)
            check(identical(out$lr_decision$record$result$outcome$payload$items[[1L]]$value,
                pchisq(lr,1,lower.tail=FALSE)<.05))
            check(ass$lr_probability$fit_sha256$full==ass$wald_probability$fit_sha256$full)
        }
    }
    if(a$model==2)check(m$adapter_fits$restricted$record$fit$coefficient_bits$slope=="0000000000000000"&&
        !("slope"%in%names(m$adapter_fits$restricted$record$fit$se_bits)))
    report_rows[[length(report_rows)+1L]] <<- data.frame(slot=r$slot,scenario=r$unit$scenario,
        model=a$model,truth=a$truth,active_ports=sum(vapply(ass,function(z)z$status!="NotApplicable",logical(1))),
        fit_boundaries=length(m$adapter_fits),wald=ass$wald_decision$status,
        student=ass$student_decision$status,likelihood_ratio=ass$lr_decision$status,
        observation_sha256=obs$sha256,unit_sha256=result$sha256)
    put(result,sprintf("unit-%02d.rds",r$slot))
    cat("A4-R1 unit verified",r$slot,"fits so far",meter$fits,"\n")
}

run <- function(){
    on.exit(report_work())
    suppressMessages(trace("sl_5b_step",quote(stop("Deterministic custody cannot consume a primitive transition")),
        where=ns,print=FALSE))
    suppressMessages(trace("sl_rc2_unit_local",where=ns,print=FALSE,tracer=quote({
        stopifnot(meter$unit<4L,slot==meter$unit)
        meter$unit<-meter$unit+1L;meter$active_slot<-slot
    }),exit=quote({
        value<-returnValue()
        if(!is.null(value))verify_unit(value)
    })))
    suppressMessages(trace("sl_rc2_sample_local",where=ns,print=FALSE,tracer=quote({
        stopifnot(meter$draws<4L,identical(D$type$law,"PointMass"),D$payload$rc2$steps==0)
        meter$draws<-meter$draws+1L;meter$rows<-meter$rows+20L
    })))
    suppressMessages(trace("sl_regression_fit_local",where=ns,print=FALSE,tracer=quote({
        stopifnot(meter$boundary<6L)
        meter$boundary<-meter$boundary+1L
    })))
    suppressMessages(trace("sl_regression_host_local",where=ns,print=FALSE,tracer=quote({
        stopifnot(meter$fits<5L,meter$host_depth==0L,
            !identical(entry$key,"poisson_full_inference")||all(c(sum(data$y[data$x==-1]),sum(data$y[data$x==1]))>0))
        meter$fits<-meter$fits+1L;meter$host_depth<-1L
        cat("A4-R1 native host fit",meter$fits,"slot",meter$active_slot,"profile",entry$key,"\n")
    }),exit=quote({meter$host_depth<-0L})))
    for(n in c("lm","glm"))suppressMessages(trace(n,quote({
        stopifnot(meter$host_depth==1L,meter$optimizers<5L)
        meter$optimizers<-meter$optimizers+1L
    }),where=asNamespace("stats"),print=FALSE))
    for(n in c("lm.fit","glm.fit"))suppressMessages(trace(n,quote({
        stopifnot(meter$host_depth==1L,meter$optimizer_kernels<5L)
        meter$optimizer_kernels<-meter$optimizer_kernels+1L
    }),where=asNamespace("stats"),print=FALSE))
    suppressMessages(trace("sl_inf_realize_port_local",where=ns,print=FALSE,tracer=quote({
        if(port$kind=="PValue"&&isTRUE(port$active)&&!meter$replaying){
            stopifnot(meter$procedures<8L)
            meter$procedures<-meter$procedures+1L
        }
    })))
    meter$replaying<-FALSE
    # Retained-result validation reconstructs pure operations but is not a
    # scientific attempt or a new procedure evaluation.
    suppressMessages(trace("sl_rc2_receipt_check_local",where=ns,print=FALSE,
        tracer=quote({meter$replaying<-TRUE}),exit=quote({meter$replaying<-FALSE})))
    suppressMessages(trace("sl_c5_executor_reason",where=ns,print=FALSE,tracer=quote({
        message("A4-R1 unexpected error at slot ",meter$active_slot,". ",conditionMessage(q))
        put(list(slot=meter$active_slot,condition=conditionMessage(q),code=q$code),"INTEGRATED_FAILURE.rds")
    })))
    lifecycle <- function(path,action,slots=NULL)f("sl_m1_execute_local")(
        NULL,NULL,NULL,NULL,path,action,slots,FALSE,NULL,FALSE,lifecycle=l)
    ledger <- file.path(evidence,"ledger")
    continued <- file.path(evidence,"continued")
    lifecycle(ledger,"start")
    first <- lifecycle(ledger,"run",c(0L,1L))
    meter$recorded<-sum(first$status=="Recorded")
    check(first$sequence==4L&&sum(first$status=="Recorded")==2L)
    prefix <- file.path(evidence,"prefix")
    dir.create(prefix)
    anchor <- f("sl_rc4_snapshot_local")(l,prefix,"seal",ledger,NULL,NULL)
    put(anchor,"prefix-anchor.rds")
    restore <- f("sl_rc4_snapshot_local")(l,prefix,"restore",NULL,anchor,NULL)
    check(identical(restore,f("sl_rc4_snapshot_local")(l,prefix,"continue",continued,anchor,NULL)))
    last <- lifecycle(continued,"run",c(2L,3L))
    meter$recorded<-sum(last$status=="Recorded")
    check(last$sequence==8L&&sum(last$status=="Recorded")==4L&&all(last$attempts==1L))
    stale<-last$terminal[[1L]]
    stale$record$plan_id<-paste0(stale$record$plan_id,"-stale")
    stale$sha256<-hash(stale$record)
    refuse(l$validator(stale,l$context$plan,0L),"RC2_RECEIPT_CUSTODY")
    view <- f("sl_m1_report_local")(l,last)
    check(length(view$rows)==4L)
    for(i in seq_along(view$rows)){
        a<-expect(f("sl_rc2_task_local")(l$context$plan,as.integer(i-1L)))
        cells<-view$rows[[i]]$cells
        f0<-cells$WaldFailure
        check(f0$denominator==1L&&f0$value==as.double(!a$valid_full))
        if(a$model==1&&a$truth==0){
            check(cells$WaldSize$value==1&&cells$StudentSize$value==0&&
                cells$GaussianCoverageContrast$value==1&&cells$GaussianRejectContrast$value== -1)
        }
        if(a$model==1&&a$truth==0.5)check(cells$WaldPower$value==1&&cells$StudentPower$value==1)
        check(!identical(cells$WaldRejectMCSE$status,"ModelBasedMCSEAvailable")&&is.null(cells$WaldRejectMCSE$value))
    }
    put(view,"final-report.rds")
    display <- do.call(rbind,lapply(view$rows,function(row)do.call(rbind,
        lapply(names(row$cells),function(n){
            cell<-row$cells[[n]]
            data.frame(scenario=row$scenario,metric=n,status=cell$status,
                value=if(is.null(cell$value))NA_real_ else cell$value,
                denominator=if(is.null(cell$denominator))NA_integer_ else cell$denominator,
                reason=if(is.null(cell$reason))"" else cell$reason)
        }))))
    write_tsv(display,"INTEGRATED_REPORT.tsv")
    final <- file.path(evidence,"final-checkpoint")
    dir.create(final)
    anchor <- f("sl_rc4_snapshot_local")(l,final,"seal",continued,NULL,NULL)
    put(anchor,"final-anchor.rds")
    check(identical(view,f("sl_rc4_snapshot_local")(l,final,"restore",NULL,anchor,NULL)))
    public <- list(fixture,NULL,NULL,fixture_namespace,"r1","common_probability",
        "results/a4-inference-custody","a4-inference-custody")
    export <- file.path(evidence,"scientific-report-export.rds")
    a <- do.call(sl_export_report,c(public,list(export_path=export,action="publish",path=continued,resources=policy(TRUE))))
    verified <- do.call(sl_export_report,c(public,list(export_path=export,action="verify",path=continued,resources=policy(TRUE),anchor=a)))
    check(isTRUE(verified$verified))
    put(verified,"report-export-verification.rds")
    check(meter$unit==4L&&meter$fits==5L&&meter$optimizers==5L&&meter$optimizer_kernels==5L&&meter$procedures==8L&&
        meter$boundary==6L&&meter$draws==4L&&meter$rows==80L)
    write_tsv(do.call(rbind,report_rows),"INTEGRATED_INFERENCE_RECEIPTS.tsv")
    size <- function(path)sum(file.size(list.files(path,recursive=TRUE,full.names=TRUE)))
    write_tsv(data.frame(records=4L,events=8L,initial_ledger_bytes=size(ledger),
        final_ledger_bytes=size(continued),prefix_checkpoint_bytes=size(prefix),
        final_checkpoint_bytes=size(final),report_export_bytes=file.info(export)$size),
        "INTEGRATED_RESOURCES.tsv")
    cat("A4-R1 INTEGRATED DETERMINISTIC PASS.",count,"assertions. Four units and five native fits.\n")
}
run()
