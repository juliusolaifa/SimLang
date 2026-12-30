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
mutate <- function(raw, pattern, replacement) charToRaw(sub(pattern,replacement,rawToChar(raw),fixed=TRUE))
if(stage %in% c("A","E")){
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
refuse(sl_m1_compile(mutate(source,"mean(X)","mean(X) + 1"),namespace,revision,study),"M1_PROCEDURE_UNSUPPORTED")
refuse(sl_m1_compile(mutate(source,"uncertainty = none","uncertainty = delta"),namespace,revision,study),"M1_UNCERTAINTY")
check(identical(seed_before, if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL))
check(identical(rng_before,RNGkind()))
cat("M1A PASS: checked adopted bytes, common static IR replay, typed producer and SE association, explicit uncertainty, legacy refusal and negative witnesses.\n")
}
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
student_quantile <- function(df) {
    density <- function(x) gamma((df+1)/2)/(sqrt(df*pi)*gamma(df/2))*(1+x*x/df)^(-(df+1)/2)
    uniroot(function(x) integrate(density,0,x,rel.tol=1e-13)$value-0.475,c(0,10),tol=1e-13)$root
}
independent_estimates <- function(x) {
    n <- length(x)
    centered <- x - sum(x)/n
    variance <- sum(centered^2)/(n-1)
    mean_se <- sqrt(variance/n)
    bound <- student_quantile(n-1)*mean_se
    list(mean=sum(x)/n,variance=variance,mean_se=mean_se,
        variance_se=variance*sqrt(2/(n-1)),interval=sum(x)/n+c(-bound,bound))
}
method_values <- function(m) {
    lapply(m$outputs,function(port){
        result <- port$record$result
        if(result$status!="Available") return(NULL)
        val <- result$outcome$payload
        if(val$kind=="closed_interval")
            return(vapply(val[c("lower_bits","upper_bits")],fn("sl_a4_unhex"),numeric(1),USE.NAMES=FALSE))
        fn("sl_a4_unhex")(val$items[[1L]]$bits)
    })
}
check_methods <- function(receipt,x) {
    ref <- independent_estimates(x)
    methods <- receipt$record$methods
    check(length(methods)==2L)
    for(m in methods){
        a <- method_values(m)
        check(m$executor=="m1-common-w1c-r1" &&
            identical(m$observation_sha256,receipt$record$observation$receipt_sha256))
        check(all(vapply(m$admission,function(x)x$status=="Admitted",logical(1))))
        if(length(a)==3L){
            near(a$estimate,ref$mean)
            near(a$standard_error,ref$mean_se)
            near(a$interval95,ref$interval)
            near(diff(a$interval95)/(2*a$standard_error),student_quantile(length(x)-1L))
        }else{
            near(a$estimate,ref$variance)
            near(a$standard_error,ref$variance_se)
        }
    }
}
if (stage=="C") {
    for (slot in c(0L,4L)){
        receipt <- fn("sl_m1_unit_local")(context,slot)
        check(fn("sl_m1_unit_check_local")(context,slot,receipt))
        x <- check_observation(receipt$record$observation,slot,if(slot==0L)4L else 8L)
        check_methods(receipt,x)
    }
    task <- fn("sl_m1_task_local")(plan,0L)
    key <- plan$identity$methods[[1L]]
    fake <- strrep("a",64)
    constants <- rep(2,4)
    exact <- fn("sl_m1_realize_method_local")(context,task,key,constants,fake,rounded=FALSE)
    rounded <- fn("sl_m1_realize_method_local")(context,task,key,constants,fake,rounded=TRUE)
    admitted <- fn("sl_m1_admit_method_local")(context,task,key,exact$outputs,fake,rounded=FALSE)
    check(identical(vapply(admitted,function(x)x$status,character(1)),
        c(estimate="Admitted",standard_error="Admitted",interval95="TerminalScientificFailure")))
    check(admitted$interval95$reason=="EXACT_ZERO_SD" && method_values(exact)$standard_error==0)
    a <- fn("sl_m1_admit_method_local")(context,task,key,rounded$outputs,fake,rounded=TRUE)
    check(a$estimate$status=="Admitted" && a$standard_error$status=="Withheld" &&
        a$interval95$status=="Withheld" && is.null(method_values(rounded)$standard_error))
    wrong <- exact$outputs
    wrong$estimate$record$port$producer <- plan$identity$methods[[2L]]
    wrong$estimate$sha256 <- fn("sl_w1e4_hash")(wrong$estimate$record)
    check(identical(method_values(exact)$estimate,method_values(list(outputs=wrong))$estimate))
    refuse(fn("sl_m1_admit_method_local")(context,task,key,wrong,fake,rounded=FALSE),"OUTPUT_PORT_IDENTITY")
    refuse(sl_m1_compile(mutate(source,"n = context.n","n = context.v"),namespace,revision,study),
        "TEMPLATE_SOURCE_PRIVATE")
    cat("M1C PASS: shared execution, moment/SE/Student references, wrong-equal producer, and exact versus rounded zero-SD dispositions.\n")
    quit(save="no")
}
execute <- function(action,slots=NULL,retry=FALSE,reason=NULL,raw=source,selected=study) {
    sl_m1_execute(raw,namespace,revision,selected,path,action,slots,retry,reason)
}
report_study <- function(raw=source,selected=study)sl_m1_report(raw,namespace,revision,selected,path)
begin_controlled_attempt <- function(lifecycle,state,slot) {
    fn("sl_c5_event_append_local")(path,lifecycle$context$plan,state,"begin",slot,1L,
        list(retry=FALSE),lifecycle$validator)
}
if(stage=="D"){
    path <- tempfile("m1-d-ledger-")
    initial <- execute("start")
    l <- fn("sl_m1_lifecycle_local")(source,namespace,revision,study)
    started <- begin_controlled_attempt(l,initial,0L)
    check(started$status[[1L]]=="Running")
    refuse(execute("run",1L),"LEDGER_SELECTION")
    recovered <- execute("recover",reason="controlled_pending_attempt_interruption")
    check(recovered$status[[1L]]=="Interrupted" && recovered$attempts[[1L]]==1L)
    completed <- execute("run",0L,retry=TRUE)
    check(completed$status[[1L]]=="Recorded" && completed$attempts[[1L]]==2L)
    check(completed$terminal[[1L]]$record$observation$sample$start$record$slot==0L)
    report <- report_study()
    check(all(vapply(report$rows[[1L]]$cells,function(cell)
        cell$status=="Withheld" && is.null(cell$denominator) && cell$eligible==4L &&
        cell$evaluable==1L && cell$uncertainty=="NotRequested",logical(1))))
    store <- tempfile("m1-d-export-"); check(dir.create(store))
    anchor <- sl_m1_export(source,namespace,revision,study,path,store)
    check(identical(report,sl_m1_inspect_export(source,namespace,revision,study,store,anchor)))
    invalid <- anchor; invalid$sha256 <- strrep("0",64)
    refuse(sl_m1_inspect_export(source,namespace,revision,study,store,invalid),"SEAL_DIGEST")
    check(identical(execute("audit",0L)$terminal,completed$terminal))
    refuse(execute("run",0L),"LEDGER_SELECTION")
    cat("M1D PASS: registered partial cohort, same-slot explicit recover/retry, report holdback, anchored retained prefix, replay, and duplicate refusal.\n")
    quit(save="no")
}
# M1E: actual complete original and independently rebound native programs.
run_complete <- function(raw,selected,label){
    path <<- tempfile(paste0("m1-",label,"-"))
    initial <- execute("start",raw=raw,selected=selected)
    check(initial$sequence==0L)
    state <- execute("run",as.integer(c(7,0,3,1,2,4,6,5)),raw=raw,selected=selected)
    check(identical(state$status,rep("Recorded",8L)) && state$sequence==16L)
    trace <- list()
    estimates <- vector("list",8L)
    memberships <- integer(8L)
    for(i in seq_len(8L)){
        slot <- i-1L
        receipt <- state$terminal[[i]]
        n <- if(slot<4L)4L else 8L
        x <- check_observation(receipt$record$observation,slot,n)
        check_methods(receipt,x)
        moments <- independent_estimates(x)
        estimators <- receipt$record$methods
        mean_method <- Filter(function(m)length(m$outputs)==3L,estimators)[[1L]]
        variance_method <- Filter(function(m)length(m$outputs)==2L,estimators)[[1L]]
        endpoints <- method_values(mean_method)$interval95
        estimates[[i]] <- moments
        memberships[[i]] <- as.integer(endpoints[[1]]<=0 && 0<=endpoints[[2]])
        for(m in list(mean_method,variance_method)){
            pr <- m$outputs$estimate$record$procedure
            values <- method_values(m)
            trace[[length(trace)+1L]] <- data.frame(
                variant=label,slot=slot,source_sha256=pr$source_sha256,
                plan=receipt$record$plan_id,unit=receipt$record$unit$replicate,
                scenario=receipt$record$unit$scenario,n=n,executor=m$executor,
                definition=m$definition$id,invocation=m$invocation$id,
                target=pr$target$id,observation=m$observation_sha256,
                sample_slot=receipt$record$observation$sample$start$record$slot,
                primitive_steps=receipt$record$observation$sample$primitive_steps,
                estimate=values$estimate,standard_error=values$standard_error,
                ci_lower=if(is.null(values$interval95))NA_real_ else values$interval95[[1L]],
                ci_upper=if(is.null(values$interval95))NA_real_ else values$interval95[[2L]],
                estimate_receipt=m$outputs$estimate$sha256,se_receipt=m$outputs$standard_error$sha256,
                estimate_admission=m$admission$estimate$status,se_admission=m$admission$standard_error$status,
                stringsAsFactors=FALSE)
        }
    }
    report <- report_study(raw,selected)
    for(j in 1:2){
        ix <- seq.int((j-1L)*4L+1L,j*4L)
        cells <- report$rows[[j]]$cells
        near(cells$LocationBias$value,sum(vapply(estimates[ix],function(e)e$mean,numeric(1)))/4)
        near(cells$VarianceBias$value,sum(vapply(estimates[ix],function(e)e$variance-4,numeric(1)))/4)
        check(identical(cells$LocationCoverage$value,sum(memberships[ix])/4))
        check(identical(vapply(cells$LocationCoverage$contributions,function(x)x$value,integer(1)),memberships[ix]))
        check(all(vapply(cells,function(c) c$eligible==4L && c$evaluable==4L &&
            c$recorded==4L && c$denominator==4L && c$uncertainty=="NotRequested",logical(1))))
    }
    records <- do.call(rbind,trace)
    check(nrow(records)==16L && length(unique(records$observation))==8L)
    check(all(table(records$observation)==2L) && length(unique(records$executor))==1L)
    list(state=state,report=report,trace=records,path=path)
}

primary <- run_complete(source,study,"adopted")
variant <- sl_read(file.path(root,"qualification","m1","ReboundNormalMethods.siml"))
rebound <- run_complete(variant,"ReboundNormalMethods","rebound")
check(!identical(primary$report$identity$plan_id,rebound$report$identity$plan_id))
check(!any(primary$trace$definition %in% rebound$trace$definition))
check(identical(primary$trace$executor,rebound$trace$executor))
write.table(rbind(primary$trace,rebound$trace),"m1-execution-trace.tsv",sep="\t",quote=FALSE,row.names=FALSE)
saveRDS(list(adopted=primary$report,rebound=rebound$report),"m1-report-evidence.rds",version=3)

path <- primary$path
refuse(sl_m1_execute(source,namespace,"r2",study,path,"restore"),"LEDGER_HEADER")
refuse(execute("run",0L),"LEDGER_SELECTION")
check(identical(execute("audit",c(0L,7L))$terminal,primary$state$terminal))
out <- tempfile("m1-export-");check(dir.create(out))
anchor <- sl_m1_export(source,namespace,revision,study,path,out)
check(identical(primary$report,sl_m1_inspect_export(source,namespace,revision,study,out,anchor)))
bad <- anchor; bad$snapshot_id <- strrep("0",64)
refuse(sl_m1_inspect_export(source,namespace,revision,study,out,bad),"SEAL_IDENTITY")
dest <- tempfile("m1-tamper-");check(dir.create(dest))
name <- paste0(anchor$label,".rds")
check(file.copy(file.path(out,name),file.path(dest,name)))
cat("tampered",file=file.path(dest,name),append=TRUE)
refuse(sl_m1_inspect_export(source,namespace,revision,study,dest,anchor),"SEAL_DIGEST")
write.table(as.data.frame(anchor),"m1-report-anchor.tsv",sep="\t",quote=FALSE,row.names=FALSE)
check(file.copy(file.path(out,name),"m1-anchored-report.rds"))

same <- sl_read(file.path(root,"qualification","m1","EqualPayloadProducers.siml"))
alias_ctx <- fn("sl_m1_context_local")(same,namespace,revision,"EqualPayloadProducers")
alias <- fn("sl_m1_unit_local")(alias_ctx,0L)
first <- alias$record$methods[[1L]]
second <- alias$record$methods[[2L]]
check(identical(method_values(first),method_values(second)) && !identical(first$invocation,second$invocation))
check(all(vapply(first$admission,function(x)x$status=="Admitted",logical(1))))
check(all(vapply(second$admission,function(x)x$status=="Admitted",logical(1))))
wrong <- first$outputs
wrong$standard_error <- second$outputs$standard_error
refuse(fn("sl_m1_admit_method_local")(alias_ctx,fn("sl_m1_task_local")(alias_ctx$plan,0L),
    first$invocation,wrong,first$observation_sha256,rounded=TRUE),"OUTPUT_PORT_IDENTITY")
wrong$standard_error <- first$outputs$standard_error
wrong$interval95 <- second$outputs$interval95
refuse(fn("sl_m1_admit_method_local")(alias_ctx,fn("sl_m1_task_local")(alias_ctx$plan,0L),
    first$invocation,wrong,first$observation_sha256,rounded=TRUE),"OUTPUT_PORT_IDENTITY")
x <- tempfile("m1-denied-store-")
refuse(sl_m1_execute(mutate(source,"backend = serial","backend = parallel"),namespace,revision,study,x,"start"),
    "M1_BACKEND")
check(!file.exists(x))
refuse(sl_m1_plan(mutate(source,"T = targets.location","T = targets.variance"),namespace,revision,study),
    "M1_TARGET")
refuse(sl_m1_plan(mutate(source,"public(n)","public(n, v)"),namespace,revision,study),"M1_INFORMATION")
check(identical(seed_before, if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL))
check(identical(rng_before,RNGkind()))
cat("M1E PASS: original and rebound full native studies, exact CMRG and receipts, independent estimators/SEs/Student and reported cells, same-target equal producer refusals, denied information, unsupported backend, anchored custody and selected replay.\n")
