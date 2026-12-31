args <- commandArgs(TRUE)
stopifnot(length(args)==3L)
root <- normalizePath(args[[1L]],mustWork=TRUE)
out <- normalizePath(args[[2L]],mustWork=TRUE)
package_dir <- normalizePath(args[[3L]],mustWork=TRUE)
source(file.path(root,"qualification/a3-pilot/REFERENCE.R"))
library(SimLang,lib.loc=package_dir)
ns <- asNamespace("SimLang")
f <- function(name)get(name,ns)
hash <- f("sl_w1e4_hash")
sha <- function(path)digest::digest(file=path,algo="sha256",serialize=FALSE)
put <- function(x,name)saveRDS(x,file.path(out,name))
tab <- function(x,name,append=FALSE){
    path <- file.path(out,name)
    write.table(x,path,sep="\t",row.names=FALSE,quote=FALSE,append=append&&file.exists(path),
        col.names=!append||!file.exists(path),na="")
}
trace_call <- function(name,tracer=NULL,exit=NULL)
    suppressMessages(trace(name,tracer=tracer,exit=exit,where=ns,print=FALSE))
guard_forbid <- function(names)
    for(name in names)trace_call(name,quote(stop("Work is outside the registered A3 budget",call.=FALSE)))
guard_remove <- function(names)for(name in names)suppressMessages(untrace(name,where=ns))

manifest <- "90aa13eb184a5c50eff1d01f099556605bd419519426534991af31cdeea74a9a"
tar_sha <- "22d6a4db5bd3ec71007239de6a254dce42680ea35c55257d4fc58c977960f916"
source_sha <- "23b43775af5b72f029ba8fa7fd69968d8c20ad0321789dccad6a4b1651372443"
plan_id <- "f26ecc5329b53d345561c1231ce680028a28bf935780da4022d74579be82e496"
allocation_sha <- "18af4f1a7b33307d76a16e1649b04b3335b3051d3f03a0400c257e3e3dc3dbd4"
linux <- identical(Sys.info()[["sysname"]],"Linux")
static_only <- identical(Sys.getenv("A3_STATIC_ONLY"),"yes")
check(linux||static_only)
check(!linux||identical(R.version$platform,"x86_64-pc-linux-gnu"))
check(as.character(getRversion())=="4.5.2"&&as.character(packageVersion("SimLang"))=="0.0.0.9210"&&
    as.character(packageVersion("digest"))=="0.6.39")
check(identical(sha(f("sl_installed_manifest")()),manifest))
check(identical(sha(file.path(out,"SimLang_0.0.0.9210.tar.gz")),tar_sha))
native_path <- file.path(root,"qualification/a3-r1/A3_RegressionAndCountModel.siml")
check(identical(sha(native_path),source_sha))
native <- sl_read(native_path)
proof_path <- file.path(out,"Q4-prospective-proof.rds")
check(sha(proof_path)=="def9621ce94207c79a129a6a9e2c8d8f6c64a607abf5e128cd0037a75d0059b4")
retained <- readRDS(proof_path)
gate <- read.delim(file.path(root,"qualification/a3-pilot/retained-gate.tsv"),check.names=FALSE)
check(sum(gate$native_fit_calls[gate$scope=="Q2"],na.rm=TRUE)==10&&
    sum(gate$independent_fits[gate$scope=="Q2"],na.rm=TRUE)==8&&
    sum(gate$scope=="Q2")==6L)
check(gate$assertions[gate$scope=="Q5"]==159L)
check(length(grep("A3-R1 Q4 PASS; 143 assertions",readLines(file.path(out,"Q4-native.log")),fixed=TRUE))==1L)
resources <- retained$plan$identity$resources$limits
check(identical(unlist(resources),c(max_scenarios=8,max_units=32,max_streams=32,max_elements_per_unit=80,
    max_observations=960,max_elements=1920,max_primitives=1440,max_methods=64,max_shared=0,
    max_fits=64,max_attempts=1,reserve_units=0)))
shape <- c(attempts=32,draws=32,responses=960,coordinates=1920,primitives=1440,methods=64,boundary=64,host_fits=64)
tab(data.frame(category=c(names(shape),"independent_fits","retries","replacements","native_replays"),
    maximum=c(unname(shape),64,0,0,0),basis=c(rep("adopted plan and owner authorization",length(shape)),
        "one independent optimizer call for each valid retained fit, separately metered",
        rep("fixed first-attempt ledger",3L))),"registered-budget.tsv")
forbidden <- c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_step",
    "sl_rc2_fit_from_state_local","sl_regression_host_local")
guard_forbid(forbidden)
life <- f("sl_rc2_lifecycle_local")(native,"a3-regression","r1",resources=resources)
ctx <- life$context
plan <- ctx$plan
h <- plan$identity
check(identical(retained$plan$plan_id,plan_id)&&identical(hash(retained$plan$identity),plan_id)&&
    identical(hash(h$allocation),allocation_sha)&&identical(h$source_sha256,source_sha)&&
    identical(h$software_manifest_sha256,manifest))
if(linux)check(identical(plan,retained$plan))else{
    a <- h
    b <- retained$plan$identity
    a[c("environment","trusted_adapters")] <- b[c("environment","trusted_adapters")] <- NULL
    check(identical(a,b))
}
check(h$declared_units==32L&&h$declared_streams==32L&&h$config$capacity==32L&&h$config$seed==20260303L&&
    !plan$dispatch_authorized&&!plan$scientific_admission&&length(h$scenario_order)==8L&&
    length(h$methods)==2L&&length(h$evaluations)==16L&&h$replication$replicates==4L&&
    h$resources$roster$max_events==64&&
    identical(unlist(h$resources$declared_work),c(observations=960,elements=1920,primitives=1440,
        methods=64,shared=0,fits=64)))
samplers <- f("sl_rc2_sampler_profiles")(rows=TRUE)
check(identical(samplers$IndependentRows$algorithm,"ordered-selected-rows-v1")&&
    identical(samplers$Normal$algorithm,"normal-box-muller-represented-v1")&&
    identical(samplers$Poisson$algorithm,"poisson-inverse-cdf-v1"))
tokens <- f("sl_5a_check")(h$allocation)
check(length(tokens)==32L&&!anyDuplicated(tokens))
scenarios <- do.call(rbind,lapply(h$blocks,function(b){
    a <- scenario(b)
    k <- if(a$family=="Normal")2L else 1L
    check(identical(b$streams$y$law,"IndependentRows")&&identical(b$streams$y$row_family,a$family)&&
        b$streams$y$response_rows==a$n&&b$streams$y$primitive_bound==a$n*k&&b$replications==4L)
    data.frame(scenario=b$scenario,family=a$family,n=a$n,beta0=a$beta[[1L]],beta1=a$beta[[2L]],
        responses=4L*a$n,primitives=4L*a$n*k)
}))
check(sum(scenarios$responses)==960&&sum(scenarios$primitives)==1440&&
    nrow(unique(scenarios[c("family","n","beta1")]))==8L)
check(length(retained$witnesses)==4L&&sum(lengths(retained$witnesses))==8L)
if(linux)for(sid in h$scenario_order){
    methods <- ctx$verified$scenarios[[sid]]$methods
    proofs <- lapply(methods,function(m)
        f("sl_rc3_affine_model_local")(ctx,sid,m$ports$point$role$qualifiers$port))
    if(h$blocks[[sid]]$streams$y$row_family=="Normal")check(identical(proofs,retained$witnesses[[sid]]))
    else check(all(vapply(proofs,is.null,logical(1))))
}
label <- "a3-regression-and-count"
public <- list(native,NULL,NULL,"a3-regression","r1","common_probability",paste0("results/",label),label)
bound <- do.call(sl_bind_requests,c(public,list(resources=resources)))
check(identical(bound$status,"RequestsBound")&&!bound$filesystem_action&&!bound$request$dispatch_authorized&&
    identical(bound$request$plan_id,plan$plan_id))
tab(scenarios,"prospective-roster.tsv")
put(list(plan=plan, header=life$header, witness=retained$witnesses, request=bound$request,
    plan_id=plan_id, allocation_sha256=allocation_sha, manifest_sha256=manifest,
    source_sha256=source_sha, tarball_sha256=tar_sha),"pilot-identities.rds")
cat("A3 PREDISPATCH PASS: adopted exact plan, allocation, sampler profiles, retained Q4 and Q2 accounting. Zero scientific work.\n")
if(static_only)quit(save="no")
guard_remove(forbidden)

ledger <- file.path(out,"ledger")
seal_store <- file.path(out,"checkpoints")
hashdir <- function(path) {
    p <- list.files(path,full.names=TRUE,recursive=TRUE)
    setNames(vapply(p,sha,character(1)),substring(p,nchar(path)+2L))
}
bytes <- function(path)sum(file.size(list.files(path,full.names=TRUE,recursive=TRUE)))
milestone <- function(stage,expr){
    start <- proc.time()
    on.exit({
        t <- proc.time()-start
        rss <- grep("^Vm(RSS|HWM):",readLines("/proc/self/status"),value=TRUE)
        tab(data.frame(stage,elapsed=t[["elapsed"]],user=t[["user.self"]],system=t[["sys.self"]],
            RSS_kib=as.integer(sub(".*?([0-9]+) kB.*","\\1",rss[startsWith(rss,"VmRSS")][1L])),
            peak_RSS_kib=as.integer(sub(".*?([0-9]+) kB.*","\\1",rss[startsWith(rss,"VmHWM")][1L])),
            events=length(list.files(ledger,pattern="^e-[0-9]{6}[.]rds$")),ledger_bytes=bytes(ledger),
            checkpoint_bytes=bytes(seal_store)),"resources.tsv",TRUE)
    })
    cat(format(Sys.time(),tz="UTC",usetz=TRUE),stage,"\n")
    flush.console()
    force(expr)
}

stop_now <- function(stage,detail){
    put(list(stage=stage,slot=meter$slot,detail=detail,spent=meter$used),"unexpected-outcome.rds")
    cat("A3 IMMEDIATE STOP",stage,"slot",meter$slot,"\n")
    stop(stage,call.=FALSE)
}
meter <- new.env(parent=emptyenv())
meter$used <- setNames(numeric(length(shape)),names(shape))
meter$limit <- meter$used
meter$slot <- -1L
meter$observation <- NULL
bump <- function(field,n=1L){
    proposed <- meter$used[[field]]+n
    if(proposed>meter$limit[[field]]||proposed>shape[[field]])stop_now("work cap",list(field=field,n=n))
    meter$used[[field]] <- proposed
}
starts <- stream_initial(20260303,32L)

trace_call("sl_5b_step",quote(bump("primitives")))
trace_call("sl_rc2_sample_local",quote({
    b <- h$blocks[[stream$record$request$address$scenario]]$streams$y
    d <- D$payload$rc2
    if(!identical(D$type$law,"IndependentRows")||!identical(d$family,b$row_family)||
        count!=1L||d$steps!=b$primitive_bound||length(d$rows)!=b$response_rows)
        stop_now("sampler binding",list(type=D$type,stream=stream))
    bump("draws")
    bump("responses",b$response_rows)
    bump("coordinates",b$response_rows*2L)
}))
trace_call("sl_rc2_generator_local",exit=quote({
    ans <- returnValue()
    validation <- tryCatch(check_observation(ans,task,plan,starts,task$slot),error=identity)
    if(inherits(validation,"error"))stop_now("observations",list(condition=conditionMessage(validation),receipt=ans))
    meter$observation <- validation
    put(validation,sprintf("observed-%02d.rds",task$slot))
}))
trace_call("sl_m1_realize_method_local",quote(bump("methods")),exit=quote({
    answer <- returnValue()
    expected <- exists_finite(meter$observation$scenario,meter$observation$y,method_name(key)=="Full")
    status <- if(expected)"Available"else"Unavailable"
    if(!identical(names(answer$outputs),c("point","se"))||
        any(vapply(answer$outputs,function(z)!identical(z$record$status,status),logical(1L))))
        stop_now("method output",answer)
}))
trace_call("sl_regression_host_local",quote(bump("host_fits")))
trace_call("sl_rc2_fit_from_state_local",quote(bump("boundary")),exit=quote({
    result <- returnValue()
    fit <- result$record$fit
    full <- method_name(key)=="Full"
    reference <- analytic(meter$observation$scenario,meter$observation$y,full)
    expected <- !is.null(reference)
    if(!identical(fit$host_attempted,expected)||!identical(fit$status,
            if(expected)"Available"else"TerminalScientificFailure")||
        (!expected&&!identical(fit$reason,"poisson_finite_mle_nonexistent")))
        stop_now("statistical fit",result)
    if(expected){
        result_check <- tryCatch({
            near(decode(fit$coefficient_bits),reference$point,2e-8,"coefficients and closed-form solution")
            near(decode(fit$se_bits),reference$se,2e-8,"statistical SE and closed-form information")
        },error=identity)
        if(inherits(result_check,"error"))stop_now("reference comparison",list(result=result,reference=reference,
            condition=conditionMessage(result_check)))
    }
}))
guard_forbid(c("sl_w3d3_fit_local"))

execute <- function(slot) {
    check(is.null(meter$observation))
    meter$slot <- slot
    on.exit({meter$observation <- NULL})
    bump("attempts")
    unit <- f("sl_rc2_unit_local")(ctx,slot)
    r <- unit$record
    if(!identical(r$status,"Recorded")||length(r$methods)!=2L)stop_now("unit",unit)
    for(m in r$methods){
        expected <- exists_finite(meter$observation$scenario,meter$observation$y,method_name(m$invocation)=="Full")
        if(!identical(m$admission$point$status,if(expected)"Admitted"else"TerminalScientificFailure")||
            !identical(m$admission$se$status,if(expected)"Admitted"else"Withheld"))
            stop_now("scientific admission",unit)
    }
    unit
}

check_report <- function(view,completed) {
    check(identical(view$identity$plan_id,plan_id)&&identical(view$identity$source_sha256,source_sha)&&
        length(view$rows)==8L)
    for(i in seq_len(completed/4L)){
        row <- view$rows[[i]]
        check(identical(row$scenario,h$scenario_order[[i]]))
        gaussian <- h$blocks[[row$scenario]]$streams$y$row_family=="Normal"
        for(name in names(row$cells)){
            cell <- row$cells[[name]]
            status <- if(endsWith(name,"Failure"))"Available"else
                if(!gaussian)"Withheld"else if(endsWith(name,"MCSE"))"ModelBasedMCSEAvailable"else"Available"
            if(!identical(cell$status,status)||!identical(cell$denominator,if(status=="Withheld")NULL else 4L))
                stop_now("scientific report",list(scenario=row$scenario,cell=name,expected=status,actual=cell))
        }
    }
}
dispatch <- function() {
    on.exit({
        put(as.list(meter$used),"final-native-meter.rds")
        cat("A3 NATIVE WORK",paste(names(meter$used),meter$used,sep="=",collapse=" "), "\n")
    })
    check(!file.exists(ledger)&&dir.create(seal_store))
    state <- milestone("initialize empty ledger",f("sl_c5_event_start_local")(ledger,life$header))
    initial_seed <- get0(".Random.seed",.GlobalEnv,inherits=FALSE)
    initial_kind <- RNGkind()
    expected_fits <- 0L
    for(batch in seq_len(8L)){
        begin <- 4L*(batch-1L)
        end <- begin+4L
        b <- h$blocks[[batch]]$streams$y
        check(is.null(state$active)&&state$sequence==2L*begin&&bytes(ledger)<=32*1024^2&&
            identical(which(state$status=="Recorded"),seq_len(begin)))
        prev <- meter$used
        meter$limit <- prev+c(attempts=4,draws=4,responses=4*b$response_rows,coordinates=8*b$response_rows,
            primitives=4*b$primitive_bound,methods=8,boundary=8,host_fits=8)
        meter$limit <- pmin(meter$limit,shape)
        state <- milestone(paste("dispatch slots",begin,"through",end-1L),
            f("sl_c5_event_run_local")(ledger,plan,state,seq.int(begin,end-1L),FALSE,life$validator,execute))
        spent <- meter$used-prev
        tab(data.frame(batch,slots=paste(begin,end-1L,sep=".."),as.list(spent),recorded=sum(state$status=="Recorded"),
            interruptions=sum(state$status=="Interrupted"),retries=0,replacements=0,native_replays=0),
            "batches.tsv",TRUE)
        if(!identical(which(state$status=="Recorded"),seq_len(end))||state$sequence!=2L*end)
            stop_now("incomplete batch",list(status=state$status,sequence=state$sequence,tip=state$tip))
        completed <- state$terminal[seq.int(begin+1L,end)]
        expected_fits <- expected_fits+sum(vapply(completed,function(r){
            sum(vapply(r$record$methods,function(m)isTRUE(m$adapter_fits$fit$record$fit$host_attempted),logical(1)))
        },integer(1)))
        limit <- c(attempts=4,draws=4,responses=4*b$response_rows,coordinates=8*b$response_rows,
            primitives=4*b$primitive_bound,methods=8,boundary=8)
        check(identical(spent[names(limit)],limit)&&meter$used[["host_fits"]]==expected_fits)
        folder <- file.path(seal_store,sprintf("%02d",end))
        check(dir.create(folder))
        anchor <- milestone(paste("seal prefix",end),f("sl_rc4_snapshot_local")(life,folder,"seal",ledger,NULL,NULL))
        put(anchor,sprintf("anchor-%02d.rds",end))
        checkpoint <- file.path(folder,paste0(label,".rds"))
        check(identical(sha(checkpoint),anchor$sha256))
        view <- readRDS(checkpoint)$report
        tab(data.frame(batch,end,events=state$sequence,ledger_bytes=bytes(ledger),
            checkpoint_bytes=file.info(checkpoint)$size,sha256=anchor$sha256,
            snapshot_id=anchor$snapshot_id),"checkpoint-accounting.tsv",TRUE)
        if(batch==1L){
            new <- file.path(out,"continued-ledger")
            recovered <- milestone("continue first checkpoint",f("sl_rc4_snapshot_local")(life,folder,"continue",new,anchor,NULL))
            check(identical(view,recovered)&&identical(hashdir(ledger),hashdir(new)))
            ledger <<- new
        }
        check_report(view,end)
    }
    check(identical(get0(".Random.seed",.GlobalEnv,inherits=FALSE),initial_seed)&&identical(RNGkind(),initial_kind)&&
        all(state$attempts==1L)&&meter$used[["primitives"]]==1440)
    guard_forbid(forbidden)
    recovered <- milestone("restore final checkpoint",f("sl_rc4_snapshot_local")(life,folder,"restore",NULL,anchor,NULL))
    check(identical(view,recovered)&&identical(state$tip,view$identity$prefix_tip))
    put(state,"final-state.rds")
    put(view,"final-report.rds")
    exported <- file.path(out,"scientific-report-export.rds")
    a <- milestone("publish report",do.call(sl_export_report,c(public,list(export_path=exported,action="publish",
        path=ledger,resources=resources))))
    v <- milestone("verify report",do.call(sl_export_report,c(public,list(export_path=exported,action="verify",
        path=ledger,resources=resources,anchor=a))))
    check(isTRUE(v$verified)&&identical(v$anchor,a))
    put(a,"report-export-anchor.rds")
    put(v,"report-export-verification.rds")
    cat("A3 NATIVE EXECUTION PASS: one plan, 32 completed units, 64 events, eight checkpoints and verified report export.\n")
}
dispatch()
