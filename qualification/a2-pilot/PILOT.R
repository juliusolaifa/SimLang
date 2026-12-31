args <- commandArgs(TRUE)
stopifnot(length(args)==4L)
phase <- args[[1L]]
out <- normalizePath(args[[2L]],mustWork=TRUE)
library(SimLang,lib.loc=normalizePath(args[[3L]],mustWork=TRUE))
ns <- asNamespace("SimLang")
f <- function(name) get(name,ns)
sha <- function(file) digest::digest(file=file,algo="sha256",serialize=FALSE)
read <- function(name) readRDS(file.path(out,name))
save <- function(x,name) saveRDS(x,file.path(out,name))
manifest <- "fb895da30bfdf01fab3e0f09899f744aafa7952439d8ca4432be04f19ef24894"
source_sha <- "23804451a8667649fb10ccece501db1eac8ab760803b692342d430bfa7f928ca"
plan_id <- "e064fc3a4251017c736386c3963241ae49c2151b49c3a6c148bbd051bbf53822"
allocation_sha <- "e799786dbe96449927b7c8e68c00cd54b84fd7b6bda05c6480b307a35a37641c"
tar_sha <- "399d968c802ef615f21f903e67a38d3167e080ee3f59896a244e496f8907ef12"
linux <- identical(Sys.info()[["sysname"]],"Linux")
stopifnot(as.character(packageVersion("SimLang"))=="0.0.0.9209",
    as.character(getRversion())=="4.5.2",as.character(packageVersion("digest"))=="0.6.39",
    linux||identical(phase,"static-review"),
    !linux||identical(R.version$platform,"x86_64-pc-linux-gnu"),
    identical(sha(f("sl_installed_manifest")()),manifest),
    identical(sha(args[[4L]]),source_sha),identical(sha(file.path(out,"SimLang_0.0.0.9209.tar.gz")),tar_sha))
native <- sl_read(args[[4L]])
receipt <- read("STATIC_RECEIPTS.rds")
plan <- receipt$A2_PROSPECTIVE$contract
h <- plan$identity
resources <- read("A2_REQUESTED_RESOURCE_ENVELOPE.rds")
cap <- c(attempts=32,draws=32,observations=1120,elements=2800,primitives=5600,shared=32,methods=96)
stopifnot(identical(plan_id,plan$plan_id),identical(f("sl_w1e4_hash")(h),plan_id),
    identical(f("sl_w1e4_hash")(h$allocation),allocation_sha),
    identical(h$software_manifest_sha256,manifest),identical(h$source_sha256,source_sha),
    identical(h$resources$limits,resources),h$config$seed==20260302L,h$config$capacity==32L,
    !plan$dispatch_authorized,!plan$scientific_admission,h$declared_units==32L,h$declared_streams==32L,
    h$replication$replicates==4L,identical(h$replication$policy,"fixed"),
    length(h$scenario_order)==8L,length(h$methods)==3L,length(h$evaluations)==24L,
    identical(unlist(h$resources$declared_work),c(observations=1120,elements=2800,primitives=5600,
        methods=96,shared=32,fits=0)),h$resources$roster$max_events==64)
label <- "a2-multivariate-estimator-comparison"
public <- list(native,NULL,NULL,"a2-multivariate","r1","common_probability",paste0("results/",label),label)
ledger <- file.path(out,"ledger")
run <- function(action,...)do.call(sl_execute,c(public,list(path=ledger,resources=resources,action=action,...)))
seal <- function(directory,action,...)do.call(sl_snapshot,c(public,list(seal_store=directory,resources=resources,action=action,...)))
report <- function()do.call(sl_report,c(public,list(path=ledger,resources=resources)))
tab <- function(x,name,append=FALSE) {
    file <- file.path(out,name)
    write.table(x,file,sep="\t",quote=FALSE,row.names=FALSE,append=append&&file.exists(file),
        col.names=!append||!file.exists(file))
}
info <- function(path) {
    files <- list.files(path,all.files=TRUE,no..=TRUE,full.names=TRUE)
    sizes <- file.info(files)$size
    stopifnot(all(is.finite(sizes)))
    c(events=sum(grepl("^e-[0-9]{6}[.]rds$",basename(files))),bytes=sum(sizes))
}
rss <- function(field) {
    if(!linux)return(NA_integer_)
    row <- grep(paste0("^",field,":"),readLines("/proc/self/status",warn=FALSE),value=TRUE)
    as.integer(sub(".*?([0-9]+) kB.*","\\1",row))
}
timed <- function(stage,expr) {
    cat(format(Sys.time(),tz="UTC",usetz=TRUE),stage,"\n")
    flush.console()
    start <- proc.time()
    on.exit({
        delta <- proc.time()-start
        s <- info(ledger)
        tab(data.frame(phase,stage,elapsed_s=delta[["elapsed"]],cpu_user_s=delta[["user.self"]],
            cpu_system_s=delta[["sys.self"]],rss_kib=rss("VmRSS"),peak_rss_kib=rss("VmHWM"),
            events=s[["events"]],ledger_bytes=s[["bytes"]]),"measurements.tsv",append=TRUE)
    })
    force(expr)
}
check_state <- function(x,k) {
    s <- x$state
    stopifnot(identical(s$header$plan_id,plan_id),s$header$max_attempts==1L,
        x$declared==32L,x$attempts==k,x$recorded==k,s$sequence==2L*k,is.null(s$active),
        !length(s$orphans),identical(which(s$status=="Recorded"),seq_len(k)),info(ledger)[["events"]]==2L*k)
}
check_report <- function(view,k) {
    stopifnot(identical(view$identity$plan_id,plan_id),identical(view$identity$source_sha256,source_sha),
        length(view$rows)==8L,length(view$identity$request$columns)==24L)
    for(i in seq_along(view$rows)){
        row <- view$rows[[i]]
        stopifnot(identical(row$scenario,h$scenario_order[[i]]),row$declared==4L,
            identical(names(row$cells),view$identity$request$columns))
        complete <- i*4L<=k
        for(name in names(row$cells)){
            cell <- row$cells[[name]]
            expected <- if(!complete)"Withheld" else if(endsWith(name,"MCSE"))"ModelBasedMCSEAvailable" else "Available"
            if(!identical(cell$status,expected)||!identical(cell$denominator,if(complete)4L else NULL))
                stop("A2 report gate at prefix ",k," in scenario ",i," for ",name,
                    " received ",cell$status," / ",cell$reason,call.=FALSE)
        }
    }
}
if(phase%in%c("preflight","static-review")){
    stopifnot(!dir.exists(ledger))
    for(entry in c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_step","sl_rc2_fit_from_state_local"))
        suppressMessages(trace(entry,where=ns,print=FALSE,tracer=quote(stop("A2 preflight science forbidden"))))
    static <- read.delim(file.path(out,"STATIC_RESULTS.tsv"))
    base <- read.delim(file.path(dirname(args[[4L]]),"BASELINE_STATIC_RESULTS.tsv"))
    witnesses <- read.delim(file.path(out,"PROSPECTIVE_AFFINE_WITNESSES.tsv"))
    stopifnot(nrow(static)==37L,all(static$passed),identical(static$id,base$id),
        identical(static$id,names(receipt)),nrow(witnesses)==24L,
        !anyDuplicated(witnesses[c("scenario","method")]))
    ctx <- timed("reconstruct prospective plan",f("sl_rc2_lifecycle_local")(native,public[[4L]],public[[5L]],resources=resources)$context)
    if(linux) {
        stopifnot(identical(ctx$plan,plan))
    } else {
        # A local read-only review can check allocation and the scientific fields.
        # Linux is the sole dispatch environment and requires the full plan.
        local_identity <- ctx$plan$identity
        recorded_identity <- plan$identity
        local_identity[c("environment","trusted_adapters")] <- NULL
        recorded_identity[c("environment","trusted_adapters")] <- NULL
        stopifnot(identical(local_identity,recorded_identity))
    }
    tokens <- f("sl_5a_check")(h$allocation)
    stopifnot(length(tokens)==32L,!anyDuplicated(tokens))
    save(list(plan_id=plan_id,allocation_sha256=allocation_sha,source_sha256=source_sha,manifest_sha256=manifest,
        tarball_sha256=tar_sha,address_tokens=tokens),"preflight-identities.rds")
    sha_obj <- f("sl_w1e4_hash")
    get_port <- function(m)m$ports$point$role$qualifiers$port
    models <- setNames(lapply(h$scenario_order,function(sid){
        m <- lapply(ctx$verified$scenarios[[sid]]$methods,function(method){
            proof <- f("sl_rc3_affine_model_local")(ctx,sid,get_port(method))
            stopifnot(!is.null(proof),length(proof$shared)==1L)
            label <- sub("^.*[0-9]+:(SampleMean|Uniform|Coordinate)$","\\1",method$owner$id)
            row <- witnesses[witnesses$scenario==sid&witnesses$method==label,]
            stopifnot(nrow(row)==1L,identical(sha_obj(proof$basis),row$basis_sha256),
                identical(sha_obj(proof$slope),row$projection_sha256))
            list(method=label,proof=proof,basis_sha256=row$basis_sha256,projection_sha256=row$projection_sha256)
        })
        stopifnot(length(m)==3L)
        setNames(m,vapply(m,`[[`,character(1),"method"))
    }),h$scenario_order)
    save(models,"verified-affine-models.rds")
    requests <- timed("bind exact native execution and report requests",do.call(sl_bind_requests,c(public,list(resources=resources))))
    stopifnot(identical(requests$status,"RequestsBound"),!requests$filesystem_action,
        !requests$request$dispatch_authorized,identical(requests$request$plan_id,plan_id))
    save(requests,"bound-requests.rds")
    if(phase=="preflight"){
        check_state(timed("open empty ledger",run("start")),0L)
        empty <- timed("read empty report",report())
        check_report(empty,0L)
        save(empty,"empty-report.rds")
    }
    cat("A2 PREFLIGHT PASS: exact retained plan, allocation, 37 controls and 24 witnesses. Zero scientific units.\n")
    quit(save="no")
}

stopifnot(phase%in%c("first","last"),file.exists(file.path(out,"preflight-identities.rds")),
    file.exists(file.path(out,"empty-report.rds")))
meter <- new.env(parent=emptyenv())
meter$used <- setNames(numeric(length(cap)),names(cap))
meter$limit <- meter$used
meter$current_slot <- NA_integer_
meter$allowed_slots <- integer()
bump <- function(field,n=1L) {
    updated <- meter$used[[field]]+n
    if(updated>meter$limit[[field]])stop("A2 work limit for ",field,call.=FALSE)
    meter$used[[field]] <- updated
}
abort_evidence <- function(stage,result) {
    save(list(stage=stage,slot=meter$current_slot,result=result,meter=meter$used),"unexpected-result.rds")
    cat("A2 IMMEDIATE STOP",stage,"slot",meter$current_slot,"\n")
    stop(paste("A2 unexpected computational outcome at",stage),call.=FALSE)
}
trace_at <- function(name,tracer=NULL,exit=NULL)
    suppressMessages(trace(name,tracer=tracer,exit=exit,where=ns,print=FALSE))
trace_at("sl_rc2_unit_local",quote({
    stopifnot(identical(slot,meter$allowed_slots[[as.integer(meter$used[["attempts"]])+1L]]))
    meter$current_slot <- slot
    bump("attempts")
}))
trace_at("sl_rc2_generator_local",exit=quote({
    ans <- returnValue()
    if(!identical(ans$record$status,"Available"))abort_evidence("observation",ans)
}))
trace_at("sl_rc2_sample_local",quote({
    width <- D$payload$rc2$factor$order
    stopifnot(identical(D$type$law,"MVNormal"),width%in%2:3,D$payload$rc2$factor$rank==width,
        D$payload$rc2$steps==2L*width,identical(D$payload$rc2$profile$algorithm,"factor-mvnormal-box-muller-v1"))
    bump("draws")
    bump("observations",count)
    bump("elements",count*width)
}))
trace_at("sl_5b_step",quote(bump("primitives")))
trace_at("sl_rc1_shared_realize_local",quote(bump("shared")),quote({
    ans <- returnValue()
    if(length(ans)!=1L||!identical(ans[[1L]]$record$ports$average$result$status,"Available"))
        abort_evidence("shared",ans)
}))
trace_at("sl_m1_realize_method_local",quote(bump("methods")),quote({
    ans <- returnValue()
    if(length(ans$outputs)!=1L||!identical(ans$outputs$point$record$status,"Available"))
        abort_evidence("method",ans)
}))
trace_at("sl_m1_admit_method_local",exit=quote({
    ans <- returnValue()
    if(length(ans)!=1L||!identical(ans$point$status,"Admitted"))abort_evidence("admission",ans)
}))
trace_at("sl_rc2_fit_from_state_local",quote(stop("A2 fit forbidden")))

do_batches <- function(){
    seed <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
    kind <- RNGkind()
    for(batch in if(phase=="first")1:2 else 3:4){
        begin <- 8L*(batch-1L)
        end <- begin+8L
        slots <- seq.int(begin,end-1L)
        meter$allowed_slots <- c(meter$allowed_slots,slots)
        before <- info(ledger)
        stopifnot(before[["events"]]==2L*begin,before[["bytes"]]<=32*1024^2)
        if(begin>0L){
            anchor <- read(sprintf("anchor-%03d.rds",begin))
            prior <- file.path(out,sprintf("checkpoint-%03d",begin),paste0(label,".rds"))
            stopifnot(identical(sha(prior),anchor$sha256))
        }
        limits <- vapply(slots,function(slot){
            b <- h$blocks[[h$scenario_order[[slot%/%4L+1L]]]]$streams$X
            c(b$count,b$primitive_bound/2,b$primitive_bound)
        },numeric(3))
        old <- meter$used
        meter$limit <- old+c(attempts=8,draws=8,observations=sum(limits[1,]),
            elements=sum(limits[2,]),primitives=sum(limits[3,]),shared=8,methods=24)
        stopifnot(all(meter$limit<=cap))
        x <- timed(sprintf("dispatch %d through %d",begin,end-1L),run("run",slots=slots))
        spent <- meter$used-old
        tab(data.frame(batch,begin,end,as.list(spent),recorded_total=x$recorded,
            attempts_total=x$attempts,fit=0,retries=0,replacements=0,replays=0),
            "batch-accounting.tsv",append=TRUE)
        cat("A2 ACTUAL",paste(names(spent),spent,sep="=",collapse=" "),"\n")
        check_state(x,end)
        stopifnot(identical(meter$limit,meter$used))
        folder <- file.path(out,sprintf("checkpoint-%03d",end))
        stopifnot(dir.create(folder))
        anchor <- timed(sprintf("seal prefix %d",end),seal(folder,"seal",path=ledger))
        checkpoint <- file.path(folder,paste0(label,".rds"))
        stopifnot(identical(sha(checkpoint),anchor$sha256))
        save(anchor,sprintf("anchor-%03d.rds",end))
        snapshot <- readRDS(checkpoint)
        tab(data.frame(batch,recorded=end,events=length(snapshot$events)-1L,
            ledger_bytes=info(ledger)[["bytes"]],checkpoint_bytes=file.info(checkpoint)$size,
            sha256=anchor$sha256),"checkpoint-accounting.tsv",append=TRUE)
        check_report(snapshot$report,end)
        cat("A2 SEALED PREFIX",end,anchor$sha256,"\n")
        if(end==32L){
            restored <- timed("restore",seal(folder,"restore",anchor=anchor))
            stopifnot(identical(restored,snapshot$report))
            save(restored,"final-report.rds")
            continuation <- file.path(out,"restored-ledger")
            restored2 <- timed("continue from final seal",seal(folder,"continue",anchor=anchor,path=continuation))
            stopifnot(identical(restored2,restored))
            files <- list.files(ledger)
            stopifnot(identical(files,list.files(continuation)),
                identical(lapply(file.path(ledger,files),sha),lapply(file.path(continuation,files),sha)))
            export_file <- file.path(out,"public-report-export.rds")
            publish <- function(action,...)do.call(sl_export_report,c(public,list(export_path=export_file,
                action=action,seal_store=folder,snapshot_anchor=anchor,resources=resources,...)))
            published <- timed("publish",publish("publish"))
            verified <- timed("verify export",publish("verify",anchor=published))
            stopifnot(isTRUE(verified$verified),identical(verified$anchor,published),
                identical(sha(export_file),published$sha256))
            save(verified,"public-report-verification.rds")
        }
    }
    after <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
    stopifnot(identical(seed,after),identical(kind,RNGkind()))
}
tryCatch(do_batches(),finally={
    tab(as.data.frame(as.list(meter$used)),paste0("attempt-meters-",phase,".tsv"))
    cat("A2 RETAINED METERS",phase,paste(names(meter$used),meter$used,sep="=",collapse=" "),"\n")
})
cat("A2 DISPATCH PHASE PASS",phase,"\n")
