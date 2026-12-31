source(file.path(commandArgs(TRUE)[[1L]],"qualification/a2-r1/helpers.R"))
for(n in c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local",
    "sl_rc1_shared_realize_local","sl_m1_realize_method_local","sl_5b_step","sl_rc2_fit_from_state_local"))
    suppressMessages(trace(n,where=ns,print=FALSE,tracer=quote(stop("scientific execution prohibited during retained verification"))))
check(Sys.info()[["sysname"]]=="Linux"&&as.character(getRversion())=="4.5.2")
check(as.character(packageVersion("SimLang"))=="0.0.0.9208")
hash_file <- function(p)digest::digest(file=p,algo="sha256",serialize=FALSE)
check(identical(hash_file(f("sl_installed_manifest")()),Sys.getenv("CANDIDATE_MANIFEST")))
source <- sl_read(file.path(fixtures,"StructuredDeterministicCustody.siml"))
resources <- policy(2,8,16,40,0,6,24,8)
entry <- list(source,NULL,NULL,"a2r1-custody","r1","common_probability",
    "results/a2-r1-custody","a2-r1-custody")
ledger <- normalizePath("recorded-ledger",mustWork=TRUE)
original_files <- sort(list.files(ledger),method="radix")
original_hashes <- vapply(file.path(ledger,original_files),hash_file,character(1),USE.NAMES=FALSE)
lifecycle <- f("sl_rc2_lifecycle_local")(source,"a2r1-custody","r1",resources=resources)
ctx <- lifecycle$context
check(identical(readRDS(file.path(ledger,"header.rds")),lifecycle$header))
old <- normalizePath("retained-failed",mustWork=TRUE)
refuse(do.call(sl_execute,c(entry,list(path=old,action="restore",resources=resources))),"LEDGER_HEADER")
restored <- do.call(sl_execute,c(entry,list(path=ledger,action="restore",resources=resources)))
check(identical(restored$status,"CompleteRecorded")&&restored$recorded==8L&&restored$attempts==8L)
s <- restored$state
check(identical(s$sequence,16L)&&all(s$status=="Recorded")&&all(s$attempts==1L))
check(length(original_files)==17L)
meters <- read.delim("recorded-attempt-meters.tsv")
check(identical(as.integer(meters[1,c("samples","observations","elements","shared","methods")]),
    c(8L,16L,40L,8L,24L)))

rows <- list()
methods <- list()
refs <- list()
for(i in 0:7){
    task <- f("sl_rc2_task_local")(ctx$plan,i)
    receipt <- s$terminal[[i+1L]]
    check(isTRUE(f("sl_rc2_receipt_check_local")(ctx,i,receipt)))
    r <- receipt$record
    check(identical(r$unit,task$unit)&&identical(r$slot,i)&&identical(r$plan_id,ctx$plan$plan_id))
    x <- r$observation$record$observed$X
    sample <- r$observation$record$records$X$sample
    shape <- f("sl_c4_shape")(x$outcome$type)
    q <- shape[[2L]]
    check(identical(shape,c(2L,q))&&q%in%2:3&&sample$count==2L&&sample$primitive_steps==0L)
    check(identical(sample$algorithm,"vector-point-mass-exact-v1"))
    near(value(x),rep(1,2*q),tol=0)
    means <- colMeans(matrix(value(x),2L,q,byrow=TRUE))
    expected <- list(SampleMean=means,Uniform=.8*means,Coordinate=c(.8*means[1L],means[-1L]))
    check(length(r$shared)==1L&&length(r$methods)==3L)
    shared <- r$shared[[1L]]
    port <- shared$record$ports$average
    check(identical(shared$record$unit,r$unit)&&identical(shared$record$observation_sha256,r$observation$sha256))
    check(identical(port$result$status,"Unavailable")&&
        identical(port$result$outcome$reasons[[1L]],list(code="RC1_SHARED_DIAGNOSTIC",detail="REPRESENTATION")))
    key <- f("sl_w1e4_hash")(r$unit)
    rows[[i+1L]] <- data.frame(slot=i,unit_sha256=key,scenario=r$unit$scenario,replicate=r$unit$replicate,
        width=q,observations=shape[[1L]],primitive_transitions=sample$primitive_steps,
        shared_status=port$result$status,shared_diagnostic=port$result$outcome$reasons[[1L]]$detail,
        receipt_sha256=receipt$sha256)
    for(m in r$methods){
        method <- names(expected)[endsWith(m$invocation$id,names(expected))]
        check(length(method)==1L)
        output <- m$outputs$point
        link <- m$shared_inputs$statistic
        check(identical(link$port,port$port)&&identical(link$producer_sha256,shared$sha256)&&
            identical(link$result_sha256,port$result_sha256))
        check(identical(m$admission$point$status,"Withheld")&&identical(output$record$status,"Unavailable")&&
            length(m$adapter_fits)==0L)
        methods[[length(methods)+1L]] <- data.frame(slot=i,unit_sha256=key,method=method,
            result_status=output$record$status,admission=m$admission$point$status,
            output_sha256=output$sha256)
        refs[[length(refs)+1L]] <- data.frame(slot=i,width=q,method=method,coordinate=seq_len(q),
            independently_expected=expected[[method]],admitted_observed=NA_real_)
    }
}
unit_table <- do.call(rbind,rows)
check(!anyDuplicated(unit_table$unit_sha256)&&identical(sort(unit_table$width),rep(2:3,each=4L)))
check(length(methods)==24L&&sum(unit_table$observations)==16L&&sum(unit_table$width*unit_table$observations)==40L)
save_table(unit_table,"terminal-units.tsv")
save_table(do.call(rbind,methods),"withheld-method-receipts.tsv")
save_table(do.call(rbind,refs),"independent-estimator-references.tsv")

# Diagnose the scalar validation failure with the actual verified premise.
# Both calls below are static dimension checks and produce no scientific result.
reg <- ctx$verified$ir$rho
design <- f("sl_reg_get")(reg,ctx$verified$ir$B$D[[1L]],"design")$payload
diagnostic_rows <- lapply(ctx$plan$identity$scenario_order,function(sid){
    raw <- design$assignments[[sid]]$n
    from_literal <- f("sl_b_scalar")(raw$literal)
    check(!identical(raw$exact,from_literal$exact)&&
        identical(f("sl_i3_canonical")(from_literal$exact),f("sl_i3_canonical")(raw$exact)))
    expression <- list(tag="name",name="n")
    domain <- design$types$n$domain
    refuse(f("sl_b_dimension")(expression,list(n=f("sl_b_dim_binding")(domain,raw,TRUE))),"REPRESENTATION")
    control <- f("sl_b_dimension")(expression,list(n=f("sl_b_dim_binding")(domain,from_literal,TRUE)))
    check(identical(control$status,"satisfied")&&identical(control$value,2L))
    data.frame(scenario=sid,literal=raw$literal,cached_exact_keys=paste(names(raw$exact),collapse=","),
        reconstructed_keys=paste(names(from_literal$exact),collapse=","),
        diagnostic="REPRESENTATION",reconstructed_control_extent=control$value)
})
save_table(do.call(rbind,diagnostic_rows),"shared-diagnostic-reproduction.tsv")
view <- do.call(sl_report,c(entry,list(path=ledger,resources=resources)))
check(length(view$rows)==2L)
metric_status <- list()
metric_refs <- list()
for(r in view$rows){
    q <- unique(unit_table$width[unit_table$scenario==r$scenario])
    check(r$declared==4L&&r$attempts==4L&&length(q)==1L&&length(r$cells)==24L)
    for(n in names(r$cells)){
        cell <- r$cells[[n]]
        check(identical(cell$status,"Withheld")&&is.null(cell$value)&&is.null(cell$denominator))
        metric_status[[length(metric_status)+1L]] <- data.frame(scenario=r$scenario,width=q,metric=n,
            status=cell$status,reason=cell$reason)
    }
    ones <- rep(1,q)
    errors <- list(Mean=ones-1,Uniform=.8*ones-1,Coordinate=c(.8,ones[-1L])-1)
    add_ref <- function(metric,values){
        metric_refs[[length(metric_refs)+1L]] <<- data.frame(scenario=r$scenario,width=q,metric=metric,
            index=seq_along(values),independently_expected=as.double(values),admitted_observed=NA_real_)
    }
    for(n in names(errors)){
        e <- errors[[n]]
        add_ref(paste0(n,"Bias"),e)
        add_ref(paste0(n,"MSE"),outer(e,e))
        add_ref(paste0(n,"QuadraticRisk"),sum(e*e))
        add_ref(paste0(n,"RMSE"),sqrt(sum(e*e)))
    }
    add_ref("UniformMinusMean",errors$Uniform-errors$Mean)
    add_ref("CoordinateMinusMean",errors$Coordinate-errors$Mean)
    add_ref("CoordinateMinusUniform",errors$Coordinate-errors$Uniform)
}
save_table(do.call(rbind,metric_status),"withheld-report-cells.tsv")
save_table(do.call(rbind,metric_refs),"independent-report-references.tsv")

bad <- s$terminal[[1L]]
k <- names(bad$record$methods)[[1L]]
bad$record$methods[[k]]$shared_inputs$statistic$port$output <- "wrong_but_equal"
bad$sha256 <- f("sl_w1e4_hash")(bad$record)
refuse(lifecycle$validator(bad,ctx$plan,0L),"RC1_SHARED_CUSTODY")
bad <- s$terminal[[1L]]
bad$record$observation$record$observed$X$outcome$payload$shape[[2L]] <- 4L
bad$record$observation$sha256 <- f("sl_w1e4_hash")(bad$record$observation$record)
bad$sha256 <- f("sl_w1e4_hash")(bad$record)
refuse(lifecycle$validator(bad,ctx$plan,0L),"RC2_OBSERVATION_CUSTODY")
seal_dir <- file.path(out,"retained-seal")
dir.create(seal_dir)
snapshot <- function(action,...)do.call(sl_snapshot,c(entry,list(seal_store=seal_dir,resources=resources,action=action,...)))
anchor <- snapshot("seal",path=ledger)
check(identical(snapshot("restore",anchor=anchor),view))
continued <- file.path(out,"retained-continuation")
check(identical(snapshot("continue",anchor=anchor,path=continued),view))
check(identical(sort(list.files(continued),method="radix"),original_files)&&
    identical(vapply(file.path(continued,original_files),hash_file,character(1),USE.NAMES=FALSE),original_hashes))
bad <- anchor
bad$sha256 <- strrep("0",64L)
refuse(snapshot("restore",anchor=bad),"SEAL_DIGEST")
export <- file.path(out,"withheld-report.rds")
ea <- do.call(sl_export_report,c(entry,list(export_path=export,action="publish",path=ledger,resources=resources)))
ea_check <- do.call(sl_export_report,c(entry,list(export_path=export,action="verify",path=ledger,resources=resources,anchor=ea)))
check(isTRUE(ea_check$verified)&&identical(ea_check$anchor,ea))
check(identical(vapply(file.path(ledger,original_files),hash_file,character(1),USE.NAMES=FALSE),original_hashes))
saveRDS(list(plan=ctx$plan,receipt=s$terminal,report=view,seal=anchor,export=ea),file.path(out,"RETAINED_CUSTODY.rds"))
save_table(data.frame(events=s$sequence,terminal_units=sum(s$status=="Recorded"),admitted_methods=0L,
    ledger_bytes=sum(file.size(file.path(ledger,original_files))),
    seal_bytes=sum(file.size(list.files(seal_dir,full.names=TRUE))),
    export_bytes=file.size(export),additional_attempts=0L,primitive_transitions=0L,fits=0L,
    lifecycle_checks="restoration, mutation refusals, byte-identical continuation, export verification"),
    "retained-custody-checks.tsv")
save_table(data.frame(phase=c("original interrupted","corrected terminal","aggregate"),
    attempts=c(1,8,9),terminal_units=c(0,8,8),admitted_scientific_units=0L,
    vector_observations=c(2,16,18),coordinates=c(6,40,46),shared_invocations=c(1,8,9),
    method_invocations=c(0,24,24),admitted_method_outputs=0L,primitive_transitions=0L,fits=0L),
    "aggregate-accounting.tsv")
done("retained receipts and unavailable-result custody")
