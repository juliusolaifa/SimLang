source(file.path(commandArgs(TRUE)[[1L]],"qualification/a4-r1-report/support.R"))
check(packageVersion("SimLang")=="0.0.0.9212")
fixtures_only <- identical(Sys.getenv("A4_R1_REPORT_FIXTURES_ONLY"),"1")
check(fixtures_only||identical(Sys.info()[["sysname"]],"Linux"))
call_export <- function(output_file,action,...)do.call(sl_export_report,c(public,
    list(export_path=output_file,action=action,resources=policy,...)))
check_typed_merge <- function(){
    merge <- f("sl_inf_report_cell_local")
    reducer <- f("sl_c4_interval_length_reduce")
    metadata <- list(operation="mean_interval_length",declared=2L,recorded=2L)
    x <- merge(metadata,reducer(c(1,3),2L,2L))
    check(list_fields_unique(x)&&x$value==2&&x$denominator==2L&&x$status=="Available")
    check(identical(names(x)[1:3],names(metadata))&&is.null(x$reason))
    check(identical(merge(list(status="Withheld"),list(value=NULL)),
        list(status="Withheld",value=NULL)))
    y <- merge(metadata,reducer(c(1,NA_real_),2L,2L))
    check(list_fields_unique(y)&&is.null(y$value)&&is.null(y$denominator)&&y$status=="Withheld")
    for(n in names(metadata)){
        bad <- metadata
        bad[[n]] <- "conflict"
        refuse(merge(bad,reducer(c(1,3),2L,2L)),"INFERENCE_REPORT_CONFLICT")
    }
    refuse(merge(c(metadata,list(recorded=2L)),list()),"INFERENCE_REPORT_FIELDS")
    refuse(merge(metadata,list(available=1L,available=1L)),"INFERENCE_REPORT_FIELDS")
    refuse(merge(metadata,list(unnamed=1L,2L)),"INFERENCE_REPORT_FIELDS")
    refuse(merge(metadata,setNames(list(1L),NA_character_)),"INFERENCE_REPORT_FIELDS")
    cat("A4-R1 C4 INFERENCE ASSEMBLY PASS.",assertions,"assertions. Available, withheld, malformed and conflicting metadata.\n")
}
project_retained <- function(){
    transport <- file.path(out,"origin-verified-report-input.rds")
    check(identical(sha(transport),readLines(file.path(out,"origin-verified-report-input.sha256"))))
    origin <- readRDS(transport)
    check(identical(origin$schema,"A4-R1-origin-validated-report-qualification-v1")&&
        identical(origin$origin_version,"0.0.0.9211")&&
        identical(origin$origin_manifest,"63cbc4455adc4874b1ca431616d39acba6631fc8b0adbaa3f8593c7beb137382")&&
        !identical(origin$origin_manifest,manifest))
    check(identical(origin$inventory,inventory())&&identical(origin$header,origin$state$header))
    check(identical(origin$context$plan$identity$software_manifest_sha256,origin$origin_manifest)&&
        identical(origin$context$plan$plan_id,origin$header$plan_id)&&
        identical(origin$original_report$snapshot_id,origin$anchor$snapshot_id))
    old <- origin$original_report
    # Report-only qualification projection. Origin custody completed under
    # its own package. Neither the old plan nor its validated state is
    # registered, imported, re-sealed or relabeled by the corrected package.
    new <- f("sl_m1_report_local")(list(context=origin$context,header=origin$header),origin$state)
    ids <- setdiff(names(old$identity),"rows_sha256")
    check(identical(new$identity[ids],old$identity[ids])&&
        identical(new$identity$rows_sha256,hash(new$rows))&&
        identical(new$snapshot_id,hash(new$identity))&&!identical(new$snapshot_id,old$snapshot_id))
    check(list_fields_unique(new)&&length(new$rows)==4L&&
        identical(new$identity$receipt_versions,lapply(origin$state$terminal,function(u)u$sha256)))
    rows <- lapply(seq_along(new$rows),function(i){
        was <- old$rows[[i]]
        now <- new$rows[[i]]
        check(identical(was[setdiff(names(was),"cells")],now[setdiff(names(now),"cells")])&&
            identical(names(was$cells),names(now$cells)))
        do.call(rbind,lapply(names(now$cells),function(n){
            previous <- was$cells[[n]]
            cell <- now$cells[[n]]
            repeated <- unique(names(previous)[duplicated(names(previous))])
            if(length(repeated))check(n%in%c("WaldLength","StudentLength")&&
                identical(repeated,c("operation","declared","recorded")))
            # Independently compare every occurrence from the verified report
            # with the corresponding authoritative field. Also check the whole
            # expected record, including null fields and nested dispositions.
            for(field in unique(names(previous))){
                values <- previous[names(previous)==field]
                check(all(vapply(values,function(x)identical(x,cell[[field,exact=TRUE]]),logical(1)))&&
                    field%in%names(cell))
            }
            check(identical(previous[match(unique(names(previous)),names(previous))],cell))
            data.frame(scenario=now$scenario,metric=n,status=cell$status,
                value=if(is.null(cell$value))NA_real_ else cell$value,
                denominator=if(is.null(cell$denominator))NA_integer_ else cell$denominator,
                reason=if(is.null(cell$reason))"" else cell$reason,
                resolved_duplicates=length(repeated))
        }))
    })
    rows <- do.call(rbind,rows)
    changed <- rows[rows$resolved_duplicates>0L,,drop=FALSE]
    check(nrow(rows)==176L&&nrow(changed)==6L&&sum(changed$metric=="WaldLength")==4L&&
        sum(changed$metric=="StudentLength")==2L)
    inspection <- f("sl_c6_report_inspection_local")(c(new,list(columns=new$identity$request$columns)))
    check(length(inspection$rows)==4L)
    write_tsv(rows,"SCIENTIFIC_REPORT_PARITY.tsv")
    write_tsv(changed,"CORRECTED_INTERVAL_CELLS.tsv")
    put(new,"corrected-native-report.rds")
    provenance <- list(origin_execution_version=origin$origin_version,
        origin_execution_manifest=origin$origin_manifest,origin_plan_id=old$identity$plan_id,
        origin_snapshot_id=old$snapshot_id,original_checkpoint=origin$anchor,
        reporting_version=as.character(packageVersion("SimLang")),reporting_manifest=manifest,
        reporting_snapshot_id=new$snapshot_id,report_sha256=sha(file.path(out,"corrected-native-report.rds")),
        scope="read_only_qualification_projection_from_origin_validated_state")
    put(provenance,"corrected-report-provenance.rds")
    write_tsv(data.frame(key=names(provenance)[-5L],value=unlist(provenance[-5L],use.names=FALSE)),
        "corrected-report-provenance.tsv")
    check(identical(readRDS(file.path(out,"corrected-native-report.rds")),new))
    check(identical(f("sl_m1_report_local")(list(context=origin$context,header=origin$header),origin$state),new))
    cat("A4-R1 RETAINED REPORT PARITY PASS.",assertions,"cumulative assertions. 176 cells, six corrected interval-length cells.\n")

    # The production public entry still enforces same-build custody.
    refusal_path <- file.path(out,"retained-public-export.rds")
    live_error <- refuse(call_export(refusal_path,"publish",path=file.path(retained,"continued")),"LEDGER_HEADER")
    seal_error <- refuse(call_export(refusal_path,"publish",seal_store=file.path(retained,"final-checkpoint"),
        snapshot_anchor=origin$anchor),"SEAL_HEADER")
    check(!file.exists(refusal_path))
    write_tsv(data.frame(route=c("live","sealed"),code=c(live_error$code,seal_error$code),
        message=c(conditionMessage(live_error),conditionMessage(seal_error))),"RETAINED_PUBLIC_CUSTODY_REFUSALS.tsv")
}
check_public <- function(){
    mark <- assertions
    ledger <- file.path(out,"same-build-empty")
    seals <- file.path(out,"same-build-seals")
    dir.create(seals)
    l <- life()
    init <- f("sl_c5_event_start_local")(ledger,l$header)
    check(init$sequence==0L&&sum(init$attempts)==0L&&all(init$status=="Pending"))
    header <- file.path(ledger,"header.rds")
    saved <- sha(header)
    path <- file.path(out,"same-build-live-report.rds")
    a <- call_export(path,"publish",path=ledger)
    verified <- call_export(path,"verify",path=ledger,anchor=a)
    check(isTRUE(verified$verified)&&identical(verified$anchor,a)&&identical(sha(path),a$sha256))
    view <- readRDS(path)
    check(list_fields_unique(view$report)&&view$report$recorded==0L&&
        identical(view$inspection$rows[[1L]]$cells$WaldLength$record,view$report$rows[[1L]]$cells$WaldLength))
    check(view$report$rows[[1L]]$cells$WaldLength$status=="Withheld"&&
        view$report$rows[[2L]]$cells$StudentLength$status=="EmptyEligibleCohort")
    refuse(call_export(path,"publish",path=ledger),"PUBLIC_EXPORT_CUSTODY")
    refuse(call_export(file.path(ledger,"descendant.rds"),"publish",path=ledger),"PUBLIC_EXPORT_PATH")
    bad <- a
    bad$sha256 <- strrep("0",64L)
    refuse(call_export(path,"verify",path=ledger,anchor=bad),"PUBLIC_EXPORT_DIGEST")
    bad <- a
    bad$snapshot_id <- strrep("0",64L)
    refuse(call_export(path,"verify",path=ledger,anchor=bad),"PUBLIC_EXPORT_IDENTITY")
    data <- readBin(path,"raw",n=as.integer(file.info(path)$size))
    tampered <- data
    tampered[length(tampered)] <- as.raw(bitwXor(as.integer(tail(tampered,1L)),1L))
    tmp <- file.path(out,"same-build-tampered-report.rds")
    writeBin(tampered,tmp)
    bad <- a
    bad$sha256 <- sha(tmp)
    refuse(call_export(tmp,"verify",path=ledger,anchor=bad),"PUBLIC_EXPORT_CONTENT")
    guard <- f("sl_c6_report_inspection_local")
    for(kind in c("duplicate_equal","duplicate_conflict","missing_status")){
        x <- view$report
        cell <- x$rows[[1L]]$cells$WaldLength
        if(kind=="missing_status")cell$status<-NULL
        else cell<-c(cell,list(declared=if(kind=="duplicate_equal")cell$declared else cell$declared+1L))
        x$rows[[1L]]$cells$WaldLength<-cell
        refuse(guard(x),"PUBLIC_REPORT_CELL")
    }
    checkpoint <- do.call(sl_snapshot,c(public,
        list(seal_store=seals,action="seal",path=ledger,resources=policy)))
    derived <- file.path(out,"same-build-anchored-report.rds")
    b <- call_export(derived,"publish",seal_store=seals,snapshot_anchor=checkpoint)
    restored <- call_export(derived,"verify",seal_store=seals,snapshot_anchor=checkpoint,anchor=b)
    check(isTRUE(restored$verified)&&identical(b$snapshot_id,a$snapshot_id)&&!identical(b$report_id,a$report_id))
    check(identical(sha(derived),b$sha256)&&identical(saved,sha(header))&&
        identical(list.files(ledger),"header.rds")&&identical(sha(path),a$sha256))
    put(list(live=verified,anchored=restored,checkpoint=checkpoint),"same-build-public-export-verification.rds")
    cat("A4-R1 C6.7 AND RC4 PUBLIC REPORT REGRESSION PASS.",assertions-mark,
        "assertions. Empty same-build live and anchored exports, round-trip and strict refusals.\n")
}
run <- function(){
    on.exit(write_work("reporting"))
    before <- inventory()
    old_seed <- seed()
    old_rng <- RNGkind()
    begin_guard()
    check_typed_merge()
    if(!fixtures_only)project_retained()
    check_public()
    check(identical(before,inventory())&&meter$blocked==0L&&identical(seed(),old_seed)&&identical(RNGkind(),old_rng))
    cat("A4-R1 REPORTING QUALIFICATION PASS.",assertions,"assertions. No new scientific work.\n")
}
run()
