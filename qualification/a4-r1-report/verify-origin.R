source(file.path(commandArgs(TRUE)[[1L]],"qualification/a4-r1-report/support.R"))
check(identical(Sys.info()[["sysname"]],"Linux"))
check(packageVersion("SimLang")=="0.0.0.9211")
check(identical(manifest,"63cbc4455adc4874b1ca431616d39acba6631fc8b0adbaa3f8593c7beb137382"))
run <- function(){
    on.exit(write_work("origin"))
    old_inventory <- inventory()
    old_seed <- seed()
    old_rng <- RNGkind()
    begin_guard()
    l <- life()
    check(identical(l$context$plan,readRDS(file.path(retained,"DETERMINISTIC_PROSPECTIVE_PLAN.rds"))))
    seal_anchor <- readRDS(file.path(retained,"final-anchor.rds"))
    sealed <- f("sl_rc4_anchored_local")(l,file.path(retained,"final-checkpoint"),seal_anchor)
    live <- f("sl_c5_event_scan_local")(file.path(retained,"continued"),l$context$plan,l$header,l$validator)
    check(identical(live,sealed$state)&&live$sequence==8L&&all(live$status=="Recorded")&&all(live$attempts==1L))
    prefix <- f("sl_rc4_anchored_local")(l,file.path(retained,"prefix"),
        readRDS(file.path(retained,"prefix-anchor.rds")))
    check(prefix$state$sequence==4L&&sum(prefix$state$status=="Recorded")==2L)
    check(identical(prefix$seal$events,sealed$seal$events[seq_along(prefix$seal$events)]))
    archived_report <- readRDS(file.path(retained,"final-report.rds"))
    check(identical(archived_report,sealed$seal$report)&&identical(archived_report$snapshot_id,seal_anchor$snapshot_id))
    for(slot in 0:3){
        unit <- readRDS(file.path(retained,sprintf("unit-%02d.rds",slot)))
        check(identical(unit,live$terminal[[slot+1L]])&&identical(unit$sha256,hash(unit$record)))
    }
    check(identical(old_inventory,inventory())&&meter$blocked==0L&&
        identical(old_seed,seed())&&identical(old_rng,RNGkind()))
    # Local qualification transport from a fully validated origin process.
    # No validator closures, altered headers or substitute receipts travel.
    input <- list(schema="A4-R1-origin-validated-report-qualification-v1",
        origin_version=as.character(packageVersion("SimLang")),origin_manifest=manifest,
        anchor=seal_anchor,context=l$context,header=l$header,state=live,
        original_report=archived_report,inventory=old_inventory)
    data_only <- function(x)is.null(x)||is.atomic(x)||(is.list(x)&&all(vapply(x,data_only,logical(1))))
    check(data_only(input),"qualification transport must contain data only")
    saveRDS(input,file.path(out,"origin-verified-report-input.rds"),version=3)
    writeLines(sha(file.path(out,"origin-verified-report-input.rds")),file.path(out,"origin-verified-report-input.sha256"))
    write_tsv(data.frame(file=names(old_inventory),sha256=unname(old_inventory)),"original-evidence-inventory.tsv")
    cat("A4-R1 ORIGIN CUSTODY PASS.",assertions,"assertions. Original ledger, receipts, prefix and final anchor verified; zero new scientific work.\n")
}
run()
