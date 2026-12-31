# Trusted-local adapters over the existing C5 event and seal machinery.
sl_rc4_anchored_local <- function(l,store,anchor) {
    sl_w1b_need(is.list(anchor)&&identical(anchor$label,l$header$request$snapshot),
        "RC4_SNAPSHOT_LABEL","independent anchor for the exact source snapshot required")
    state<-NULL
    seal<-sl_c5_seal_read_local(store,anchor,function(x)state<<-sl_m1_verify_export_local(l,x))
    list(state=state,seal=seal)
}

sl_rc4_separate_local <- function(path,store) {
    sl_w1b_need(is.character(path)&&is.null(attributes(path))&&length(path)==1L&&!is.na(path)&&
        nzchar(path)&&dir.exists(dirname(path))&&dir.exists(store),
        "RC4_SNAPSHOT_PATH","explicit trusted evidence and ledger directories required")
    base<-normalizePath(store,mustWork=TRUE)
    target<-if(dir.exists(path))normalizePath(path,mustWork=TRUE)else
        file.path(normalizePath(dirname(path),mustWork=TRUE),basename(path))
    sep<-.Platform$file.sep
    sl_w1b_need(!identical(base,target)&&!startsWith(target,paste0(base,sep))&&
        !startsWith(base,paste0(target,sep)),"RC4_SNAPSHOT_PATH","separate ledger and seal directories required")
    invisible(TRUE)
}

sl_rc4_snapshot_local <- function(l,store,action,path,anchor,slots) {
    need<-sl_w1b_need
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&
        action%in%c("seal","restore","continue")&&is.null(slots),"RC4_SNAPSHOT_ACTION",
        "explicit seal, restore or new-path continuation required")
    if(action=="seal"){
        need(is.null(anchor),"RC4_SNAPSHOT_CUSTODY","only restoration consumes a supplied anchor")
        sl_rc4_separate_local(path,store)
        return(sl_m1_export_entry_local(NULL,NULL,NULL,NULL,path,store,l$context$m2,l=l))
    }
    if(action=="restore")need(is.null(path),"RC4_SNAPSHOT_PATH","sealed report restoration requires only its own store")
    retained<-sl_rc4_anchored_local(l,store,anchor)
    if(action=="continue"){
        sl_rc4_separate_local(path,store)
        need(!file.exists(path),"RC4_SNAPSHOT_PATH","new continuation ledger directory required")
        staging<-tempfile(".simlang-continue-",tmpdir=dirname(path))
        need(isTRUE(dir.create(staging)),"RC4_SNAPSHOT_PUBLISH","trusted local staging required")
        on.exit(unlink(staging,recursive=TRUE),add=TRUE)
        events<-retained$seal$events
        for(n in names(events))writeBin(events[[n]],file.path(staging,n))
        state<-sl_c5_event_scan_local(staging,l$context$plan,l$header,l$validator)
        need(identical(state,retained$state)&&!file.exists(path)&&isTRUE(file.rename(staging,path)),
            "RC4_SNAPSHOT_PUBLISH","exact verified prefix must publish to a fresh ledger")
    }
    retained$seal$report
}

# Conservative W5-style comparison. Scientific definitions must match after
# removing the two presentation declarations and the registered cohort size.
sl_rc4_extension_definition_local <- function(context) {
    declarations<-Filter(function(d)d$tag%in%c("study_declaration","execute_declaration","report_declaration"),context$ast)
    sl_w1b_need(length(declarations)==3L,"RC4_EXTENSION_SCOPE","one source study and its embedded requests required")
    lapply(Filter(function(d)!d$tag%in%c("execute_declaration","report_declaration"),context$ast),function(d){
        if(d$tag=="study_declaration"){
            d$body<-Filter(function(x)x$tag!="evaluate",d$body)
            d$body<-lapply(d$body,function(x){
                if(x$tag=="replication")x$body<-Filter(function(b)!identical(b$name,"replicates"),x$body)
                x
            })
        }
        sl_ast_payload(d)
    })
}

sl_rc4_extend_local <- function(old_source,new_source,namespace,old_revision,new_revision,
    old_store,store,snapshot_label,origin_snapshot_label,origin_path,anchor,path,slots,
    origin_resources=NULL,resources=NULL) {
    need<-sl_w1b_need
    need(identical(old_revision,new_revision),"RC4_EXTENSION_REVISION","same scientific declaration revision required")
    need(identical(is.null(origin_resources),is.null(resources)),"RC4_EXTENSION_ALLOCATION",
        "origin and destination must use the same reservation policy")
    origin<-sl_rc1_public_lifecycle_local(old_source,NULL,NULL,namespace,old_revision,
        old_store,origin_snapshot_label,NULL,NULL,"common_probability",origin_resources)
    destination<-sl_rc1_public_lifecycle_local(new_source,NULL,NULL,namespace,new_revision,
        store,snapshot_label,NULL,NULL,"common_probability",resources)
    p<-origin$context$plan;q<-destination$context$plan
    a<-p$identity;b<-q$identity
    need(!is.null(a$shared_contract)&&identical(a$shared_contract,b$shared_contract)&&
        length(a$scenario_order)==1L&&identical(a$scenario_order,b$scenario_order)&&
        identical(a$environment,b$environment)&&identical(a$software_manifest_sha256,b$software_manifest_sha256)&&
        identical(a$trusted_adapters,b$trusted_adapters)&&identical(a$methods,b$methods)&&
        identical(sl_rc4_extension_definition_local(origin$context),sl_rc4_extension_definition_local(destination$context)),
        "RC4_EXTENSION_COMPATIBILITY","same-build scientific definitions, reference, methods and scenario required")
    need(identical(a$resources$limits$reserve_units,b$resources$limits$reserve_units)&&
        b$declared_units>=a$declared_units&&sl_5a_extension(a$allocation,b$allocation),
        "RC4_EXTENSION_ALLOCATION","fixed original roster and allocation prefix must be preserved")
    if(!identical(slots,integer()))sl_c5_roster_batch(slots,"RC4_EXTENSION_SLOTS","explicit distinct appended slots required")
    need(all(slots>=a$declared_units&slots<b$declared_units)&&(!length(slots)||!is.null(path)),
        "RC4_EXTENSION_SLOTS","selection must contain only appended slots with explicit ledger custody")
    retained<-sl_rc4_anchored_local(origin,origin_path,anchor)$state
    s<-sl_c5_event_base(destination$header)
    original<-seq_len(a$declared_units)
    if(!is.null(path)){
        sl_rc4_separate_local(path,origin_path)
        if(!dir.exists(path)){
            need(length(slots)>0L,"RC4_EXTENSION_SLOTS","a new ledger requires explicitly selected appended slots")
            sl_c5_event_start_local(path,destination$header)
        }
        s<-sl_c5_event_scan_local(path,q,destination$header,destination$validator)
        need(all(s$status[original]=="Pending")&&is.null(s$active)&&!length(s$orphans),
            "RC4_EXTENSION_LEDGER","inactive destination ledger must contain appended work only")
        if(length(slots))s<-sl_m1_execute_local(NULL,NULL,NULL,NULL,path,"run",slots,FALSE,NULL,
            destination$context$m2,lifecycle=destination)
    }
    # Reuse is a report projection, never a forged destination execution event.
    # Original receipts retain their plan and attempt identities.
    custody<-list(schema="SimLang-RC4-retained-projection-v1",origin_plan=p$plan_id,
        destination_plan=q$plan_id,origin_anchor=anchor,origin_tip=retained$tip,destination_tip=s$tip,
        inherited_slots=original-1L,origin_receipts=lapply(retained$terminal,function(r)r$sha256),
        appended_receipts=lapply(s$terminal[-original],function(r)r$sha256))
    s$status[original]<-retained$status
    s$attempts[original]<-retained$attempts
    s$terminal[original]<-retained$terminal
    s$sequence<-s$sequence+retained$sequence
    s$tip<-sl_w1e4_hash(custody)
    report<-sl_m1_report_local(destination,s)
    report$identity$extension<-custody
    report$snapshot_id<-sl_w1e4_hash(report$identity)
    list(report=report,custody=custody,recorded=as.integer(sum(s$status=="Recorded")),
        reused=as.integer(sum(retained$status=="Recorded")),scope="anchored_same_build_fixed_cohort_projection",
        scientific_admission=FALSE,dispatch_authorized=FALSE)
}
