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

sl_rc4_compatible_local <- function(origin,destination) {
    need<-sl_w1b_need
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
    invisible(TRUE)
}

sl_rc4_append_check_local <- function(s,original) {
    sl_w1b_need(all(s$status[original]=="Pending")&&is.null(s$active)&&!length(s$orphans),
        "RC4_EXTENSION_LEDGER","inactive destination ledger must contain appended work only")
}

sl_rc4_extend_local <- function(old_source,new_source,namespace,old_revision,new_revision,
    old_store,store,snapshot_label,origin_snapshot_label,origin_path,anchor,path,slots,
    origin_resources=NULL,resources=NULL,extension_seal_store=NULL) {
    need<-sl_w1b_need
    need(identical(old_revision,new_revision),"RC4_EXTENSION_REVISION","same scientific declaration revision required")
    need(identical(is.null(origin_resources),is.null(resources)),"RC4_EXTENSION_ALLOCATION",
        "origin and destination must use the same reservation policy")
    origin<-sl_rc1_public_lifecycle_local(old_source,NULL,NULL,namespace,old_revision,
        old_store,origin_snapshot_label,NULL,NULL,"common_probability",origin_resources)
    destination<-sl_rc1_public_lifecycle_local(new_source,NULL,NULL,namespace,new_revision,
        store,snapshot_label,NULL,NULL,"common_probability",resources)
    sl_rc4_compatible_local(origin,destination)
    a<-origin$context$plan$identity;q<-destination$context$plan;b<-q$identity
    if(!identical(slots,integer()))sl_c5_roster_batch(slots,"RC4_EXTENSION_SLOTS","explicit distinct appended slots required")
    need(all(slots>=a$declared_units&slots<b$declared_units)&&(!length(slots)||!is.null(path)),
        "RC4_EXTENSION_SLOTS","selection must contain only appended slots with explicit ledger custody")
    if(!is.null(extension_seal_store))return(sl_rc4_extend_sealed_local(origin,destination,
        list(source=old_source,namespace=namespace,revision=old_revision,store=old_store,
            snapshot=origin_snapshot_label,resources=origin_resources),origin_path,anchor,path,slots,extension_seal_store))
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
        sl_rc4_append_check_local(s,original)
        if(length(slots))s<-sl_m1_execute_local(NULL,NULL,NULL,NULL,path,"run",slots,FALSE,NULL,
            destination$context$m2,lifecycle=destination)
    }
    sl_rc4_project_local(origin,destination,retained,s,anchor)$value
}

# Reuse is a projection. Original receipts retain their plan and attempt identities.
sl_rc4_project_local <- function(origin,destination,retained,s,anchor,proof=NULL) {
    p<-origin$context$plan;q<-destination$context$plan
    original<-seq_len(p$identity$declared_units)
    custody<-list(schema="SimLang-RC4-retained-projection-v1",origin_plan=p$plan_id,
        destination_plan=q$plan_id,origin_anchor=anchor,origin_tip=retained$tip,destination_tip=s$tip,
        inherited_slots=original-1L,origin_receipts=lapply(retained$terminal,function(r)r$sha256),
        appended_receipts=lapply(s$terminal[-original],function(r)r$sha256))
    s$status[original]<-retained$status
    s$attempts[original]<-retained$attempts
    s$terminal[original]<-retained$terminal
    s$sequence<-s$sequence+retained$sequence
    if(!is.null(proof)){
        custody$schema<-"SimLang-RC4-composed-projection-v1"
        custody$proof<-proof
        custody$units<-sl_rc4_extension_units_local(q,s,original)
    }
    s$tip<-sl_w1e4_hash(custody)
    report<-sl_m1_report_local(destination,s)
    report$identity$extension<-custody
    report$snapshot_id<-sl_w1e4_hash(report$identity)
    value<-list(report=report,custody=custody,recorded=as.integer(sum(s$status=="Recorded")),
        reused=as.integer(sum(retained$status=="Recorded")),scope="anchored_same_build_fixed_cohort_projection",
        scientific_admission=FALSE,dispatch_authorized=FALSE)
    list(value=value,state=s)
}

sl_rc4_extension_units_local <- function(plan,state,original) {
    slots<-seq_len(plan$identity$declared_units)-1L
    units<-lapply(slots,function(slot)sl_rc2_unit_key_local(plan,slot))
    sl_w1b_need(!anyDuplicated(units)&&length(state$terminal)==length(slots),
        "RC4_EXTENSION_COHORT","unique complete registered scientific roster required")
    lapply(seq_along(units),function(i){
        receipt<-state$terminal[[i]];record<-receipt$record
        sl_w1b_need(if(state$status[[i]]=="Recorded")
            identical(record$unit,units[[i]])&&identical(receipt$sha256,sl_w1e4_hash(record))&&
                sl_w1g3_digest_ok(record$plan_id)&&is.character(record$schema)&&length(record$schema)==1L&&
                !is.na(record$schema)&&nzchar(record$schema)&&state$attempts[[i]]>0L
            else is.null(receipt),"RC4_EXTENSION_COHORT","exact effective unit receipt required")
        list(slot=slots[[i]],unit=units[[i]],part=if(i%in%original)"inherited"else"appended",
            status=state$status[[i]],issuing_plan=record$plan_id,schema=record$schema,
            version=receipt$sha256,attempt=state$attempts[[i]])
    })
}

sl_rc4_sealed_compatibility_local <- function(origin,destination) {
    sl_rc4_compatible_local(origin,destination)
    a<-origin$context$plan$identity;b<-destination$context$plan$identity
    sl_w1b_need(identical(a$study$revision,b$study$revision)&&!is.null(a$resources)&&
        a$resources$limits$reserve_units>0&&b$declared_units>a$declared_units,
        "RC4_EXTENSION_LINEAGE","strictly increasing same-revision cohorts with one explicit reservation required")
    list(definition_sha256=sl_w1e4_hash(sl_rc4_extension_definition_local(origin$context)),
        predecessor_allocation_sha256=sl_w1e4_hash(a$allocation),
        destination_allocation_sha256=sl_w1e4_hash(b$allocation))
}

sl_rc4_extension_complete_local <- function(state) {
    sl_w1b_need(all(state$status=="Recorded"),"RC4_EXTENSION_INCOMPLETE",
        "a complete authenticated predecessor cohort is required")
}

sl_rc4_extension_component_local <- function(destination,seal,origin,retained) {
    p<-origin$context$plan;q<-destination$context$plan
    proof<-sl_rc4_sealed_compatibility_local(origin,destination)
    appended<-sl_c5_seal_event_restore_local(seal$events,destination$header,q,destination$validator,
        sl_w1g3_apply_local,sl_c5_event_base)
    original<-seq_len(p$identity$declared_units)
    sl_rc4_append_check_local(appended,original)
    if(any(appended$attempts>0L))sl_rc4_extension_complete_local(retained)
    combined<-sl_rc4_project_local(origin,destination,retained,appended,seal$origin$anchor,proof)
    identity<-list(schema="SimLang-RC4-extension-seal-v1",label=destination$header$request$snapshot,
        plan_id=q$plan_id,source_sha256=q$identity$source_sha256,
        software_manifest_sha256=q$identity$software_manifest_sha256,
        append_bytes_sha256=sl_w1e4_hash(seal$events),snapshot_id=combined$value$report$snapshot_id)
    list(identity=identity,custody=combined$value$custody,report=combined$value$report,
        state=combined$state,appended=appended)
}

# Each nested seal is a finite byte string held under its producer anchor.
# Walk toward strictly smaller rosters before evaluating the chain forward.
sl_rc4_extension_chain_local <- function(l,seal) {
    need<-sl_w1b_need
    chain<-list()
    while(identical(seal[["identity"]][["schema"]],"SimLang-RC4-extension-seal-v1")){
        sl_i3_fields(seal,c("identity","origin","events","custody"))
        id<-seal$identity;q<-l$context$plan
        sl_i3_fields(id,c("schema","label","plan_id","source_sha256","software_manifest_sha256",
            "append_bytes_sha256","snapshot_id"))
        need(identical(id$plan_id,q$plan_id)&&identical(id$source_sha256,q$identity$source_sha256)&&
            identical(id$software_manifest_sha256,q$identity$software_manifest_sha256)&&
            identical(id$label,l$header$request$snapshot),
            "RC4_EXTENSION_BUILD","exact source, build, plan and snapshot label required")
        parent<-seal$origin
        sl_i3_fields(parent,c("binding","anchor","bytes"))
        d<-parent$binding
        sl_i3_fields(d,c("source","namespace","revision","store","snapshot","resources"))
        sl_c5_seal_anchor_local(parent$anchor)
        need(is.raw(parent$bytes)&&is.null(attributes(parent$bytes))&&length(parent$bytes)>0L&&
            length(parent$bytes)<=64*1024^2&&identical(parent$anchor$label,d$snapshot),
            "RC4_EXTENSION_LINEAGE","exact bounded predecessor seal bytes and label required")
        origin<-sl_rc1_public_lifecycle_local(d$source,NULL,NULL,d$namespace,d$revision,
            d$store,d$snapshot,NULL,NULL,"common_probability",d$resources)
        sl_rc4_sealed_compatibility_local(origin,l)
        chain[[length(chain)+1L]]<-list(lifecycle=l,seal=seal,origin=origin)
        seal<-sl_c5_seal_unpack_local(parent$bytes,parent$anchor,invisible)
        l<-origin
    }
    restored<-list(state=sl_m1_verify_export_local(l,seal),report=seal$report)
    for(node in rev(chain)){
        restored<-sl_rc4_extension_component_local(node$lifecycle,node$seal,node$origin,restored$state)
        need(identical(restored$identity,node$seal$identity)&&identical(restored$custody,node$seal$custody),
            "RC4_EXTENSION_CUSTODY","exact reconstructed mapping, append evidence and snapshot required")
    }
    restored
}

sl_rc4_extension_read_local <- function(l,store,anchor,path=NULL) {
    restored<-NULL
    x<-sl_c5_seal_read_local(store,anchor,function(seal){
        sl_w1b_need(identical(seal[["identity"]][["schema"]],"SimLang-RC4-extension-seal-v1"),
            "RC4_EXTENSION_SEAL","explicit composed seal required")
        restored<<-sl_rc4_extension_chain_local(l,seal)
    })
    if(!is.null(path)){
        sl_rc4_separate_local(path,store)
        sl_w1b_need(identical(sl_c5_seal_event_bytes_local(path,restored$appended),x$events),
            "RC4_EXTENSION_LIVE","live append ledger differs from the anchored prefix")
    }
    restored$report
}

sl_rc4_extension_publish_local <- function(origin,destination,parent,retained,events,store) {
    seal<-list(origin=parent,events=events)
    sealed<-sl_rc4_extension_component_local(destination,seal,origin,retained)
    seal$identity<-sealed$identity;seal$custody<-sealed$custody
    anchor<-sl_c5_seal_write_local(store,seal$identity$label,seal,
        function(x)sl_rc4_extension_chain_local(destination,x))
    list(anchor=anchor,report=sealed$report,custody=sealed$custody)
}

sl_rc4_extend_sealed_local <- function(origin,destination,binding,origin_store,anchor,path,slots,seal_store) {
    need<-sl_w1b_need
    sl_rc4_sealed_compatibility_local(origin,destination)
    seal_path<-sl_c5_seal_path_local(seal_store,destination$header$request$snapshot)
    sl_c5_seal_anchor_local(anchor)
    origin_path<-sl_c5_seal_path_local(origin_store,anchor$label)
    sl_rc4_separate_local(path,origin_store)
    sl_rc4_separate_local(path,seal_store)
    need(!identical(normalizePath(origin_store),normalizePath(seal_store)),
        "RC4_EXTENSION_SEAL","distinct predecessor and destination seal directories required")
    need(!file.exists(seal_path),"SEAL_EXISTS","new extension seal required before dispatch")
    need(identical(anchor$label,binding$snapshot),"RC4_SNAPSHOT_LABEL","exact predecessor snapshot label required")
    bytes<-sl_c5_seal_bytes_local(origin_path)
    predecessor<-sl_c5_seal_unpack_local(bytes,anchor,invisible)
    retained<-sl_rc4_extension_chain_local(origin,predecessor)$state
    sl_rc4_extension_complete_local(retained)
    q<-destination$context$plan
    original<-seq_len(origin$context$plan$identity$declared_units)
    appended<-seq.int(length(original)+1L,q$identity$declared_units)
    s<-if(dir.exists(path))sl_c5_event_scan_local(path,q,destination$header,destination$validator)
        else sl_c5_event_base(destination$header)
    sl_rc4_append_check_local(s,original)
    pending<-appended[s$status[appended]=="Pending"]-1L
    need(all(s$status[appended]%in%c("Pending","Recorded"))&&setequal(slots,pending),
        "RC4_EXTENSION_SELECTION","select exactly the outstanding appended slots to complete the seal")
    if(length(slots)){
        if(!dir.exists(path))sl_c5_event_start_local(path,destination$header)
        s<-sl_m1_execute_local(NULL,NULL,NULL,NULL,path,"run",slots,FALSE,NULL,
            destination$context$m2,lifecycle=destination)
        need(all(s$status[appended]=="Recorded"),"RC4_EXTENSION_INCOMPLETE","appended cohort is incomplete")
    }
    result<-sl_rc4_extension_publish_local(origin,destination,list(binding=binding,anchor=anchor,bytes=bytes),
        retained,sl_c5_seal_event_bytes_local(path,s),seal_store)
    c(result,list(recorded=q$identity$declared_units,reused=length(original),
        scope="anchored_same_build_complete_extension",scientific_admission=FALSE,dispatch_authorized=FALSE))
}
