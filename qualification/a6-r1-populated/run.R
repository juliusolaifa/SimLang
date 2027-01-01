args <- commandArgs(TRUE)
stopifnot(length(args)==4L,args[[4L]]%in%c("preflight","execute"))
here <- normalizePath(args[[1L]])
out <- normalizePath(args[[2L]])
library(SimLang,lib.loc=normalizePath(args[[3L]]))
mode <- args[[4L]]
ns <- asNamespace("SimLang")
f <- function(n)get(n,envir=ns,inherits=FALSE)
hash <- function(x)digest::digest(serialize(x,NULL,version=3),algo="sha256",serialize=FALSE)
sha <- function(p)digest::digest(file=p,algo="sha256",serialize=FALSE)
bytes <- function(p)readBin(p,"raw",n=file.size(p))
put <- function(x,n)saveRDS(x,file.path(out,n),version=2)
tab <- function(x,n)write.table(x,file.path(out,n),sep="\t",quote=FALSE,row.names=FALSE,na="")
stage_log <- data.frame(stage=integer(),gate=character(),assertions=integer())
started <- proc.time()[["elapsed"]]
checks <- 0L
where <- "predispatch"
need <- function(ok,label){
    if(!isTRUE(ok))stop(sprintf("A6-R1 populated [%s] assertion %d failed: %s",where,checks+1L,label),call.=FALSE)
    checks <<- checks+1L
}
eq <- function(x,y,label)need(identical(x,y),label)
near <- function(x,y,label)need(length(x)==length(y)&&all(is.finite(c(x,y)))&&
    all(abs(x-y)<=5e-13*pmax(1,abs(y))),label)
gate <- function(stage,label){
    previous <- sum(stage_log[["assertions"]])
    stage_log <<- rbind(stage_log,data.frame(stage=stage,gate=label,assertions=checks-previous))
    tab(stage_log,"assertions.tsv")
    cat("A6-R1 populated",label,"gate passed for stage",stage,"with",checks-previous,"assertions.\n")
    flush.console()
}

columns <- c("MeanBias","MeanMSE","MeanRMSE","ShrinkBias","ShrinkMSE","ShrinkRMSE","ShrinkMinusMean",
    "MeanBiasMCSE","MeanMSEMCSE","MeanRMSEMCSE","ShrinkBiasMCSE","ShrinkMSEMCSE","ShrinkRMSEMCSE","ShrinkMinusMeanMCSE")
limits <- c(attempts=3L,units=3L,sampler_calls=3L,observations=30L,shared=3L,methods=6L)
used <- setNames(rep(0L,length(limits)),names(limits))
meter <- new.env(parent=emptyenv())
meter[["stage"]] <- 0L
meter[["enabled"]] <- FALSE
meter[["blocked"]] <- 0L
meter[["completed"]] <- 0L
meter[["per_stage_records"]] <- list()
meter[["draws_delivered"]] <- 0L
meter[["draws_delivered_observations"]] <- 0L

account <- function(){
    tab(as.data.frame(c(as.list(used),list(delivered_observations=meter[["draws_delivered_observations"]],
        saved_terminal_units=meter[["completed"]],rng_transitions=0L,fits=0L,optimizer_calls=0L,retries=0L,
        replacements=0L,scientific_replays=0L,forbidden_calls=meter[["blocked"]],assertions=checks))),"computational-accounting.tsv")
    if(length(meter[["per_stage_records"]]))tab(do.call(rbind,meter[["per_stage_records"]]),"stage-work.tsv")
}
blocked <- function(label){
    meter[["blocked"]] <- meter[["blocked"]]+1L
    account()
    stop(paste("Forbidden A6-R1 work invocation",label),call.=FALSE)
}
bump <- function(field,increment=1L){
    next_count <- used[[field]]+increment
    if(!isTRUE(meter[["enabled"]])||next_count>meter[["ceiling"]][[field]]||next_count>limits[[field]])blocked(field)
    used[[field]] <<- next_count
    account()
}
current <- function(plan_id,slot){
    if(!isTRUE(meter[["enabled"]])||!identical(plan_id,meter[["plan_id"]])||
        !identical(slot,meter[["stage"]]-1L))blocked("wrong effective plan or slot")
}
trace_call <- function(name,entry,exit=NULL){
    if(is.null(exit))invisible(suppressMessages(trace(name,tracer=entry,where=ns,print=FALSE)))
    else invisible(suppressMessages(trace(name,tracer=entry,exit=exit,where=ns,print=FALSE)))
}
trace_call("sl_c5_event_append_local",quote({
    current(plan[["plan_id"]],slot)
    if(!identical(attempt,1L))blocked("retry attempt")
    if(identical(kind,"begin")){
        if(!identical(detail,list(retry=FALSE)))blocked("explicit retry requested")
        bump("attempts")
    }
}),quote({
    a6r1_terminal <- returnValue()
    if(identical(kind,"finish")&&is.list(a6r1_terminal)&&identical(a6r1_terminal[["status"]][[slot+1L]],"Recorded")){
        meter[["completed"]] <- meter[["completed"]]+1L
        account()
    }
}))
trace_call("sl_rc2_unit_local",quote({current(context[["plan"]][["plan_id"]],slot);bump("units")}))
trace_call("sl_rc2_sample_local",quote({
    if(!identical(D[["type"]][["law"]],"PointMass")||!identical(count,10L)||!identical(id,"generated:X")||
        !identical(stream,meter[["stream"]])||!identical(allocation,meter[["allocation"]])||
        !identical(D[["payload"]][["rc2"]][["steps"]],0L))blocked("unregistered draw or width")
    bump("sampler_calls")
    bump("observations",count)
}),quote({
    a6r1_sampling <- returnValue()
    if(is.list(a6r1_sampling)&&identical(a6r1_sampling[["result"]][["status"]],"Available")){
        meter[["draws_delivered"]] <- meter[["draws_delivered"]]+1L
        meter[["draws_delivered_observations"]] <- meter[["draws_delivered_observations"]]+count
        account()
    }
}))
trace_call("sl_5b_draw_local",quote({
    if(!isTRUE(meter[["enabled"]])||!identical(n,0L)||!identical(cursor[["record"]],
        meter[["stream"]][["record"]]))blocked("nonempty or unregistered primitive draw")
}))
trace_call("sl_rc1_shared_realize_local",quote({current(task[["plan_id"]],task[["slot"]]);bump("shared")}))
trace_call("sl_m1_realize_method_local",quote({
    current(task[["plan_id"]],task[["slot"]])
    if(!is.null(retained_fits)||!any(vapply(meter[["method_keys"]],identical,logical(1),key)))blocked("unregistered method or replay")
    bump("methods")
}))
trace_call("sl_c5_executor_reason",quote({
    put(list(stage=meter[["stage"]],message=conditionMessage(q),code=q[["code"]],counters=used),"executor-failure.rds")
    cat("A6-R1 executor stopped:",conditionMessage(q),"\n")
}))
for(name in c("sl_5b_step","sl_5e_run","sl_m1_unit_local","sl_rc2_fit_from_state_local",
             "sl_regression_fit_local","sl_regression_host_local","sl_w3d3_fit_local"))
    trace_call(name,substitute(blocked(entry),list(entry=name)))

source(file.path(here,"audit.R"))
resource_rows <- list()
resources_at <- function(stage,label,paths,exports){
    available <- paths[dir.exists(paths)]
    files <- unlist(lapply(available,list.files,full.names=TRUE,recursive=TRUE),use.names=FALSE)
    memory <- if(file.exists("/proc/self/status"))grep("^Vm(HWM|RSS):",readLines("/proc/self/status",warn=FALSE),value=TRUE)else ""
    resource_rows[[length(resource_rows)+1L]] <<- data.frame(stage=stage,gate=label,
        elapsed_seconds=proc.time()[["elapsed"]]-started,
        ledger_bytes=sum(file.size(files[grepl("/ledger-",files)])),
        seal_bytes=sum(file.size(files[grepl("/seal-",files)])),
        export_bytes=sum(file.size(exports[file.exists(exports)])),
        event_files=sum(grepl("/e-[0-9]+[.]rds$",files)),memory=gsub("[[:space:]]+"," ",paste(memory,collapse=" | ")))
    tab(do.call(rbind,resource_rows),"resource-measurements.tsv")
}

run <- function(){
    on.exit(account())
    seed <- get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
    rng_kind <- RNGkind()
    sources <- file.path(here,paste0("proposed-pointmass-stage-",1:3,".siml"))
    source_bytes <- lapply(sources,sl_read)
    resources <- list(max_scenarios=1,max_units=3,max_streams=3,max_elements_per_unit=10,
        max_observations=30,max_elements=30,max_primitives=0,max_methods=6,max_shared=3,max_fits=0,max_attempts=1,reserve_units=3)
    stages <- paste0("a6r1-pointmass-custody-",1:3)
    stores <- paste0("results/",stages)
    namespace <- "a6-r1-deterministic-custody"
    capability <- "common_probability"
    revision <- "r1"
    api <- lapply(1:3,function(i)list(source=source_bytes[[i]],execute_source=NULL,report_source=NULL,
        namespace=namespace,revision=revision,capability=capability,store=stores[[i]],snapshot_label=stages[[i]],resources=resources))
    call <- function(i,fun,...)do.call(fun,c(api[[i]],list(...)))
    life <- lapply(1:3,function(i)f("sl_rc1_public_lifecycle_local")(source_bytes[[i]],NULL,NULL,namespace,
        revision,stores[[i]],stages[[i]],NULL,NULL,capability,resources))
    ctx <- lapply(life,`[[`,"context")
    plans <- lapply(ctx,`[[`,"plan")
    identities <- lapply(plans,`[[`,"identity")
    tasks <- lapply(1:3,function(i)lapply(seq_len(i)-1L,function(s)f("sl_rc2_task_local")(plans[[i]],s)))
    plan_ids <- vapply(plans,`[[`,character(1L),"plan_id")
    seal_paths <- file.path(out,paste0("seal-",1:3))
    ledgers <- file.path(out,paste0("ledger-",1:3))
    phase_export_path <- function(i,m)file.path(out,paste0("stage-",i,"-",m,"-public.rds"))
    all_exports <- unlist(lapply(1:3,phase_export_path,m=c("live","anchored")),use.names=FALSE)

    eq(as.character(packageVersion("SimLang")),"0.0.0.9214","installed candidate version")
    eq(sha(f("sl_installed_manifest")()),"78d8190c4015164b357052a5e2cff0700b9baa082b3a4d2271d0855f38d20883","exact installed source manifest")
    source_hashes <- unname(vapply(sources,sha,character(1L)))
    eq(source_hashes,c("ee14a82890262ec82f137ee28b5f36ed8d1dedba7caea4bb76806d6638afe22c",
        "2874cd8740f5df3a50370c665966564f7781a10a0378f46313a4e2dc5ef0f893",
        "68aab71528229eea541f224cc99605a85fb45dc3b3f8e97ae0295adb43cdb8a3"),"exact previously proposed fixture source bytes")
    need(length(unique(plan_ids))==3L,"distinct source-bound plan identities")
    allocation_rows <- list()
    for(i in 1:3){
        valid <- sl_validate(source_bytes[[i]],namespace,revision,capability,resources=resources)
        bound <- call(i,sl_bind_requests)
        eq(valid[["status"]],"ProspectivePlanValidated","native prospective plan status")
        eq(valid[["contract"]],plans[[i]],"exact production plan identity")
        eq(bound[["status"]],"RequestsBound","bound native requests")
        eq(bound[["request"]][["plan_id"]],plan_ids[[i]],"request plan identity")
        eq(bound[["request"]][["columns"]],columns,"registered fourteen requested evaluations")
        need(!valid[["dispatch_authorized"]]&&!plans[[i]][["dispatch_authorized"]]&&!bound[["filesystem_action"]],"static boundary never dispatches")
        h <- identities[[i]]
        eq(h[["declared_units"]],i,"exact cohort size")
        eq(h[["config"]][["seed"]],20260606L,"original fixture seed")
        eq(h[["config"]][["capacity"]],3L,"three reserved stream positions")
        eq(length(h[["scenario_order"]]),1L,"one fixed scenario")
        eq(h[["replication"]][["policy"]],"fixed","registered fixed-count cohort")
        eq(h[["methods"]],identities[[1L]][["methods"]],"method identity across source pair")
        eq(h[["shared_contract"]],identities[[1L]][["shared_contract"]],"one immutable shared producer")
        w <- h[["resources"]][["attempted_work_bound"]]
        near(unlist(w[c("observations","elements","primitives","shared","methods","fits")]),
            i*c(10,10,0,1,2,0),"exact attempted-work limit")
        for(j in seq_len(i)){
            t <- tasks[[i]][[j]];a <- t[["streams"]][["X"]]
            need(identical(names(t[["streams"]]),"X")&&identical(a[["law"]],"PointMass")&&a[["count"]]==10L&&
                a[["primitive_bound"]]==0L,"one ten-value zero-transition PointMass stream")
            eq(t[c("unit","streams","premises")],tasks[[3L]][[j]][c("unit","streams","premises")],"immutable allocation and scientific prefix")
            eq(a[["record"]][["slot"]],j-1L,"stream assigned to original slot")
            allocation_rows[[length(allocation_rows)+1L]] <- data.frame(stage=i,slot=j-1L,unit=hash(t[["unit"]]),assignment=hash(a[["record"]]))
        }
        if(i>1L){
            need(f("sl_5a_extension")(identities[[i-1L]][["allocation"]],h[["allocation"]]),"allocator recognizes exact reservation prefix")
            proof <- f("sl_rc4_sealed_compatibility_local")(life[[i-1L]],life[[i]])
            need(length(proof)==3L,"registered strict source-pair compatibility")
        }
    }
    eq(f("sl_rc2_sampler_profiles")()[["PointMass"]][["bound_per_sample"]],0L,"qualified sampler mathematical work bound")
    eq(get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE),seed,"no host RNG use at predispatch")
    need(all(used==0L)&&meter[["blocked"]]==0L,"no scientific work at predispatch")
    put(plans,"stage-plans.rds")
    tab(data.frame(stage=1:3,source_sha256=source_hashes,plan_id=plan_ids),"stage-identities.tsv")
    tab(do.call(rbind,allocation_rows),"allocation-prefix.tsv")
    gate(0L,"predispatch")
    if(mode=="preflight")return(invisible(TRUE))

    audits <- list();receipts <- list();anchors <- list();custody <- list();matrix <- list();exports <- list();protected <- list()
    tracked_paths <- character()
    for(i in 1:3){
        where <<- paste("stage",i,"native execution")
        if(length(tracked_paths))eq(unname(vapply(tracked_paths,sha,character(1L))),unlist(protected,use.names=FALSE),"all prior receipts, seals and exports unchanged before next dispatch")
        need(dir.create(seal_paths[[i]]),"new immutable seal directory")
        if(i==1L){
            initial <- call(i,sl_execute,path=ledgers[[i]],action="start")
            eq(initial[["recorded"]],0L,"empty original ledger")
        }
        before <- used
        meter[["stage"]] <- i
        meter[["plan_id"]] <- plan_ids[[i]]
        meter[["stream"]] <- tasks[[i]][[i]][["streams"]][["X"]]
        meter[["allocation"]] <- identities[[i]][["allocation"]]
        meter[["method_keys"]] <- identities[[i]][["methods"]]
        meter[["ceiling"]] <- before+c(attempts=1L,units=1L,sampler_calls=1L,observations=10L,shared=1L,methods=2L)
        meter[["enabled"]] <- TRUE
        dispatched <- tryCatch({
            if(i==1L)call(i,sl_execute,path=ledgers[[i]],action="run",slots=0L)
            else sl_extend(source_bytes[[i-1L]],source_bytes[[i]],NULL,NULL,namespace,revision,revision,stores[[i-1L]],stores[[i]],
                stages[[i]],"extend_and_seal",destination_slots=i-1L,origin_snapshot_label=stages[[i-1L]],
                origin_path=seal_paths[[i-1L]],origin_checkpoint_anchor=anchors[[i-1L]],capability=capability,path=ledgers[[i]],
                origin_resources=resources,resources=resources,extension_seal_store=seal_paths[[i]])
        },finally={meter[["enabled"]]<-FALSE;account()})
        put(dispatched,paste0("stage-",i,"-dispatch-result.rds"))
        eq(used,meter[["ceiling"]],"exact only-new-unit dispatch work")
        eq(meter[["completed"]],i,"exact committed finish events")
        eq(meter[["draws_delivered"]],i,"completed native sampler blocks")
        eq(meter[["draws_delivered_observations"]],10L*i,"exact actual native delivered observation count")
        eq(meter[["blocked"]],0L,"no forbidden meter invocation")
        delta <- used-before
        meter[["per_stage_records"]][[i]] <- as.data.frame(c(list(stage=i,inherited=i-1L,recorded=i),as.list(delta)))
        account()
        eq(dispatched[["recorded"]],i,"native recorded cumulative cohort")
        if(i>1L)eq(dispatched[["reused"]],i-1L,"native reuse count")

        evnames <- c("header.rds","e-000001.rds","e-000002.rds")
        eq(sort(list.files(ledgers[[i]],all.files=TRUE,no..=TRUE)),sort(evnames),"exact one-attempt stage ledger inventory")
        evfiles <- file.path(ledgers[[i]],evnames)
        evbytes <- setNames(lapply(evfiles,bytes),evnames)
        hdr <- readRDS(evfiles[[1L]])
        begin <- readRDS(evfiles[[2L]])
        finish <- readRDS(evfiles[[3L]])
        eq(hdr,life[[i]][["header"]],"exact issuing plan header")
        for(j in 1:2){
            e <- if(j==1L)begin else finish
            r <- e[["record"]]
            eq(e[["sha256"]],hash(r),"raw immutable event hash")
            eq(r[["previous_sha256"]],if(j==1L)hash(hdr)else begin[["sha256"]],"actual event chain")
            eq(r[["sequence"]],j,"local event sequence")
            eq(r[["plan_id"]],plan_ids[[i]],"event issuing plan")
            eq(r[["slot"]],i-1L,"start and finish only the new slot")
            eq(r[["attempt"]],1L,"first attempt exclusively")
            eq(r[["kind"]],c("begin","finish")[[j]],"one begin and successful finish")
        }
        eq(begin[["record"]][["detail"]],list(retry=FALSE),"no retry flag")
        receipts[[i]] <- finish[["record"]][["detail"]]
        put(receipts[[i]],paste0("stage-",i,"-original-receipt.rds"))
        audits[[i]] <- audit_unit(receipts[[i]],ctx[[i]],tasks[[i]][[i]])
        put(audits,"independent-unit-audit.rds")
        resources_at(i,"native-finish",c(ledgers,seal_paths),all_exports)
        gate(i,"native execution and independent receipt")

        where <<- paste("stage",i,"scientific custody")
        if(i==1L){
            report <- call(i,sl_report,path=ledgers[[i]])
            anchors[[i]] <- call(i,sl_snapshot,seal_store=seal_paths[[i]],action="seal",path=ledgers[[i]])
        }else{
            report <- dispatched[["report"]]
            anchors[[i]] <- dispatched[["anchor"]]
        }
        seal_file <- file.path(seal_paths[[i]],paste0(stages[[i]],".rds"))
        put(anchors,paste0("stage-",i,"-producer-anchors.rds"))
        eq(sha(seal_file),anchors[[i]][["sha256"]],"seal bytes match producer anchor")
        seal <- readRDS(seal_file)
        eq(seal[["events"]],evbytes,"seal retains exact header and two event bytes")
        eq(seal[["identity"]][["snapshot_id"]],report[["snapshot_id"]],"seal anchored native scientific snapshot")
        eq(anchors[[i]][["snapshot_id"]],report[["snapshot_id"]],"producer records exact snapshot identity")
        eq(anchors[[i]][["label"]],stages[[i]],"exact seal label")
        if(i==1L){
            eq(seal[["report"]],report,"original ordinary seal report")
            eq(report[["identity"]][["prefix_tip"]],finish[["sha256"]],"original ledger tip")
        }else{
            parent <- seal[["origin"]]
            pfile <- file.path(seal_paths[[i-1L]],paste0(stages[[i-1L]],".rds"))
            eq(parent[["bytes"]],bytes(pfile),"exact immutable predecessor bytes embedded")
            eq(parent[["anchor"]],anchors[[i-1L]],"independent predecessor anchor consumed")
            eq(parent[["binding"]],list(source=source_bytes[[i-1L]],namespace=namespace,revision=revision,
                store=stores[[i-1L]],snapshot=stages[[i-1L]],resources=resources),"exact predecessor source and request binding")
            eq(seal[["identity"]][["plan_id"]],plan_ids[[i]],"seal destination plan")
            eq(seal[["identity"]][["source_sha256"]],source_hashes[[i]],"seal destination raw source")
            eq(seal[["identity"]][["append_bytes_sha256"]],hash(evbytes),"append-event byte identity")
            eq(seal[["custody"]],dispatched[["custody"]],"native sealed cohort mapping")
            eq(report[["identity"]][["extension"]],seal[["custody"]],"report binds derived custody")
            eq(report[["identity"]][["prefix_tip"]],hash(seal[["custody"]]),"composed tip bound to custody")
            if(i==3L)eq(readRDS(pfile)[["identity"]][["schema"]],"SimLang-RC4-extension-seal-v1","populated stage two is the composed predecessor of stage three")
        }
        restored <- call(i,sl_snapshot,seal_store=seal_paths[[i]],anchor=anchors[[i]],
            action=if(i==1L)"restore" else "restore_extension")
        eq(restored,report,"complete independently restored native report")
        put(restored,paste0("stage-",i,"-native-report.rds"))
        if(i>1L){
            native <- seal[["custody"]]
            previous <- readRDS(file.path(out,paste0("stage-",i-1L,"-native-report.rds")))
            eq(native[["origin_plan"]],plan_ids[[i-1L]],"exact predecessor plan identity")
            eq(native[["destination_plan"]],plan_ids[[i]],"exact destination plan identity")
            eq(native[["origin_tip"]],previous[["identity"]][["prefix_tip"]],"complete predecessor cohort tip")
            eq(native[["destination_tip"]],finish[["sha256"]],"new append tip")
            eq(native[["inherited_slots"]],seq_len(i-1L)-1L,"exact inherited logical slots")
            eq(native[["origin_receipts"]],lapply(head(audits,-1L),`[[`,"version"),"all originally issued receipts are retained")
            eq(native[["appended_receipts"]],list(audits[[i]][["version"]]),"sole newly appended receipt")
            eq(native[["proof"]][["predecessor_allocation_sha256"]],hash(identities[[i-1L]][["allocation"]]),"original allocation proof")
            eq(native[["proof"]][["destination_allocation_sha256"]],hash(identities[[i]][["allocation"]]),"destination allocation proof")
            expected <- lapply(seq_len(i),function(j){
                x <- audits[[j]]
                list(slot=j-1L,unit=x[["unit"]],part=if(j==i)"appended"else"inherited",status="Recorded",
                    issuing_plan=x[["plan_id"]],schema=x[["schema"]],version=x[["version"]],attempt=1L)
            })
            eq(native[["units"]],expected,"full ordered cohort, issuing plan, schema, receipt version and attempt mapping")
            custody[[i]] <- native
        }
        matrix[[i]] <- audit_report(restored,ctx[[i]],audits,i)
        tab(do.call(rbind,matrix),"scientific-acceptance-matrix.tsv")

        for(m in c("live","anchored")){
            path <- phase_export_path(i,m)
            evidence <- if(i==1L&&m=="live")list(path=ledgers[[i]]) else
                list(seal_store=seal_paths[[i]],snapshot_anchor=anchors[[i]],extension=i>1L,
                    path=if(m=="live")ledgers[[i]]else NULL)
            export <- function(action,anchor=NULL)do.call(sl_export_report,c(api[[i]],evidence,
                list(export_path=path,action=action,anchor=anchor)))
            prod <- export("publish")
            put(prod,paste0("stage-",i,"-",m,"-export-anchor.rds"))
            v <- export("verify",prod)
            put(v,paste0("stage-",i,"-",m,"-export-verification.rds"))
            eq(v[["verified"]],TRUE,"actual public verification accepted")
            eq(v[["anchor"]],prod,"exact public export anchor")
            eq(sha(path),prod[["sha256"]],"exact public export bytes")
            eq(prod[["snapshot_id"]],report[["snapshot_id"]],"export anchors full scientific snapshot")
            exported <- readRDS(path)
            need(has_unique_fields(exported),"public export has recursively unique fields")
            eq(exported[["source"]],source_bytes[[i]],"public export exact native source")
            published <- exported[["report"]]
            eq(published[["rows"]],report[["rows"]],"export scientific values and dispositions identical")
            eq(published[["identity"]][["receipt_versions"]],report[["identity"]][["receipt_versions"]],"export original scientific versions")
            eq(published[["identity"]][["extension"]],report[["identity"]][["extension"]],"public export authenticated extension identity")
            eq(published[["report_id"]],prod[["report_id"]],"public report ID")
            eq(published[["status"]],"CompleteRecorded","public report populated")
            eq(published[["recorded"]],i,"public report complete cohort")
            eq(published[["attempts"]],i,"public report original attempt accounting")
            exports[[length(exports)+1L]] <- data.frame(stage=i,mode=m,verified=TRUE,recorded=i,
                snapshot=prod[["snapshot_id"]],report=prod[["report_id"]],sha256=prod[["sha256"]],bytes=file.size(path))
            tab(do.call(rbind,exports),"public-export-verification.tsv")
        }
        if(length(tracked_paths))eq(unname(vapply(tracked_paths,sha,character(1L))),unlist(protected,use.names=FALSE),"prior checkpoint and evidence bytes preserved after extension")
        new_paths <- c(evfiles,seal_file,phase_export_path(i,c("live","anchored")),
            file.path(out,c(paste0("stage-",i,"-original-receipt.rds"),paste0("stage-",i,"-producer-anchors.rds"))))
        tracked_paths <- c(tracked_paths,new_paths)
        protected <- c(protected,as.list(unname(vapply(new_paths,sha,character(1L)))))
        tab(data.frame(file=substring(tracked_paths,nchar(out)+2L),sha256=unlist(protected,use.names=FALSE)),"immutable-evidence.tsv")
        put(custody,"extension-custody.rds")
        eq(used,meter[["ceiling"]],"read-only custody and reports used no scientific work")
        resources_at(i,"sealed-and-exported",c(ledgers,seal_paths),all_exports)
        gate(i,"authenticated seal and populated public reports")
    }
    where <<- "final"
    eq(used,limits,"exact authorized aggregate work")
    eq(meter[["completed"]],3L,"exact three committed scientific units")
    eq(meter[["blocked"]],0L,"zero forbidden operations")
    eq(get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE),seed,"host RNG state unchanged")
    eq(RNGkind(),rng_kind,"host RNG kind unchanged")
    eq(length(unique(vapply(audits,`[[`,character(1L),"version"))),3L,"three distinct original receipt versions")
    eq(length(unique(vapply(audits,function(u)hash(u[["unit"]]),character(1L)))),3L,"three distinct scientific identities")
    eq(unname(vapply(tracked_paths,sha,character(1L))),unlist(protected,use.names=FALSE),"final immutable custody parity")
    gate(3L,"final computational and integrity")
    writeLines("A6-R1 POPULATED DETERMINISTIC CUSTODY PASS",file.path(out,"QUALIFICATION_PASS"))
    cat("A6-R1 POPULATED DETERMINISTIC CUSTODY PASS.",checks,"assertions.\n")
}
run()
