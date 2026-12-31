source(file.path(commandArgs(TRUE)[[1L]],"qualification/a5-r1/support.R"))
quota<-new.env()
run<-function(){
    on.exit(account("custody"))
    resume<-dir.exists(file.path(prior,"deterministic-ledger"))
    qualified<-if(resume)prior else evidence
    verify(file.exists(file.path(qualified,"SUPPLIED_PASS")))
    earlier_slots<-if(resume)0L else integer()
    pending_slots<-setdiff(0:1,earlier_slots)
    new_limit<-length(pending_slots)
    quota[["attempts"]]<-new_limit
    quota[["pending"]]<-pending_slots
    source<-sl_read(file.path(root,"qualification/a5-r1/DeterministicCustody.siml"))
    limits<-list(max_scenarios=2,max_units=2,max_streams=4,max_elements_per_unit=6,
        max_observations=12,max_elements=12,max_primitives=0,max_methods=6,max_shared=2,
        max_fits=0,max_attempts=1,reserve_units=0)
    namespace<-"a5-r1-deterministic-custody"
    lifecycle<-make_lifecycle(source,namespace,limits)
    ctx<-lifecycle[["context"]]
    h<-ctx[["plan"]][["identity"]]
    verify(length(h[["scenario_order"]])==2L&&h[["declared_units"]]==2L&&h[["declared_streams"]]==4L&&
        identical(unlist(h[["resources"]][["declared_work"]],use.names=FALSE),c(12,12,0,6,2,0)))
    for(block in h[["blocks"]])verify(all(vapply(block[["streams"]],function(x)
        identical(x[["law"]],"PointMass")&&x[["primitive_bound"]]==0,logical(1))))
    guard(c("sl_5b_step","sl_rc2_fit_from_state_local","sl_regression_fit_local","sl_regression_host_local",
        "sl_w3d3_fit_local"))
    suppressMessages(trace("sl_rc2_unit_local",quote({
        if(work[["attempts"]]>=quota[["attempts"]]||!slot%in%quota[["pending"]])stop("deterministic attempt limit",call.=FALSE)
        work[["attempts"]]<-work[["attempts"]]+1L
        work[["units"]]<-work[["units"]]+1L
    }),where=ns,print=FALSE))
    suppressMessages(trace("sl_rc1_shared_realize_local",quote({
        work[["shared"]]<-work[["shared"]]+1L
        if(work[["shared"]]>quota[["attempts"]])stop("deterministic shared limit",call.=FALSE)
    }),where=ns,print=FALSE))
    suppressMessages(trace("sl_m1_realize_method_local",quote({
        work[["methods"]]<-work[["methods"]]+1L
        if(work[["methods"]]>3L*quota[["attempts"]])stop("deterministic method limit",call.=FALSE)
    }),where=ns,print=FALSE))
    suppressMessages(trace("sl_5b_draw_local",quote({
        work[["rng"]]<-work[["rng"]]+n
        if(n!=0L)stop("deterministic RNG limit",call.=FALSE)
    }),where=ns,print=FALSE))
    state_before<-get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
    seed_kind<-RNGkind()
    started<-proc.time()
    store<-file.path(evidence,"deterministic-ledger")
    seal<-file.path(evidence,"deterministic-checkpoint")
    exports<-file.path(evidence,"deterministic-report-exports")
    verify(dir.create(seal)&&dir.create(exports)&&!file.exists(store))
    public<-list(source=source,execute_source=NULL,report_source=NULL,namespace=namespace,
        revision="r1",capability="common_probability",store="results/certified-scalar-deterministic",
        snapshot_label="certified-scalar-deterministic",resources=limits,evaluation_profile=profile)
    scan<-function()get_internal("sl_c5_event_scan_local")(store,ctx[["plan"]],
        lifecycle[["header"]],lifecycle[["validator"]])
    exec<-function(action,slots=NULL)do.call(sl_execute,c(public,list(path=store,action=action,slots=slots)))
    report<-function()do.call(sl_report,c(public,list(path=store)))
    bytes<-function(path)sum(file.size(list.files(path,recursive=TRUE,full.names=TRUE)))
    resources<-list()
    measure<-function(stage,state){
        memory<-if(file.exists("/proc/self/status"))grep("^Vm(HWM|RSS):",
            readLines("/proc/self/status",warn=FALSE),value=TRUE)else character()
        resources[[length(resources)+1L]]<<-data.frame(stage=stage,elapsed=(proc.time()-started)[["elapsed"]],
            events=state[["sequence"]],ledger_bytes=bytes(store),checkpoint_bytes=bytes(seal),
            export_bytes=bytes(exports),memory=paste(memory,collapse="; "))
        write_tsv(do.call(rbind,resources),"custody-resource-measurements.tsv")
    }
    saved_prefix<-NULL
    if(resume){
        prior_ledger<-file.path(prior,"deterministic-ledger")
        earlier<-read.delim(file.path(prior,"custody-accounting.tsv"),check.names=FALSE)
        verify(nrow(earlier)==1L&&earlier[["attempts"]]==1L&&earlier[["units"]]==1L&&
            earlier[["shared"]]==1L&&earlier[["methods"]]==3L&&earlier[["rng"]]==0L&&
            earlier[["fits"]]==0L&&earlier[["replays"]]==0L)
        original_files<-list.files(prior_ledger,all.files=TRUE,no..=TRUE)
        verify(identical(sort(original_files),sort(c("header.rds","e-000001.rds","e-000002.rds"))))
        verify(dir.create(store)&&all(file.copy(file.path(prior_ledger,original_files),store)))
        saved_prefix<-setNames(vapply(file.path(prior_ledger,original_files),sha,character(1)),original_files)
        verify(identical(unname(saved_prefix),unname(vapply(file.path(store,original_files),sha,character(1)))))
        view<-exec("restore")
        restored_state<-scan()
        verify(identical(restored_state[["status"]],c("Recorded","Pending"))&&
            identical(restored_state[["attempts"]],c(1L,0L))&&restored_state[["sequence"]]==2L)
        save_evidence(view,"retained-prefix-execution-view.rds")
        write_tsv(data.frame(path=names(saved_prefix),sha256=unname(saved_prefix)),"retained-prefix-file-hashes.tsv")
        measure("authenticated-retained-prefix",restored_state)
    }else{
        verify(is.list(exec("start")))
    }
    for(slot in 0:1){
        retained<-slot%in%earlier_slots
        if(retained)cat("Verifying retained deterministic slot",slot,"without replay\n")else{
            cat("Attempting registered deterministic slot",slot,"\n")
            flush.console()
            exec("run",as.integer(slot))
        }
        s<-scan()
        receipt<-s[["terminal"]][[slot+1L]]
        verify(identical(s[["status"]][[slot+1L]],"Recorded")&&s[["attempts"]][[slot+1L]]==1L)
        reg<-get_internal("sl_rc2_task_local")(ctx[["plan"]],as.integer(slot))
        r<-receipt[["record"]]
        obs<-r[["observation"]]
        z<-get_internal("sl_c4_values")(reg[["premises"]][["z"]][["outcome"]])
        verify(identical(r[["unit"]],reg[["unit"]])&&identical(receipt[["sha256"]],hash(r))&&
            identical(obs[["record"]][["status"]],"Available"))
        approx(value(obs[["record"]][["observed"]][["Y"]]),rep(z,5L),0)
        approx(value(obs[["record"]][["records"]][["B"]][["result"]]),z,0)
        for(stream in c("B","Y"))verify(obs[["record"]][["records"]][[stream]][["sample"]][["primitive_steps"]]==0L)
        if(!retained){
            work[["parents"]]<-work[["parents"]]+1L
            work[["responses"]]<-work[["responses"]]+5L
            work[["values"]]<-work[["values"]]+6L
        }
        shared<-r[["shared"]][[1L]]
        recorded_mean<-shared[["record"]][["ports"]][["average"]]
        verify(identical(shared[["sha256"]],hash(shared[["record"]]))&&
            identical(recorded_mean[["result_sha256"]],hash(recorded_mean[["result"]])))
        approx(value(recorded_mean[["result"]]),z,0)
        for(j in seq_along(r[["methods"]])){
            m<-r[["methods"]][[j]]
            a<-m[["admission"]][["point"]]
            verify(identical(m[["observation_sha256"]],obs[["sha256"]]))
            raw<-m[["outputs"]][["point"]][["record"]][["result"]]
            if(j==3L&&z==0){
                verify(identical(a[["status"]],"TerminalScientificFailure")&&
                    identical(raw[["status"]],"Diagnostic")&&is.null(raw[["outcome"]][["payload"]]))
            }else{
                verify(identical(a[["status"]],"Admitted"))
                approx(value(raw),c(z,0.8*z,z)[[j]])
            }
        }
        work[["completed"]]<-work[["completed"]]+1L
        save_evidence(receipt,paste0("deterministic-unit-",slot,".rds"))
        measure(paste0("recorded-",slot),s)
    }
    s<-scan()
    if(resume)verify(identical(unname(saved_prefix),
        unname(vapply(file.path(store,names(saved_prefix)),sha,character(1)))))
    live<-report()
    for(row in live[["rows"]]){
        z<-get_internal("sl_c4_values")(h[["blocks"]][[row[["scenario"]]]][["premises"]][["z"]][["outcome"]])
        cells<-row[["cells"]]
        target<-exp(-0.5)
        approx(cells[["MeanBias"]][["value"]],z-target)
        approx(cells[["MeanMSE"]][["value"]],(z-target)^2)
        approx(cells[["MeanRMSE"]][["value"]],abs(z-target))
        approx(cells[["ShrinkBias"]][["value"]],0.8*z-target)
        approx(cells[["LogExpFailure"]][["value"]],as.double(z==0),0)
        verify(cells[["LogExpFailure"]][["denominator"]]==1L&&
            cells[["LogExpFailure"]][["cohort"]][["scientific_failure"]]==as.integer(z==0)&&
            cells[["LogExpSuccessBias"]][["cohort"]][["selected"]]==as.integer(z>0))
        for(k in c("MeanBiasMCSE","LogExpFailureMCSE"))verify(
            identical(cells[[k]][["status"]],"Withheld")&&is.null(cells[[k]][["value"]]))
        verify(identical(cells[["LogExpBias"]][["reason"]],"partial_estimator_unconditional"))
    }
    names_unique(live)
    a<-do.call(sl_snapshot,c(public,list(seal_store=seal,action="seal",path=store)))
    restored<-do.call(sl_snapshot,c(public,list(seal_store=seal,action="restore",anchor=a)))
    verify(identical(restored,live))
    save_evidence(a,"deterministic-checkpoint-anchor.rds")
    save_evidence(live,"deterministic-native-report.rds")
    manifest<-function(path){
        files<-sort(list.files(path,recursive=TRUE,full.names=TRUE))
        setNames(vapply(files,sha,character(1)),files)
    }
    ledger_files<-manifest(store)
    seal_files<-manifest(seal)
    export_rows<-list()
    for(mode in c("live","anchored")){
        custody<-if(mode=="live")list(path=store)else list(seal_store=seal,snapshot_anchor=a)
        output<-file.path(exports,paste0(mode,".rds"))
        p<-do.call(sl_export_report,c(public,custody,list(export_path=output,action="publish")))
        v<-do.call(sl_export_report,c(public,custody,list(export_path=output,action="verify",anchor=p)))
        inspected<-do.call(sl_inspect_report,c(public,custody))
        x<-readRDS(output)
        names_unique(x)
        verify(isTRUE(v[["verified"]])&&identical(v[["anchor"]],p)&&identical(p[["sha256"]],sha(output))&&
            identical(x[["report"]][["rows"]],live[["rows"]])&&identical(x[["inspection"]],inspected)&&
            identical(x[["report"]][["snapshot_id"]],live[["snapshot_id"]]))
        for(row in x[["report"]][["rows"]])for(c in row[["cells"]])verify(!any(names(c)%in%
            c("argument_sha256","enclosure_bits","operand_sha256","observed_values","latent","private_inputs")))
        export_rows[[length(export_rows)+1L]]<-data.frame(mode=mode,sha256=p[["sha256"]],
            snapshot_id=p[["snapshot_id"]],report_id=p[["report_id"]],verified=v[["verified"]])
        save_evidence(p,paste0(mode,"-public-anchor.rds"))
        save_evidence(v,paste0(mode,"-public-verification.rds"))
    }
    write_tsv(do.call(rbind,export_rows),"public-export-verification.tsv")
    verify(identical(ledger_files,manifest(store))&&identical(seal_files,manifest(seal))&&
        identical(state_before,get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE))&&identical(seed_kind,RNGkind()))
    verify(work[["attempts"]]==new_limit&&work[["units"]]==new_limit&&work[["completed"]]==2L&&
        work[["shared"]]==new_limit&&work[["methods"]]==3L*new_limit&&work[["rng"]]==0L&&work[["blocked"]]==0L)
    measure("verified",s)
    writeLines("A5-R1 DETERMINISTIC CUSTODY PASS",file.path(evidence,"CUSTODY_PASS"))
    cat("A5-R1 DETERMINISTIC CUSTODY PASS.",checks,"assertions.\n")
}
run()
