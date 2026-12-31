args <- commandArgs(TRUE)
stopifnot(length(args)==3L)
source_root <- normalizePath(args[[1L]])
out <- normalizePath(args[[2L]])
library(SimLang,lib.loc=normalizePath(args[[3L]]))
ns <- asNamespace("SimLang")
f <- function(n)get(n,envir=ns,inherits=FALSE)
hash <- f("sl_w1e4_hash")
sha <- function(path)digest::digest(file=path,algo="sha256",serialize=FALSE)
save <- function(value,name)saveRDS(value,file.path(out,name),version=2)
tsv <- function(value,name)write.table(value,file.path(out,name),quote=FALSE,sep="\t",row.names=FALSE,na="")

checks <- new.env(parent=emptyenv())
work <- new.env(parent=emptyenv())
work[["supplied"]] <- FALSE
work[["shared"]] <- 0L
work[["methods"]] <- 0L
work[["blocked"]] <- 0L
need <- function(group,ok,label){
    i <- if(is.null(checks[[group]]))1L else checks[[group]]+1L
    if(!isTRUE(ok))stop(sprintf("A6 [%s] assertion %d failed: %s",group,i,label),call.=FALSE)
    checks[[group]] <- i
}
eq <- function(group,x,y,label)need(group,identical(x,y),label)
near <- function(group,x,y,label){
    need(group,length(x)==length(y)&&all(is.finite(c(x,y)))&&
        all(abs(x-y)<=5e-13*pmax(1,abs(y))),label)
}
refuse <- function(group,expression,code,label){
    result <- tryCatch(force(expression),error=identity)
    actual <- if(inherits(result,"condition"))result[["code"]] else "returned_success"
    need(group,inherits(result,"error")&&identical(actual,code),paste(label,"expected",code,"actual",actual))
    cat(group,"refused",code,":",label,"\n")
}
unique_names <- function(x){
    !is.list(x)||(!anyDuplicated(names(x))&&all(vapply(x,unique_names,logical(1))))
}
inventory <- function(directory){
    names <- sort(list.files(directory,recursive=TRUE))
    setNames(vapply(file.path(directory,names),sha,character(1)),names)
}

for(name in c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_step",
             "sl_rc2_fit_from_state_local","sl_w3d3_fit_local","sl_regression_host_local")){
    tracer <- substitute({
        work[["blocked"]] <- work[["blocked"]]+1L
        stop(paste("predispatch boundary crossed",entry),call.=FALSE)
    },list(entry=name))
    suppressMessages(trace(name,tracer=tracer,where=ns,print=FALSE))
}
for(kind in c(shared="sl_rc1_shared_realize_local",methods="sl_m1_realize_method_local")){
    key <- if(identical(kind,"sl_rc1_shared_realize_local"))"shared" else "methods"
    ceiling <- if(key=="shared")16L else 32L
    tracer <- substitute({
        if(!isTRUE(work[["supplied"]])||work[[entry]]>=limit)stop("supplied-operand limit exceeded",call.=FALSE)
        work[[entry]] <- work[[entry]]+1L
    },list(entry=key,limit=ceiling))
    suppressMessages(trace(kind,tracer=tracer,where=ns,print=FALSE))
}

run <- function(){
    on.exit({
        k <- ls(checks)
        tsv(data.frame(group=k,passed=vapply(k,function(n)checks[[n]],integer(1))),"assertions.tsv")
        tsv(data.frame(stochastic_units=0L,scientific_attempts=0L,normal_observations=0L,
            rng_transitions=0L,fits=0L,independent_optimizers=0L,retries=0L,replacements=0L,
            replays=0L,supplied_datasets=work[["shared"]],supplied_method_evaluations=work[["methods"]],
            forbidden_boundary_calls=work[["blocked"]]),"accounting.tsv")
    })
    g <- "static"
    started <- proc.time()[["elapsed"]]
    seed <- get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
    capacity <- read.delim(file.path(source_root,"RESOURCES.tsv"))
    resources <- as.list(capacity[1L,])
    nreps <- c(4L,8L,16L)
    revisions <- rep("r1",3L)
    sources <- file.path(source_root,paste0("A6-stage-",1:3,".siml"))
    text <- lapply(sources,sl_read)
    stage <- paste0("a6-stage-",1:3)
    store <- file.path("results",stage)
    id <- "a6-compatible-extension"
    cap <- "common_probability"
    api <- lapply(1:3,function(i)list(source=text[[i]],execute_source=NULL,report_source=NULL,
        namespace=id,revision=revisions[[i]],capability=cap,store=store[[i]],snapshot_label=stage[[i]],resources=resources))
    life <- lapply(1:3,function(i)f("sl_rc1_public_lifecycle_local")(text[[i]],NULL,NULL,id,revisions[[i]],
        store[[i]],stage[[i]],NULL,NULL,cap,resources))
    contexts <- lapply(life,`[[`,"context")
    plans <- lapply(contexts,`[[`,"plan")
    identities <- lapply(plans,`[[`,"identity")
    plan_ids <- vapply(plans,`[[`,character(1),"plan_id")
    sampler <- f("sl_rc2_sampler_profiles")()[["Normal"]]
    eq(g,as.character(packageVersion("SimLang")),"0.0.0.9213","qualified package version")
    eq(g,sha(f("sl_installed_manifest")()),"1db3bf98f85ef451b74a9864e1aace0dec63cd23b50cebee8c64890fb8981a9d","qualified installed manifest")
    eq(g,unname(vapply(sources,sha,character(1))),c(
        "da9e354163742342f3510dcf1d7ff4aba4aadc5b45e30877d14921c5c6655503",
        "986c76ef11c08bed2e650fdafda182c5be638070fe6d28f823933486d55089ae",
        "c0b04b37099335eafa28b29b61282fc74dc3a670f057cbb1f4be8a81b4eb8bbd"),"three frozen source hashes")
    need(g,length(unique(plan_ids))==3L,"distinct plan identities for distinct cohorts")
    eq(g,sampler[["bound_per_sample"]],2L,"two primitives per scalar Normal")
    allocations <- list()
    definitions <- lapply(contexts,f("sl_rc4_extension_definition_local"))
    for(i in 1:3){
        h <- identities[[i]]
        valid <- sl_validate(text[[i]],id,revisions[[i]],cap,resources=resources)
        bound <- do.call(sl_bind_requests,api[[i]])
        need(g,valid[["status"]]=="ProspectivePlanValidated"&&bound[["status"]]=="RequestsBound"&&
            !valid[["dispatch_authorized"]]&&!bound[["filesystem_action"]]&&
            identical(bound[["request"]][["plan_id"]],plan_ids[[i]]),"prospective native plan and bound requests")
        eq(g,h[["declared_units"]],nreps[[i]],"exact native roster")
        eq(g,h[["config"]][["capacity"]],16L,"constant randomization capacity")
        eq(g,h[["config"]][["seed"]],20260606L,"frozen seed")
        eq(g,h[["scenario_order"]],identities[[1L]][["scenario_order"]],"one stable scenario")
        eq(g,h[["methods"]],identities[[1L]][["methods"]],"method identities")
        eq(g,h[["shared_contract"]],identities[[1L]][["shared_contract"]],"shared producer contract")
        eq(g,definitions[[i]],definitions[[1L]],"RC4 normalized extension definition")
        need(g,!plans[[i]][["dispatch_authorized"]]&&!plans[[i]][["registered_state_realized"]],"no execution authorized by planning")
        t0 <- f("sl_rc2_task_local")(plans[[i]],0L)
        eq(g,t0[["streams"]][["X"]][["count"]],10L,"sample size")
        eq(g,t0[["streams"]][["X"]][["primitive_bound"]],20L,"per-unit sampler budget")
        budget <- h[["resources"]][["attempted_work_bound"]]
        near(g,unlist(budget[c("observations","primitives","methods","shared","fits")]),nreps[[i]]*c(10,20,2,1,0),"conservative work bounds")
        sid <- h[["scenario_order"]][[1L]]
        models <- lapply(contexts[[i]][["verified"]][["scenarios"]][[sid]][["methods"]],function(m){
            port <- m[["ports"]][["point"]][["role"]][["qualifiers"]][["port"]]
            f("sl_rc3_affine_model_local")(contexts[[i]],sid,port)
        })
        need(g,length(models)==2L&&!any(vapply(models,is.null,logical(1))),"affine Normal model derivation")
        eq(g,models[[1L]][["basis"]],models[[2L]][["basis"]],"shared paired Normal basis")
        if(i==1L)base_models <- models else eq(g,models,base_models,"target and method witness identity across stages")
        for(slot in seq_len(nreps[[i]])-1L){
            task <- f("sl_rc2_task_local")(plans[[i]],slot)
            base <- f("sl_rc2_task_local")(plans[[3L]],slot)
            eq(g,task[c("unit","streams","premises")],base[c("unit","streams","premises")],"exact unit and allocation prefix")
            rec <- task[["streams"]][["X"]][["record"]]
            allocations[[length(allocations)+1L]] <- data.frame(stage=i,slot=slot,
                unit=hash(task[["unit"]]),allocation=hash(rec),request=hash(rec[["request"]]))
        }
        if(i>1L)need(g,f("sl_5a_extension")(identities[[i-1L]][["allocation"]],h[["allocation"]]),"allocator attests full original prefix")
    }
    tsv(data.frame(stage=1:3,replicates=nreps,source_sha256=vapply(sources,sha,character(1)),plan_id=plan_ids),"stage-identities.tsv")
    tsv(do.call(rbind,allocations),"allocation-prefix.tsv")
    save(plans,"prospective-plans.rds")
    changed <- function(i,from,to){
        old <- enc2utf8(rawToChar(text[[i]]))
        new <- gsub(from,to,old,fixed=TRUE)
        stopifnot(!identical(old,new))
        charToRaw(enc2utf8(new))
    }
    tsizes <- list()
    measure <- function(label,roots){
        mem <- if(file.exists("/proc/self/status"))grep("^Vm(HWM|RSS):",readLines("/proc/self/status",warn=FALSE),value=TRUE)else ""
        tsizes[[length(tsizes)+1L]] <<- data.frame(stage=label,elapsed_seconds=proc.time()[["elapsed"]]-started,
            bytes=sum(vapply(roots,function(r)sum(file.info(list.files(r,full.names=TRUE,recursive=TRUE))[["size"]],na.rm=TRUE),numeric(1))),
            memory=gsub("[[:space:]]+"," ",paste(mem,collapse=" | ")))
        tsv(do.call(rbind,tsizes),"resource-measurements.tsv")
    }
    measure("static",character())
    cat("A6 static planning checked.\n")

    supplied_gates(life,contexts,plans,nreps)
    measure("supplied",character())
    cat("A6 supplied work checked.\n")

    g <- "custody"
    custody <- file.path(out,"custody-probes")
    stopifnot(dir.create(custody))
    ledgers <- file.path(custody,paste0("ledger-",1:3))
    seals <- file.path(custody,paste0("seal-",1:3))
    do <- function(i,fun,...)do.call(fun,c(api[[i]],list(...)))
    anchors <- lapply(1:3,function(i){
        stopifnot(dir.create(seals[[i]]))
        initialized <- do(i,sl_execute,path=ledgers[[i]],action="start")
        eq(g,initialized[["recorded"]],0L,"empty ordinary origin")
        do(i,sl_snapshot,seal_store=seals[[i]],action="seal",path=ledgers[[i]])
    })
    original_bytes <- inventory(custody)
    origin_copy <- file.path(out,"ordinary-stage-one-continuation")
    restored_origin <- do(1,sl_snapshot,seal_store=seals[[1L]],action="continue",path=origin_copy,anchor=anchors[[1L]])
    eq(g,inventory(origin_copy),inventory(ledgers[[1L]]),"ordinary continuation preserves exact stage-one ledger")
    eq(g,restored_origin,do(1,sl_report,path=origin_copy),"ordinary continuation preserves stage-one report")
    extend <- function(i,j,dst=text[[j]],path=ledgers[[j]],slots=integer(),anchor=anchors[[i]],
                       seal=seals[[i]],origin_resources=resources,destination_resources=resources){
        sl_extend(text[[i]],dst,NULL,NULL,id,revisions[[i]],revisions[[j]],store[[i]],store[[j]],stage[[j]],
            "extend_retained",destination_slots=slots,origin_snapshot_label=stage[[i]],origin_path=seal,
            origin_checkpoint_anchor=anchor,capability=cap,path=path,origin_resources=origin_resources,
            resources=destination_resources)
    }
    projected <- extend(1,2)
    eq(g,projected[["custody"]][["origin_plan"]],plan_ids[[1L]],"projection origin plan")
    eq(g,projected[["custody"]][["destination_plan"]],plan_ids[[2L]],"projection destination plan")
    eq(g,projected[["custody"]][["origin_anchor"]],anchors[[1L]],"source-pair projection anchors ordinary origin")
    eq(g,projected[["custody"]][["inherited_slots"]],0:3,"exact source-pair inheritance extent")
    eq(g,projected[["reused"]],0L,"empty probe reuses no real computations")
    eq(g,extend(1,2),projected,"read-only single-hop reconstruction")
    save(projected,"single-hop-empty-projection.rds")

    g <- "refusals"
    refuse(g,extend(1,2,changed(2,"mu : ℝ = [1]","mu : ℝ = [2]")),"RC4_EXTENSION_COMPATIBILITY","changed Normal mean")
    refuse(g,extend(1,2,changed(2,"0.8 * statistic","0.9 * statistic")),"RC4_EXTENSION_COMPATIBILITY","changed shrinkage")
    refuse(g,extend(1,2,changed(2,"SampleMean","AlteredMean")),"RC4_EXTENSION_COMPATIBILITY","conflicting producer identity")
    refuse(g,extend(1,2,changed(2,"seed = 20260606","seed = 20260607")),"RC4_EXTENSION_COMPATIBILITY","changed random assignment seed")
    small <- resources
    small[["reserve_units"]] <- 8
    refuse(g,extend(2,3,origin_resources=small,destination_resources=small),"RC2_RESOURCE_RESERVATION","insufficient reserved capacity")
    refuse(g,extend(1,2,slots=0L),"RC4_EXTENSION_SLOTS","original slot selected for dispatch")
    damages <- file.path(out,"damaged-seal")
    stopifnot(dir.create(damages))
    file0 <- file.path(seals[[1L]],paste0(stage[[1L]],".rds"))
    bad <- readBin(file0,"raw",n=file.size(file0))
    bad[[length(bad)]] <- as.raw(bitwXor(as.integer(tail(bad,1)),1L))
    writeBin(bad,file.path(damages,basename(file0)))
    refuse(g,extend(1,2,seal=damages),"SEAL_DIGEST","corrupted origin seal bytes")

    g <- "blocker"
    ordinary <- do(2,sl_snapshot,seal_store=seals[[2L]],action="restore",anchor=anchors[[2L]])
    live <- do(2,sl_report,path=ledgers[[2L]])
    eq(g,live,ordinary,"ordinary live and anchored reconstruction")
    need(g,is.null(ordinary[["identity"]][["extension"]])&&
        !identical(ordinary[["snapshot_id"]],projected[["report"]][["snapshot_id"]]),
        "ordinary destination seal excludes the extension projection")
    ordinary_chain <- extend(2,3)
    eq(g,ordinary_chain[["custody"]][["origin_anchor"]],anchors[[2L]],"next extension accepts only the ordinary stage-two seal")
    need(g,!identical(ordinary_chain[["custody"]][["origin_tip"]],projected[["report"]][["identity"]][["prefix_tip"]]),
        "next extension from ordinary seal drops the stage-two projection lineage")
    refuse(g,extend(2,3,anchor=projected[["custody"]]),"RC4_SNAPSHOT_LABEL","projection custody is not an accepted origin anchor")
    refuse(g,extend(1,3,path=ledgers[[2L]]),"LEDGER_HEADER","stage-two ledger cannot be a stage-three append ledger")
    save(ordinary_chain,"ordinary-second-hop-empty-projection.rds")
    export_checks <- lapply(c("live","anchored"),function(mode){
        export_path <- file.path(out,paste0("ordinary-stage-two-",mode,".rds"))
        args0 <- if(mode=="live")list(path=ledgers[[2L]])else
            list(seal_store=seals[[2L]],snapshot_anchor=anchors[[2L]])
        call_export <- function(action,anchor=NULL)do.call(sl_export_report,c(api[[2L]],args0,
            list(export_path=export_path,action=action,anchor=anchor)))
        anchor <- call_export("publish")
        verified <- call_export("verify",anchor)
        view <- readRDS(export_path)[["report"]]
        need(g,isTRUE(verified[["verified"]])&&unique_names(view),"ordinary public export verifies")
        eq(g,anchor[["snapshot_id"]],ordinary[["snapshot_id"]],"public export is bound to the ordinary destination")
        need(g,is.null(view[["identity"]][["extension"]])&&
            !identical(anchor[["snapshot_id"]],projected[["report"]][["snapshot_id"]]),"public export cannot attest the composite projection")
        conflicting <- anchor
        conflicting[["snapshot_id"]] <- projected[["report"]][["snapshot_id"]]
        refuse(g,call_export("verify",conflicting),"PUBLIC_EXPORT_IDENTITY","ordinary export cannot be relabeled as a projection")
        data.frame(mode=mode,actual_snapshot=anchor[["snapshot_id"]],required_projection=projected[["report"]][["snapshot_id"]],
            ordinary_verified=TRUE,projection_exported=FALSE)
    })
    tsv(do.call(rbind,export_checks),"ordinary-export-vs-projection.tsv")
    eq(g,inventory(custody),original_bytes,"all ordinary ledger and seal bytes unchanged by probes")
    eq(g,get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE),seed,"host RNG state unchanged")
    eq(g,work[["blocked"]],0L,"no stochastic boundary reached")
    measure("custody",c(custody,damages,origin_copy))
    writeLines("NO_GO: verified RC4 projections cannot be sealed, extended as complete origins or exported through native custody.",
        file.path(out,"NO_GO_BEFORE_DISPATCH"))
    cat("A6 PREDISPATCH DIAGNOSTICS PASS. Required complete-stage custody gate fails. Stochastic dispatch withheld.\n")
}

source(file.path(source_root,"supplied.R"))
run()
