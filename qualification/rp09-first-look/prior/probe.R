# Supplied record control. This namespace and its bytes may never enter RP09 science.
args <- commandArgs(TRUE)
stopifnot(length(args) == 3L)
root <- normalizePath(args[[1L]])
lib <- normalizePath(args[[2L]])
dir.create(args[[3L]], recursive=TRUE)
out <- normalizePath(args[[3L]])
library(SimLang, lib.loc=lib)
f <- function(n) get(n, asNamespace("SimLang"), inherits=FALSE)
sha <- function(path) digest::digest(file=path, algo="sha256", serialize=FALSE)
hash <- f("sl_w1e4_hash")
stopifnot(packageVersion("SimLang") == "0.0.0.9214",
          identical(sha(f("sl_installed_manifest")()),"78d8190c4015164b357052a5e2cff0700b9baa082b3a4d2271d0855f38d20883"))
assertions <- 0L
check <- function(ok, description){
    if(!isTRUE(ok))stop(sprintf("Assertion %d: %s",assertions+1L,description),call.=FALSE)
    assertions <<- assertions+1L
}
refuses <- function(expr,code){
    failure <- tryCatch(force(expr),error=identity)
    check(inherits(failure,"error")&&(is.null(code)||identical(failure[["code"]],code)),
        paste("expected refusal",code,"received",if(inherits(failure,"error"))conditionMessage(failure)else "success"))
}
seed <- get0(".Random.seed",.GlobalEnv,inherits=FALSE)
kind <- RNGkind()
forbidden <- 0L
never <- function(...){
    forbidden <<- forbidden+1L
    stop("The deterministic custody fixture forbids scientific realization.",call.=FALSE)
}
for(name in c("sl_w4d2_core_local","sl_w4d2_native_local","sl_w4c4_unit_local",
            "sl_fixed_normal_sample_local","sl_5b_at","sl_5b_draw_local","sl_5b_step","sl_w2f2_method_local"))
    suppressMessages(trace(name,tracer=never,where=asNamespace("SimLang"),print=FALSE))

source_paths <- file.path(root,"qualification","wave4",paste0("PrecisionStudy.",c("study","execute","report"),".siml"))
sources <- lapply(source_paths,sl_read)
check(identical(unname(vapply(source_paths,sha,character(1))),
    c("c1d1bb407ce3862eeeb0dc582c1b6fd3e3bf1d5bd6ea307d03165ed0a6198901",
      "cbb5ad9fdaa48e8492fa1c16fcc938a8cf8add972944c88731271b4a64c78203",
      "ed344f09dd391545fb5668a1029192bfb31512e903681528899c7b6e9a644f38")),"exact original source bytes")
ns <- "rp09-custody-structural-control-only"
api <- c(setNames(sources,c("source","execute_source","report_source")),list(
    namespace=ns, revision="r1", capability="sequential_precision",store="results/09-precision",snapshot_label="snapshot-001"))
invoke <- function(fun,...){do.call(fun,c(api,list(...)))}
ctx <- f("sl_c6_execution_context_local")(sources[[1L]],sources[[2L]],sources[[3L]],ns,"r1",
    "sequential_precision","results/09-precision","snapshot-001",NULL)
plan <- ctx[["plan"]]; h <- plan[["identity"]]
p <- f("sl_w4d2_context_local")(plan,sources[[1L]],ctx[["profile"]],ns,"r1")
sc <- p[["scenarios"]][[1L]]
check(identical(h[["declared_units"]],600000L)&&identical(h[["config"]][["seed"]],2026L)&&length(h[["scenario_order"]])==6L,
      "original six-scenario design and mathematical policy retained with an isolated fixture namespace")

# Truth and point values are intentionally manufactured supplied controls.
# Start/end states, observations, fits and random samples are never generated.
fixture_receipt <- function(slot,task){
    u <- task[["identity"]]
    t <- u[["streams"]][[1L]]; q <- t[["record"]]
    tag <- function(label)hash(list(scope=ns,label=label,slot=slot))
    st <- list(component=t[["component"]],visibility=t[["visibility"]],slot=q[["slot"]],count=t[["count"]],
        primitive_steps=q[["request"]][["budget"]],status="Available",code=NULL,sample_sha256=tag("simulated_sample_identifier_only"),
        shape=t[["shape"]],algorithm=t[["algorithm"]])
    evidence <- list(target_sha256=hash(sc[["truth"]][["identity"]]),port=sc[["role"]][["qualifiers"]][["port"]],
        role_sha256=hash(sc[["role"]]),evaluations=h[["evaluations"]],state="Covered",reason=NULL,
        lower_bits=f("sl_a4_hex")(-1),upper_bits=f("sl_a4_hex")(1),truth_bits=f("sl_a4_hex")(0),membership=1L,
        reference_status="ExactRepresentedReference",reference_sha256=tag("supplied_reference"),
        observation_sha256=tag("observation_identifier_only"),method_sha256=tag("method_identifier_only"),inner=NULL)
    record <- list(schema="SimLang-W4D2-compact-receipt-v0.1",plan_id=plan[["plan_id"]],task_id=task[["task_id"]],
        native_plan_id=h[["native_plan_id"]],slot=slot,unit=list(study=h[["study"]],scenario=u[["selector"]][["scenario"]],
        replicate=u[["selector"]][["replicate"]]),capability="sequential_precision",streams=list(st),evidence=evidence,
        native_receipt_sha256=tag("supplied_equivalent_record"),ideal_law_exactness=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
    list(record=record,sha256=hash(record))
}
events <- function(n)sprintf("ledger/e-%08d.rds",seq_len(n))
ordered_paths <- function(n)c("binding.rds","ledger/header.rds",events(n))
validate_inventory <- function(path,n){
    if(!dir.exists(path)||nzchar(Sys.readlink(path)))stop("fixture root missing or linked")
    if(!identical(sort(list.files(path,all.files=TRUE,no..=TRUE)),c("binding.rds","ledger"))||
       !dir.exists(file.path(path,"ledger"))||nzchar(Sys.readlink(file.path(path,"ledger"))))
        stop("fixture path inventory inconsistent")
    rel <- ordered_paths(n)
    if(!identical(sort(list.files(file.path(path,"ledger"),all.files=TRUE,no..=TRUE)),
                   sort(sub("^ledger/","",rel[-1L]))))stop("fixture event inventory inconsistent")
    full <- file.path(path,rel)
    info <- file.info(full)
    if(anyNA(info[["size"]])||any(info[["isdir"]] | info[["size"]]<=0L | info[["size"]]>1024L^2)||
       any(nzchar(Sys.readlink(full))))stop("fixture file type or size inconsistent")
    data.frame(path=rel,bytes=info[["size"]],sha256=unname(vapply(full,sha,character(1))),stringsAsFactors=FALSE)
}
write_tsv <- function(x,file)write.table(x,file,quote=FALSE,row.names=FALSE,sep="\t")
same_file_data <- function(a,b)identical(a,b)
check_archive <- function(path,boundary,expected_id,manifest,expected_manifest){
    if(!identical(sha(manifest),expected_manifest)||!identical(sha(boundary),expected_id))stop("independent producer anchor differs")
    a <- read.delim(manifest,colClasses=c("character","numeric","character"))
    point <- read.delim(boundary,colClasses="character")
    if(nrow(point)!=1L || !identical(point[["inventory"]],expected_manifest)||
       !identical(point[["build"]],sha(f("sl_installed_manifest")()))||!identical(point[["plan"]],plan[["plan_id"]])||
       !same_file_data(validate_inventory(path,as.integer(point[["events"]])),a))stop("anchored store identity differs")
    point
}
clone_store <- function(from,to,paths){
    dir.create(to);dir.create(file.path(to,"ledger"))
    check(all(file.copy(file.path(from,paths),file.path(to,paths))),"copy every supplied event byte")
    invisible(to)
}
timings <- list()
account_time <- function(stage,part,expr){
    t0 <- proc.time()
    res <- force(expr)
    delta <- proc.time()-t0
    timings[[length(timings)+1L]] <<- data.frame(stage=stage,part=part,elapsed_seconds=unname(delta[["elapsed"]]),
        user_seconds=unname(delta[["user.self"]]),system_seconds=unname(delta[["sys.self"]]))
    write_tsv(do.call(rbind,timings),file.path(out,"timing.tsv"))
    res
}
independent_grid <- function(N,K){
    j <- as.double(0:10000);m<-N/1000;d<-10*K-m*j
    g <- j[1000*(d*d-60*abs(d))<=18*m*j*(10000-j)]
    as.integer(c(max(0,min(g)-1),min(10000,max(g)+1)))
}

active <- file.path(out,"active-fixture")
state <- invoke(sl_execute,path=active,action="start")[["state"]]
archive_bytes <- list();prior_anchor <- "GENESIS";last <- NULL
stage_rows <- list();versions <- character()
for(stage in 1:3){
    prior <- (stage-1L)*1000L
    n <- stage*1000L
    # Append only supplied objects. Native public run/run_look is deliberately never called.
    tasks <- account_time(stage,"fixture descriptor and receipt assembly",{
        lapply(seq.int(prior,n-1L),function(slot){
            task <- f("sl_w4d1_task_local")(plan,slot)
            list(slot=slot,task=task,receipt=fixture_receipt(slot,task))
        })
    })
    state <- account_time(stage,"native structural validation and durable event append",{
        for(entry in tasks){
            slot<-entry[["slot"]]
            state <- f("sl_w4d3_append_local")(file.path(active,"ledger"),plan,p,state,"begin",slot,1L,list(retry=FALSE))
            state <- f("sl_w4d3_append_local")(file.path(active,"ledger"),plan,p,state,"finish",slot,1L,entry[["receipt"]])
        }
        state
    })
    row <- state[["monitors"]][[1L]]; b <- row[["last_qualified_look"]]
    check(identical(c(b[["lower_tick"]],b[["upper_tick"]]),independent_grid(n,n)),"exact independent all-covered test grid")
    expected_status <- if(stage==3L)"PrecisionAchieved"else"AwaitingLook"
    expected_next <- if(stage!=3L)n+1000L else NULL
    check(identical(row[["status"]],expected_status)&&identical(row[["next_look"]],expected_next),"successive native controller fixture transitions")
    versions <- c(versions,vapply(tasks,function(x)x[["receipt"]][["sha256"]],character(1)))
    inventory <- account_time(stage,"inventory and SHA-256",validate_inventory(active,2L*n))
    if(stage>1L)check(same_file_data(inventory[seq_len(nrow(archive_bytes[[stage-1L]])),],archive_bytes[[stage-1L]]),"whole parent inventory immutable")
    archive_bytes[[stage]] <- inventory
    archive <- file.path(out,paste0("read-only-fixture-",stage))
    account_time(stage,"copy exact store",clone_store(active,archive,inventory[["path"]]))
    manifest <- file.path(out,paste0("fixture-inventory-",stage,".tsv"))
    write_tsv(inventory,manifest)
    boundary <- file.path(out,paste0("fixture-boundary-",stage,".tsv"))
    producer_report <- account_time(stage,"native report reconstruction on producer",invoke(sl_report,path=active))
    write_tsv(data.frame(schema="rp09-structural-fixture-only",build=sha(f("sl_installed_manifest")()),plan=plan[["plan_id"]],
        binding=ctx[["binding"]][["binding_id"]],events=2L*n,tip=state[["tip"]],snapshot=producer_report[["identity"]][["snapshot_id"]],
        parent=prior_anchor,inventory=sha(manifest)),boundary)
    expected_anchor <- sha(boundary); expected_manifest <- sha(manifest)
    meta <- account_time(stage,"independent archive file validation",check_archive(archive,boundary,expected_anchor,manifest,expected_manifest))
    check(identical(meta[["parent"]],prior_anchor),"independent predecessor anchor carried forward")
    restored <- account_time(stage,"public restore and full ledger validation",invoke(sl_execute,path=archive,action="restore"))
    check(identical(restored[["state"]],state)&&identical(restored[["tip"]],meta[["tip"]])&&
          identical(restored[["binding_id"]],meta[["binding"]]),"native restore agrees with anchored tip, binding, entire state and receipts")
    check(identical(vapply(restored[["state"]][["terminal"]][seq_len(n)],`[[`,character(1),"sha256"),versions),
          "ordered original fixture receipt hashes preserved")
    rr <- restored[["state"]][["terminal"]][seq_len(n)]
    check(identical(vapply(rr,function(x)x[["record"]][["streams"]][[1L]][["slot"]],integer(1)),seq_len(n)-1L)&&
          all(vapply(rr,function(x)x[["record"]][["streams"]][[1L]][["primitive_steps"]]==40L,logical(1))),
          "all fixture slot assignments and represented budgets preserved")
    projected <- account_time(stage,"public report on independently authenticated store",invoke(sl_report,path=archive))
    check(identical(projected,producer_report)&&identical(projected[["identity"]][["snapshot_id"]],meta[["snapshot"]]),
          "full native report matches archived producer and snapshot")
    cells <- projected[["rows"]][[1L]][["cells"]]
    check(identical(projected[["status"]],"AdaptiveInProgress")&&!projected[["scientific_admission"]]&&!projected[["dispatch_authorized"]]&&
          identical(cells[["U"]][["status"]],"Withheld")&&is.null(cells[["U"]][["value"]])&&is.null(cells[["U"]][["denominator"]]),
          "global status and unsupported stopped MCSE remain scoped")
    if(stage==3L){
        check(identical(cells[["C"]][["status"]],"AvailableAtConditionalStop")&&identical(cells[["C"]][["value"]],1)&&
              identical(cells[["C"]][["denominator"]],3000L),"actual reporting function projected supplied terminal C with its N")
        check(all(vapply(projected[["rows"]][-1L],function(r)r[["recorded"]]==0L,logical(1))),"other five fixture scenarios untouched")
        refuses(f("sl_w4d3_guard_local")(restored[["state"]],plan,3000L),"W4_LEDGER_PREFIX")
    }else check(identical(cells[["C"]][["status"]],"Withheld")&&is.null(cells[["C"]][["denominator"]]),"C withheld at nonterminal fixture looks")
    export <- file.path(out,paste0("fixture-report-",stage,".rds"))
    report_anchor <- account_time(stage,"public report publish",invoke(sl_export_report,path=active,
        export_path=export,action="publish"))
    v <- account_time(stage,"public report verify from independent store copy",invoke(sl_export_report,path=archive,
        export_path=export,action="verify",anchor=report_anchor))
    check(isTRUE(v[["verified"]])&&identical(report_anchor[["snapshot_id"]],meta[["snapshot"]]),"native export verifies against anchored store")
    check(same_file_data(validate_inventory(archive,2L*n),inventory),"read-only archive after scientific projection")
    if(stage>=2L)refuses(f("sl_c5_seal_event_bytes_local")(file.path(archive,"ledger"),state),"SEAL_SCOPE")
    if(stage==1L){
        ready <- f("sl_c5_seal_event_bytes_local")(file.path(archive,"ledger"),state)
        check(length(ready)==2001L,"native seal event capture accepts first fixture look at 2000 events")
        rm(ready)
    }
    stage_rows[[stage]] <- data.frame(stage=stage,manufactured_records=n,events=2L*n,
        disposition=expected_status,tick_width=b[["width_ticks"]],ledger_and_binding_bytes=sum(inventory[["bytes"]]),
        export_bytes=file.info(export)[["size"]],assertions=assertions,anchor=expected_anchor,
        snapshot=meta[["snapshot"]],tip=meta[["tip"]])
    write_tsv(do.call(rbind,stage_rows),file.path(out,"stages.tsv"))
    cat("SUPPLIED CUSTODY",stage,"fixture records",n,"events",2L*n,"disposition",expected_status,"export verified\n");flush.console()

    if(stage<3L){
        resumed <- file.path(out,paste0("resumed-fixture-",stage))
        clone_store(archive,resumed,inventory[["path"]])
        check_archive(resumed,boundary,expected_anchor,manifest,expected_manifest)
        active <- resumed
        # Append uses the structurally restored state on an authenticated working copy.
        state <- restored[["state"]]
    }
    last<-list(active=active,archive=archive,boundary=boundary,expected_anchor=expected_anchor,manifest=manifest,
        expected_manifest=expected_manifest,export=export,report_anchor=report_anchor,inventory=inventory)
    prior_anchor <- expected_anchor
}

verify_last <- function(path,boundary=last[["boundary"]],manifest=last[["manifest"]]){
    check_archive(path,boundary,last[["expected_anchor"]],manifest,last[["expected_manifest"]])
}
copy <- file.path(out,"tamper-control")
clone_store(last[["archive"]],copy,last[["inventory"]][["path"]])
a <- file.path(copy,"ledger",sprintf("e-%08d.rds",6000L))
b <- file.path(copy,"ledger",sprintf("e-%08d.rds",5999L))
backup <- file.path(out,"fixture-last-event-backup")
check(file.copy(a,backup),"retain final event for refusal controls")
unlink(a);unlink(b)
# This previous complete prefix can satisfy native structural validation by itself.
rolled<-invoke(sl_execute,path=copy,action="restore")
check(rolled[["sequence"]]==5998L&&rolled[["recorded"]]==2999L,"stale but internally coherent live prefix exists")
refuses(verify_last(copy),NULL)
refuses(invoke(sl_export_report,path=copy,export_path=last[["export"]],action="verify",anchor=last[["report_anchor"]]),"PUBLIC_EXPORT_IDENTITY")
check(all(file.copy(file.path(last[["archive"]],"ledger",basename(c(b,a))),c(b,a))),"restore fixture copies for mutation controls")
x <- readRDS(backup);x[["record"]][["detail"]][["record"]][["streams"]][[1L]][["slot"]] <- 1L
x[["record"]][["detail"]][["sha256"]] <- hash(x[["record"]][["detail"]][["record"]]);x[["sha256"]]<-hash(x[["record"]])
saveRDS(x,a,version=3,compress=FALSE)
refuses(verify_last(copy),NULL)
refuses(invoke(sl_execute,path=copy,action="restore"),"W4_COMPACT_STRUCTURE")
sub_manifest <- file.path(out,"fixture-false-inventory.tsv")
write_tsv(validate_inventory(copy,6000L),sub_manifest)
sub_boundary <- file.path(out,"fixture-false-boundary.tsv")
forged <- read.delim(last[["boundary"]],colClasses="character")
forged[["inventory"]] <- sha(sub_manifest);forged[["tip"]]<-x[["sha256"]];write_tsv(forged,sub_boundary)
refuses(verify_last(copy,sub_boundary,sub_manifest),NULL)
check(file.copy(backup,a,overwrite=TRUE),"restore original fixture event bytes")
extra <- file.path(copy,"ledger",".simlang-w1g3-uncommitted-fixture")
check(file.create(extra),"create orphan file for archive refusal")
refuses(verify_last(copy),NULL)
unlink(extra)
check(file.copy(a,sub_manifest,overwrite=TRUE),"copy final fixture event for link test")
unlink(a)
check(file.symlink(sub_manifest,a),"fixture symlink constructed")
refuses(verify_last(copy),NULL)
unlink(a);check(file.copy(backup,a),"restore exact fixture bytes after link refusal")
verify_last(copy)
disallowed <- api;disallowed[["namespace"]]<-"wave4"
refuses(do.call(sl_execute,c(disallowed,list(path=copy,action="restore"))),"PUBLIC_STORE_BINDING")
refuses(invoke(sl_execute,path=copy,action="restore",checkpoint_anchor=list(sha256=last[["expected_anchor"]])),"PUBLIC_ORIGIN_ANCHOR")
check(forbidden==0L&&identical(seed,get0(".Random.seed",.GlobalEnv,inherits=FALSE))&&identical(kind,RNGkind()),
      "zero native sampling, scientific evaluation or RNG transitions")
cat("STRUCTURAL CUSTODY PASS.",assertions,"assertions. 3000 supplied schema controls in 6000 events, zero scientific units, no scientific receipt reuse.\n")
