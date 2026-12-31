args <- commandArgs(TRUE)
stopifnot(length(args)%in%c(6L,7L),args[[6L]]%in%c("preflight","execute","resume"),
    (length(args)==7L)==identical(args[[6L]],"resume"))
root <- normalizePath(args[[1L]])
out <- normalizePath(args[[2L]])
lib <- normalizePath(args[[3L]])
qualified <- normalizePath(args[[4L]])
custody <- normalizePath(args[[5L]])
mode <- args[[6L]]
prefix <- if(mode=="resume")normalizePath(args[[7L]])else NULL
library(SimLang,lib.loc=lib)
ns <- asNamespace("SimLang")
f <- function(n)get(n,envir=ns,inherits=FALSE)
hash <- f("sl_w1e4_hash")
sha <- function(p)digest::digest(file=p,algo="sha256",serialize=FALSE)
checks <- 0L
need <- function(ok,label){
    if(!isTRUE(ok))stop(sprintf("A5 pilot assertion %d failed: %s",checks+1L,label),call.=FALSE)
    checks <<- checks+1L
}
put <- function(x,n)saveRDS(x,file.path(out,n))
tab <- function(x,n)write.table(x,file.path(out,n),sep="\t",quote=FALSE,row.names=FALSE,na="")
runner <- function(n,...)do.call(f(n),list(...))
here <- file.path(root,"qualification/a5-pilot")
source(file.path(here,"independent.R"))
source(file.path(here,"report-audit.R"))
python <- function(kind,path,log){
    notes <- system2("python3",shQuote(c(file.path(here,"independent.py"),kind,path)),
        stdout=TRUE,stderr=TRUE)
    cat(notes,sep="\n",file=file.path(out,log),append=TRUE)
    need(is.null(attr(notes,"status")),paste("independent",kind,paste(notes,collapse=" ")))
}
assert_absent <- function(x,fields){
    if(!is.list(x))return(TRUE)
    !any(names(x)%in%fields)&&all(vapply(x,assert_absent,logical(1),fields=fields))
}

source_file <- file.path(root,"qualification/a5/A5_ConditionalFailureAware.siml")
native <- sl_read(source_file)
resources <- list(max_scenarios=8,max_units=32,max_streams=64,max_elements_per_unit=11,
    max_observations=272,max_elements=272,max_primitives=304,max_methods=96,max_shared=32,
    max_fits=0,max_attempts=1,reserve_units=0)
namespace <- "a5-conditional-failure-aware"
profile <- "certified_scalar_r1"
public <- list(source=native,execute_source=NULL,report_source=NULL,namespace=namespace,
    revision="r1",capability="common_probability",store="results/a5-conditional-failure-aware",
    snapshot_label="a5-conditional-failure-aware",resources=resources,evaluation_profile=profile)
budget <- c(units=32,attempts=32,latent=32,responses=240,shared=32,methods=96,primitives=304,fits=0)
meter <- new.env()
meter[["used"]] <- setNames(numeric(length(budget)),names(budget))
meter[["limit"]] <- meter[["used"]]
meter[["enabled"]] <- FALSE
meter[["slot"]] <- NA_integer_
meter[["recorded"]] <- 0L
attempted <- integer()
unit_audits <- vector("list",32L)
total_start <- proc.time()
host_seed <- get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
host_kind <- RNGkind()

account <- function(){
    tab(as.data.frame(c(as.list(meter[["used"]]),list(recorded_units=meter[["recorded"]],
        independently_verified=sum(!vapply(unit_audits,is.null,logical(1))),optimizer_calls=0L,
        retries=0L,replacements=0L,scientific_replays=0L,assertions=checks))),"computational-accounting.tsv")
}
bump <- function(field,n=1){
    used <- meter[["used"]][[field]]+n
    need(isTRUE(meter[["enabled"]])&&used<=meter[["limit"]][[field]]&&used<=budget[[field]],
        paste("dispatch gate and work ceiling",field,used))
    meter[["used"]][[field]] <- used
}
trace_call <- function(name,enter){
    invisible(suppressMessages(trace(name,tracer=enter,where=ns,print=FALSE)))
}
trace_call("sl_5b_step",quote(bump("primitives")))
trace_call("sl_rc2_unit_local",quote({
    need(identical(slot,meter[["slot"]]),"only the contiguous selected slot may execute")
    bump("units")
}))
trace_call("sl_rc2_sample_local",quote({
    actual <- if(identical(id,"generated:B"))"B"else if(identical(id,"generated:Y"))"Y"else"unknown"
    task <- tasks[[meter[["slot"]]+1L]]
    need(actual%in%c("B","Y")&&identical(stream,task[["streams"]][[actual]])&&
        identical(count,stream[["count"]]),"only the allocated sampler call may execute")
    bump(if(actual=="B")"latent"else"responses",count)
}))
trace_call("sl_rc1_shared_realize_local",quote(bump("shared")))
trace_call("sl_m1_realize_method_local",quote(bump("methods")))
for(n in c("sl_rc2_fit_from_state_local","sl_regression_fit_local","sl_regression_host_local","sl_w3d3_fit_local"))
    trace_call(n,quote(bump("fits")))
trace_call("sl_c5_executor_reason",quote({
    put(list(slot=meter[["slot"]],message=conditionMessage(q),code=q[["code"]],
        consumed=meter[["used"]]),"native-executor-failure.rds")
    cat("Native executor stopped at slot",meter[["slot"]],conditionMessage(q),"\n")
}))

predispatch <- function(){
    need(identical(as.character(packageVersion("SimLang")),"0.0.0.9213"),"exact qualified version")
    need(sha(f("sl_installed_manifest")())=="1db3bf98f85ef451b74a9864e1aace0dec63cd23b50cebee8c64890fb8981a9d",
        "exact installed source manifest")
    need(sha(source_file)=="e9e36d50a8d69fbd459ec99483907cf3af586f4edb2b69653751f0d44dbf03a3",
        "frozen native study hash")
    life <<- f("sl_rc2_lifecycle_local")(native,namespace,"r1",resources=resources,evaluation_profile=profile)
    plan <<- life[["context"]][["plan"]]
    h <- plan[["identity"]]
    retained <- readRDS(file.path(qualified,"original-prospective.rds"))
    must_equal(plan,retained[["validation"]][["contract"]],"complete exact prospective plan including allocation")
    must_equal(plan[["plan_id"]],"56dcc8b508930919096f902b0f8e6b5e1cd849da010e1f136b6c63ec79d38b17",
        "qualified plan ID")
    binding <- do.call(sl_bind_requests,public)
    must_equal(binding,retained,"exact qualified native request and plan binding")
    must_equal(binding[["request_id"]],"e58f9b1ae062957f6205a3712313b22758b746c44ecbbdb820e7b78e01bf30da",
        "qualified request ID")
    put(binding,"authenticated-binding.rds")
    must_equal(h[["resources"]][["limits"]],resources,"exact resource limits")
    need(h[["replication"]][["seed"]]==20260505L&&h[["declared_units"]]==32L&&
        h[["declared_streams"]]==64L&&length(h[["scenario_order"]])==8L&&length(h[["methods"]])==3L&&
        length(h[["evaluations"]])==29L&&!plan[["dispatch_authorized"]],"frozen design inventory")
    must_equal(h[["environment"]],list(R=R.version.string,platform=R.version[["platform"]],
        arch=R.version[["arch"]]),"same Linux/R environment")
    work <- h[["resources"]][["declared_work"]]
    must_equal(unlist(work,use.names=FALSE),c(272,272,304,96,32,0),"declared total work")
    columns <<- life[["header"]][["request"]][["columns"]]
    must_equal(columns,retained[["request"]][["columns"]],"frozen evaluation order")
    sources <- h[["information"]][["policy"]][["sources"]]
    sources_id <- vapply(sources,function(x)x[["id"]],character(1))
    classes <- vapply(sources,function(x)x[["class"]],character(1))
    must_equal(unname(sub(".*:factor1:","",sources_id[classes=="public"])),"n","only n public")
    for(k in c(":factor4:beta$",":factor3:tau$",":local1:B$")){
        need(any(grepl(k,sources_id))&&all(classes[grepl(k,sources_id)]=="generator_private"),
            paste("protected design or latent variable",k))
    }
    # Grant entries key the consumer and source tokens.
    policy <- h[["information"]][["policy"]]
    for(g in policy[["grants"]]){
        key <- f("sl_key_token")(g[["consumer"]])
        consumer <- policy[["consumers"]][[key]]
        source <- policy[["sources"]][[g[["source"]]]]
        need(!is.null(consumer)&&!is.null(source),"registered information grant endpoints")
        if(identical(consumer[["role"]],"method"))
            need(!source[["class"]]%in%c("generator_private","evaluation_only"),"ordinary method grant boundary")
    }
    tasks <<- lapply(0:31,function(i)f("sl_rc2_task_local")(plan,i))
    need(length(unique(vapply(tasks,function(t)hash(t[["unit"]]),character(1))))==32L,"unique units")
    allocation <- do.call(rbind,lapply(tasks,function(t){
        u <- t[["unit"]]
        b <- h[["blocks"]][[u[["scenario"]]]]
        n <- read_premises(b)[["n"]]
        i <- t[["slot"]]
        need(b[["replications"]]==4L&&u[["replicate"]]==i-b[["first_slot"]]+1L,"scenario replication")
        must_equal(names(t[["streams"]]),c("B","Y"),"fixed stream order")
        do.call(rbind,lapply(names(t[["streams"]]),function(k){
            s <- t[["streams"]][[k]]
            expected_slot <- 2L*i+as.integer(k=="Y")
            rec <- s[["record"]]
            must_equal(rec,h[["allocation"]][["records"]][[expected_slot+1L]],"immutable allocation")
            need(rec[["slot"]]==expected_slot&&s[["count"]]==if(k=="B")1L else n,"allocation count")
            must_equal(s[["law"]],if(k=="B")"Normal"else"Poisson","source sampling family")
            must_equal(s[["visibility"]],if(k=="B")"private"else"observed","draw visibility")
            need(s[["primitive_bound"]]==if(k=="B")2L else n,"per-stream primitive reservation")
            data.frame(scientific_slot=i,scenario=match(u[["scenario"]],h[["scenario_order"]]),
                replicate=u[["replicate"]],n=n,component=k,stream_slot=expected_slot,
                algorithm=if(k=="B")"normal-box-muller-represented-v1"else"poisson-inverse-cdf-v1",
                allocated_steps=s[["primitive_bound"]],unit_sha256=hash(u),allocation_sha256=hash(rec))
        }))
    }))
    must_equal(allocation[["stream_slot"]],0:63,"complete immutable stream roster")
    need(sum(allocation[["allocated_steps"]])==304&&sum(allocation[["allocated_steps"]][allocation[["component"]]=="Y"])==240,
        "overall native RNG budget")
    tab(allocation,"allocation.tsv")
    refs <- do.call(rbind,lapply(seq_along(h[["scenario_order"]]),function(i){
        sid <- h[["scenario_order"]][[i]]
        p <- read_premises(h[["blocks"]][[sid]])
        cert <- h[["references"]][[sid]][[1L]]
        r <- cert[["record"]]
        must_equal(r[["target"]][["scope"]][["scenario"]],sid,"registered target scope")
        must_equal(cert[["sha256"]],hash(r),"reference certificate digest")
        must_equal(r[["form"]],"Bounded","qualified numerical target form")
        data.frame(scenario=i,n=p[["n"]],q=p[["beta"]]+p[["tau"]]^2/2,
            lo=r[["enclosure_bits"]][[1L]],hi=r[["enclosure_bits"]][[2L]],
            point=r[["representative_bits"]],certificate=cert[["sha256"]])
    }))
    tab(refs,"reference-certificates.tsv")
    python("references",file.path(out,"reference-certificates.tsv"),"independent-certificates.log")
    for(m in c("live","anchored")){
        anchor <- readRDS(file.path(custody,paste0(m,"-public-anchor.rds")))
        check <- readRDS(file.path(custody,paste0(m,"-public-verification.rds")))
        must_equal(check[["anchor"]],anchor,"retained custody verifier anchor")
        need(isTRUE(check[["verified"]])&&sha(file.path(custody,"deterministic-report-exports",paste0(m,".rds")))==
            anchor[["sha256"]],"retained populated export digest and verification")
    }
    a0 <- read.delim(file.path(args[[5L]],"..","failed-supplied","supplied-accounting.tsv"))
    a1 <- read.delim(file.path(qualified,"supplied-accounting.tsv"))
    a2 <- read.delim(file.path(qualified,"custody-accounting.tsv"))
    a3 <- read.delim(file.path(custody,"custody-accounting.tsv"))
    need(a0[["shared"]]+a1[["shared"]]==9L&&a0[["methods"]]+a1[["methods"]]==27L&&
        a1[["assertions"]]==1731L&&a1[["supplied"]]==8L,"authorized aggregate supplied recovery")
    need(a2[["attempts"]]+a3[["attempts"]]==2L&&a2[["units"]]+a3[["units"]]==2L&&
        a2[["shared"]]+a3[["shared"]]==2L&&a2[["methods"]]+a3[["methods"]]==6L&&
        a3[["completed"]]==2L&&a3[["assertions"]]==1109L,"authorized aggregate deterministic custody")
    inherited <- rbind(a0,a1,a2,a3)
    need(sum(inherited[["rng"]])==0L&&sum(inherited[["fits"]])==0L&&sum(inherited[["replays"]])==0L,
        "retained evidence used no stochastic sampling, fits or science replays")
    tab(cbind(run=c(53046356950,53047978875,53047978875,53049302952),inherited),"inherited-accounting.tsv")
    need(all(meter[["used"]]==0)&&identical(RNGkind(),host_kind)&&
        identical(get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE),host_seed),"zero predispatch science")
    writeLines("A5 PREDISPATCH PASS",file.path(out,"PREDISPATCH_PASS"))
    cat("A5 PREDISPATCH PASS.",checks,"assertions, package/plan/request/64 streams authenticated.\n")
}

measure <- function(label,state){
    bytes <- function(p)sum(file.info(list.files(p,recursive=TRUE,full.names=TRUE,all.files=TRUE))[["size"]],
        na.rm=TRUE)
    mem <- if(file.exists("/proc/self/status"))grep("^Vm(HWM|RSS):",readLines("/proc/self/status",warn=FALSE),value=TRUE)else ""
    data.frame(stage=label,elapsed_s=unname((proc.time()-total_start)[["elapsed"]]),
        events=state[["sequence"]],recorded=sum(state[["status"]]=="Recorded"),ledger_bytes=bytes(ledger),
        checkpoint_bytes=bytes(checkpoints),export_bytes=bytes(exports),memory=gsub("[[:space:]]+"," ",paste(mem,collapse="; ")))
}

run <- function(){
    on.exit(account())
    predispatch()
    if(mode=="preflight")return(invisible(TRUE))
    ledger <<- file.path(out,"ledger")
    checkpoints <<- file.path(out,"checkpoints")
    exports <<- file.path(out,"report-exports")
    need(!file.exists(ledger)&&dir.create(checkpoints)&&dir.create(exports),"fresh single authorized ledger")
    scans <- function()f("sl_c5_event_scan_local")(ledger,plan,life[["header"]],life[["validator"]])
    sizes <- list()
    add_sizes <- function(label,s){
        sizes[[length(sizes)+1L]] <<- measure(label,s)
        tab(do.call(rbind,sizes),"resource-measurements.tsv")
    }
    verify_report <- function(x,label){
        check <- audit_report(x,unit_audits,label)
        tab(check[["summary"]],paste0(label,"-acceptance-matrix.tsv"))
        if(!is.null(check[["bounds"]])){
            name <- paste0(label,"-reference-loss-evidence.tsv")
            tab(check[["bounds"]],name)
            python("losses",file.path(out,name),paste0(label,"-exact-loss-verification.log"))
        }
    }
    checkpoint <- function(stage,s,publish,retained=FALSE){
        meter[["enabled"]] <- FALSE
        folder <- file.path(checkpoints,stage)
        original_files <- sort(list.files(ledger,full.names=TRUE))
        before <- vapply(original_files,sha,character(1))
        if(retained){
            need(file.copy(file.path(prefix,"checkpoints",stage),checkpoints,recursive=TRUE),
                "copy exact original early checkpoint")
            a <- readRDS(file.path(prefix,paste0(stage,"-checkpoint-anchor.rds")))
        }else{
            need(dir.create(folder),"new checkpoint directory")
            a <- do.call(sl_snapshot,c(public,list(seal_store=folder,action="seal",path=ledger)))
        }
        put(a,paste0(stage,"-checkpoint-anchor.rds"))
        x <- do.call(sl_snapshot,c(public,list(seal_store=folder,action="restore",anchor=a)))
        if(retained)must_equal(x,readRDS(file.path(prefix,paste0(stage,"-native-report.rds"))),
            "restored exact original early report")
        must_equal(x[["identity"]][["prefix_tip"]],s[["tip"]],"checkpoint ledger tip")
        must_equal(x[["identity"]][["sequence"]],s[["sequence"]],"checkpoint ledger sequence")
        must_equal(x[["identity"]][["receipt_versions"]],lapply(s[["terminal"]],function(z)z[["sha256"]]),
            "checkpoint effective receipt hashes")
        put(x,paste0(stage,"-native-report.rds"))
        verify_report(x,stage)
        if(publish){
            results <- list()
            for(m in c("live","anchored")){
                args0 <- if(m=="live")list(path=ledger)else list(seal_store=folder,snapshot_anchor=a)
                path <- file.path(exports,paste0(stage,"-",m,".rds"))
                pub <- do.call(sl_export_report,c(public,args0,list(action="publish",export_path=path)))
                put(pub,paste0(stage,"-",m,"-anchor.rds"))
                v <- do.call(sl_export_report,c(public,args0,list(action="verify",export_path=path,anchor=pub)))
                put(v,paste0(stage,"-",m,"-verification.rds"))
                z <- readRDS(path)
                need(isTRUE(v[["verified"]])&&identical(v[["anchor"]],pub)&&identical(sha(path),pub[["sha256"]]),
                    paste(stage,m,"same-build export verification and bytes"))
                need(unique_fields(z)&&assert_absent(z[["report"]],
                    c("private_inputs","latent","rate","numerators","observation","records","premises")),
                    paste(stage,m,"unique report fields and protected draw custody"))
                must_equal(z[["report"]][["rows"]],x[["rows"]],paste(stage,m,"same scientific report"))
                must_equal(z[["report"]][["identity"]][["receipt_versions"]],x[["identity"]][["receipt_versions"]],
                    paste(stage,m,"receipt custody"))
                must_equal(pub[["snapshot_id"]],x[["snapshot_id"]],paste(stage,m,"snapshot identity"))
                need(z[["report"]][["attempts"]]==sum(s[["attempts"]])&&
                    z[["report"]][["recorded"]]==sum(s[["status"]]=="Recorded"),"export recorded and attempt counters")
                results[[m]] <- data.frame(stage=stage,mode=m,sha256=pub[["sha256"]],
                    snapshot_id=pub[["snapshot_id"]],report_id=pub[["report_id"]],verified=v[["verified"]],
                    recorded=z[["report"]][["recorded"]],bytes=file.size(path))
                tab(do.call(rbind,results),paste0(stage,"-public-export-verification.tsv"))
            }
        }
        must_equal(vapply(original_files,sha,character(1)),before,"ledger bytes invariant during reporting")
        must_equal(scans(),s,"readonly checkpoint preserves effective state")
        add_sizes(paste0(stage,"-verified"),s)
        cat("A5",stage,"checkpoint and scientific report verified. Recorded",sum(s[["status"]]=="Recorded"),"\n")
    }
    dispatch <- function(slot){
        meter[["slot"]] <- slot
        need(!slot%in%attempted&&isTRUE(meter[["enabled"]]),"one attempt for each planned slot")
        attempted <<- c(attempted,slot)
        bump("attempts")
        account()
        raw <- f("sl_rc2_unit_local")(life[["context"]],slot)
        put(raw,sprintf("native-unit-%02d.rds",slot))
        raw
    }
    after_slot <- function(s,slot){
        meter[["recorded"]] <- sum(s[["status"]]=="Recorded")
        raw <- s[["terminal"]][[slot+1L]]
        must_equal(raw,readRDS(file.path(out,sprintf("native-unit-%02d.rds",slot))),"ledger equals raw scientific receipt")
        audit <- audit_unit(raw,tasks[[slot+1L]])
        name <- sprintf("stream-audit-%02d.tsv",slot)
        tab(audit[["streams"]],name)
        python("rng",file.path(out,name),"independent-randomization.log")
        unit_audits[slot+1L] <<- list(audit)
        put(unit_audits,"independent-unit-audits.rds")
        account()
        cat("A5 scientific slot",slot,"recorded and independently verified.\n")
        TRUE
    }
    if(mode=="resume"){
        must_equal(do.call(sl_bind_requests,public),
            readRDS(file.path(prefix,"authenticated-binding.rds")),"exact stopped binding")
        p <- read.delim(file.path(prefix,"computational-accounting.tsv"))
        usage <- c(units=4,attempts=4,latent=4,responses=40,shared=4,methods=12,primitives=48,fits=0)
        need(nrow(p)==1L&&identical(as.double(unlist(p[names(usage)])),unname(usage))&&
            p[["recorded_units"]]==4L&&p[["independently_verified"]]==4L&&
            all(unlist(p[c("optimizer_calls","retries","replacements","scientific_replays")])==0),
            "exact stopped pilot work accounting")
        original_files <- list.files(file.path(prefix,"ledger"))
        must_equal(sort(original_files),sort(c("header.rds",sprintf("e-%06d.rds",1:8))),
            "exact stopped ledger inventory")
        need(dir.create(ledger)&&all(file.copy(file.path(prefix,"ledger",original_files),ledger)),
            "copy exact original ledger")
        prefix_hashes <- setNames(vapply(file.path(prefix,"ledger",original_files),sha,character(1)),original_files)
        must_equal(unname(vapply(file.path(ledger,original_files),sha,character(1))),unname(prefix_hashes),
            "copied prefix bytes")
        tab(data.frame(file=names(prefix_hashes),sha256=unname(prefix_hashes)),"retained-ledger-prefix.tsv")
        state <- scans()
        must_equal(state[["status"]],c(rep("Recorded",4L),rep("Pending",28L)),"four recorded and 28 pending")
        must_equal(state[["attempts"]],c(rep(1L,4L),integer(28L)),"no interrupted or repeated slot")
        meter[["used"]] <- usage
        meter[["recorded"]] <- 4L
        attempted <- 0:3
        prior_audits <- readRDS(file.path(prefix,"independent-unit-audits.rds"))
        for(slot in 0:3){
            n <- sprintf("native-unit-%02d.rds",slot)
            need(file.copy(file.path(prefix,n),out),"copy authentic scientific receipt")
            raw <- state[["terminal"]][[slot+1L]]
            must_equal(raw,readRDS(file.path(out,n)),"copied raw receipt and retained ledger")
            audit <- audit_unit(raw,tasks[[slot+1L]])
            must_equal(audit,prior_audits[[slot+1L]],"independently verified early unit preserved")
            unit_audits[slot+1L] <- list(audit)
            name <- sprintf("stream-audit-%02d.tsv",slot)
            need(file.copy(file.path(prefix,name),out),"copy retained randomization evidence")
            python("rng",file.path(out,name),"independent-randomization.log")
        }
        put(unit_audits,"independent-unit-audits.rds")
        account()
        add_sizes("authenticated-early-prefix",state)
        checkpoint("early",state,TRUE,retained=TRUE)
    }else{
        state <- f("sl_c5_event_start_local")(ledger,life[["header"]])
        add_sizes("start",state)
    }
    slots <- if(mode=="resume")4:31 else 0:31
    for(batch in split(slots,slots%/%4L)){
        prior <- meter[["used"]]
        observed <- sum(vapply(tasks[batch+1L],function(t)t[["streams"]][["Y"]][["count"]],numeric(1)))
        delta <- c(units=4,attempts=4,latent=4,responses=observed,shared=4,methods=12,primitives=8+observed,fits=0)
        meter[["limit"]] <- prior+delta
        meter[["enabled"]] <- TRUE
        state <- f("sl_c5_event_run_local")(ledger,plan,state,batch,FALSE,life[["validator"]],
            dispatch,continue_after=after_slot)
        meter[["enabled"]] <- FALSE
        account()
        need(all(state[["status"]][batch+1L]=="Recorded")&&all(meter[["used"]]-prior==delta),
            paste("exact completed batch accounting",paste(batch,collapse=",")))
        add_sizes(paste0("slots-",min(batch),"-",max(batch)),state)
        if(max(batch)%in%c(3L,15L,31L))
            checkpoint(switch(as.character(max(batch)),"3"="early","15"="midpoint","31"="final"),state,max(batch)!=15L)
    }
    if(mode=="resume")must_equal(unname(vapply(file.path(ledger,names(prefix_hashes)),sha,character(1))),
        unname(prefix_hashes),"original eight event files and header unchanged")
    need(identical(sort(attempted),0:31)&&all(state[["attempts"]]==1L)&&
        meter[["recorded"]]==32L&&all(meter[["used"]]==budget)&&all(!vapply(unit_audits,is.null,logical(1))),
        "complete original bounded roster and exact actual work")
    must_equal(get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE),host_seed,"no host RNG state change")
    must_equal(RNGkind(),host_kind,"no host RNG kind change")
    failures <- do.call(rbind,lapply(seq_along(unit_audits),function(i){
        u <- unit_audits[[i]]
        data.frame(slot=u[["slot"]],scenario=match(u[["unit"]][["scenario"]],plan[["identity"]][["scenario_order"]]),
            replicate=u[["unit"]][["replicate"]],n=u[["n"]],failure=u[["failed"]],
            shared_sha256=u[["shared"]],observation_sha256=u[["observation"]],
            receipt_sha256=u[["receipt"]],minimum_poisson_boundary_gap=u[["minimum_poisson_boundary_gap"]])
    }))
    tab(failures,"scientific-unit-acceptance.tsv")
    cat("A5 ORIGINAL STOCHASTIC ACCEPTANCE PASS.",checks,"assertions;",
        sum(failures[["failure"]]),"authenticated terminal LogExp failures.\n")
    writeLines("A5 ORIGINAL STOCHASTIC ACCEPTANCE PASS",file.path(out,"ACCEPTANCE_PASS"))
}
run()
