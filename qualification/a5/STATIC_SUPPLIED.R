# Native static and supplied-operand qualification only.
args <- commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==3L)
root <- normalizePath(args[[1L]])
out <- normalizePath(args[[2L]])
library(SimLang,lib.loc=normalizePath(args[[3L]]))
ns <- asNamespace("SimLang")
f <- function(n)get(n,ns)
hash <- f("sl_w1e4_hash")
sha <- function(p)digest::digest(file=p,algo="sha256",serialize=FALSE)
fixture_root <- file.path(root,"qualification/a5")
source(file.path(fixture_root,"REFERENCES.R"))
tab <- function(x,n)write.table(x,file.path(out,n),sep="\t",quote=FALSE,row.names=FALSE,na="")
put <- function(x,n)saveRDS(x,file.path(out,n))
tested <- 0L
failures <- list()
work <- new.env()
work[["supplied_operands"]] <- 0L
work[["supplied_datasets"]] <- 0L
work[["shared_evaluations"]] <- 0L
work[["method_attempts"]] <- 0L
work[["blocked_calls"]] <- 0L
need <- function(ok,label=deparse(substitute(ok))){
    if(!isTRUE(ok))stop(paste("A5 qualification check failed",paste(label,collapse=" ")),call.=FALSE)
    tested <<- tested+1L
}
near <- function(a,b,tol=1e-12){
    need(length(a)==length(b)&&all(is.finite(a))&&all(is.finite(b))&&all(abs(a-b)<=tol*pmax(1,abs(b))))
}
track <- function(label,x){
    res <- tryCatch(x,error=identity)
    if(inherits(res,"error")){
        failures[[label]] <<- data.frame(probe=label,code=if(is.null(res[["code"]]))class(res)[[1L]]else res[["code"]],
            message=conditionMessage(res))
        cat("Observed refusal",label,failures[[label]][["code"]],conditionMessage(res),"\n")
    }
    res
}
refuses <- function(label,x,code=NULL){
    y <- track(label,x)
    need(inherits(y,"error")&&(is.null(code)||identical(y[["code"]],code)),label)
    invisible(y)
}
value <- function(x)f("sl_c4_values")(x[["outcome"]])
deny <- function(){
    work[["blocked_calls"]] <- work[["blocked_calls"]]+1L
    stop("A5 predispatch forbids fresh scientific work",call.=FALSE)
}
guarded <- c("sl_execute","sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local",
    "sl_5b_draw","sl_5b_step","sl_5c_replay","sl_5d_replay","sl_rc2_fit_from_state_local",
    "sl_regression_fit_local","sl_regression_host_local","sl_w3d3_fit_local")
for(n in guarded)suppressMessages(trace(n,quote(deny()),where=ns,print=FALSE))
seed <- get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
rng <- RNGkind()
write_accounting <- function(){
    tab(data.frame(assertions=tested,scientific_units=0L,scientific_attempts=0L,
        latent_draws=0L,observed_poisson_responses=0L,actual_rng_transitions=0L,statistical_fits=0L,
        optimizer_calls=0L,scientific_replays=0L,datasets_replaced=0L,
        supplied_primitive_operands=work[["supplied_operands"]],supplied_fixture_datasets=work[["supplied_datasets"]],
        diagnostic_shared_evaluations=work[["shared_evaluations"]],diagnostic_method_attempts=work[["method_attempts"]],
        guarded_path_attempts=work[["blocked_calls"]]),"computational-accounting.tsv")
    if(length(failures))tab(do.call(rbind,failures),"observed-refusals.tsv")
}
profile <- f("sl_installed_profile")()
study_path <- file.path(fixture_root,"A5_ConditionalFailureAware.siml")
frozen <- sl_read(study_path)
original <- rawToChar(frozen)
study_namespace <- "a5-conditional-failure-aware"
fixture_ns <- "a5-supplied-diagnostics"
limits <- list(max_scenarios=8,max_units=32,max_streams=64,max_elements_per_unit=11,
    max_observations=272,max_elements=272,max_primitives=304,max_methods=96,max_shared=32,
    max_fits=0,max_attempts=1,reserve_units=0)
compile <- function(x,namespace=study_namespace)f("sl_rc2_lifecycle_local")(x,namespace,"r1",resources=limits)
bytes <- function(text)charToRaw(enc2utf8(text))
specified <- function(evals,text=original){
    labels <- sub(" =.*","",evals)
    x <- sub("(?s)    evaluate [{].*?\n    [}]\n    replication",
        paste0("    evaluate {\n        ",paste(evals,collapse="\n        "),"\n    }\n    replication"),text,perl=TRUE)
    sub("(?s)table\\(.*?\\)",paste0("table(",paste(labels,collapse=", "),")"),x,perl=TRUE)
}
test_title <- function(x)gsub("a5-conditional-failure-aware","a5-supplied-diagnostics",x,fixed=TRUE)
fixture <- function(evals){
    # The exactly represented reference is only a test operand for reduction.
    x <- sub("theta : ℝ = exp(beta + tau * tau / 2)","theta : ℝ = 1",original,fixed=TRUE)
    bytes(test_title(specified(evals,x)))
}
ref_cells <- function(state,life)f("sl_m1_report_local")(life,state)
source_checks <- function(){
    need(as.character(packageVersion("SimLang"))=="0.0.0.9212")
    need(identical(sha(f("sl_installed_manifest")()),"726e07ca148d2d7b5d908327a3c5c62a2be5d6a5518658edaf3f35ac81eb1074"))
    need(identical(sha(study_path),"e9e36d50a8d69fbd459ec99483907cf3af586f4edb2b69653751f0d44dbf03a3"))
    parsed <- f("sl_parse")(frozen,profile,"module")
    decl <- parsed[["tree"]][["declarations"]]
    need(length(decl)==6L)
    study <- decl[[4L]]
    need(identical(study[["name"]],"A5ConditionalFailureAware"))
    evaluate <- Filter(function(x)identical(x[["tag"]],"evaluate"),study[["body"]])[[1L]]
    need(length(evaluate[["body"]])==29L)
    cat("Frozen A5 parser accepted. SHA-256",sha(study_path),"with 29 evaluation declarations.\n")
}
run <- function(){
    on.exit(write_accounting(),add=TRUE)
    source_checks()
    a5_reference_grid(out)
    refuses("frozen_native_prospective_plan",compile(frozen),"FAILURE_RATE_PORT")
    for(name in c("Mean","Shrink","LogExp"))
        refuses(paste0("failure_rate_",name),compile(bytes(specified(paste0("F = failure_rate(",name,".point)")))),
            "FAILURE_RATE_PORT")
    for(metric in c("bias","mse","rmse"))
        refuses(paste0("explicit_successful_",metric),
            compile(bytes(specified(paste0("S = ",metric,"(LogExp.point, cohort = successful)")))),
            "RC3_METRIC_ARGUMENTS")
    refuses("joint_success_paired_contrast",compile(bytes(specified(c("T = bias(LogExp.point)","M = bias(Mean.point)",
        "D = paired_difference(T, M, cohort = successful)")))),"RC3_EVALUATION_ARGUMENT")
    isolated <- bytes(specified("MeanBias = bias(Mean.point)"))
    refuses("original_exponential_target",compile(isolated),"RC1_REFERENCE")
    v <- f("sl_rc2_static_local")(isolated,profile,study_namespace,"r1",max_rows=8L)
    refs <- do.call(rbind,lapply(v[["scenarios"]],function(s){
        t <- s[["evaluations"]][[1L]][["truth"]][["identity"]]
        target <- f("sl_d_instance_check")(v[["ir"]][["rho"]],t)
        inputs <- f("sl_d_context_values")(t)
        types <- target[["context_schema"]]
        vals <- setNames(lapply(names(types),function(n)f("sl_m1_exact_scalar_local")(types[[n]],inputs[[n]],n)),names(types))
        base <- f("sl_e4_start")(lapply(types,f("sl_c_binding"),authorized=TRUE),vals,profile)
        s0 <- f("sl_e4_replay")(base,profile)
        r <- f("sl_e4_core")("scenario-reference",profile,s0[["env"]],s0[["store"]],"a5-reference-probe",
            target[["definition"]])
        beta <- f("sl_c4_values")(vals[["beta"]])
        tau <- f("sl_c4_values")(vals[["tau"]])
        need(identical(r[["status"]],"Available")&&!f("sl_d4_exact")(r))
        near(value(r),exp(beta+tau^2/2))
        data.frame(beta,tau,value=value(r),represented_status=r[["status"]],exact=f("sl_d4_exact")(r))
    }))
    need(nrow(refs)==8L)
    tab(refs,"exponential-reference-probe.tsv")
    base_evals <- c("MeanBias = bias(Mean.point)","MeanMSE = mse(Mean.point)","MeanRMSE = rmse(Mean.point)",
        "ShrinkBias = bias(Shrink.point)","ShrinkMSE = mse(Shrink.point)","ShrinkRMSE = rmse(Shrink.point)",
        "LogExpBias = bias(LogExp.point)","LogExpMSE = mse(LogExp.point)","LogExpRMSE = rmse(LogExp.point)",
        "TotalBiasContrast = paired_difference(MeanBias, ShrinkBias)",
        "MeanBiasMCSE = mcse(MeanBias)","TotalBiasContrastMCSE = mcse(TotalBiasContrast)")
    probe <- fixture(base_evals)
    writeBin(probe,file.path(out,"SuppliedDiagnosticOnly.siml"))
    life <- compile(probe,fixture_ns)
    ctx <- life[["context"]]
    plan <- ctx[["plan"]]
    h <- plan[["identity"]]
    need(identical(h[["config"]][["capacity"]],64L)&&h[["declared_streams"]]==64&&
        h[["declared_units"]]==32&&length(h[["blocks"]])==8&&
        !plan[["dispatch_authorized"]]&&!plan[["registered_state_realized"]])
    expected_work <- c(observations=272,elements=272,primitives=304,methods=96,shared=32,fits=0)
    near(unlist(h[["resources"]][["declared_work"]]),expected_work,0)
    need(identical(names(h[["resources"]][["declared_work"]]),names(expected_work)))
    budget_rows <- do.call(rbind,lapply(names(h[["blocks"]]),function(sid){
        b <- h[["blocks"]][[sid]]
        streams <- b[["streams"]]
        n <- value(b[["premises"]][["n"]])
        need(identical(names(streams),c("B","Y"))&&identical(streams[["B"]][["visibility"]],"private")&&
            identical(streams[["Y"]][["visibility"]],"observed")&&
            identical(streams[["B"]][["law"]],"Normal")&&identical(streams[["Y"]][["law"]],"Poisson")&&
            streams[["B"]][["primitive_bound"]]==2&&streams[["Y"]][["primitive_bound"]]==n&&
            identical(names(ctx[["verified"]][["scenarios"]][[sid]][["observed"]]),"Y"))
        data.frame(scenario=sid,n=n,beta=value(b[["premises"]][["beta"]]),tau=value(b[["premises"]][["tau"]]),
            first_slot=b[["first_slot"]],last_slot=b[["last_slot"]],latent_per_rep=1L,
            poisson_per_rep=n,primitives_per_rep=n+2)
    }))
    need(sum(4*budget_rows[["poisson_per_rep"]])==240&&sum(4*budget_rows[["primitives_per_rep"]])==304)
    alpha <- f("sl_rc2_sampler_profiles")()
    need(alpha[["Normal"]][["bound_per_sample"]]==2L&&alpha[["Poisson"]][["bound_per_sample"]]==1L)
    put(list(plan=plan,verified_graph=ctx[["verified"]][["computational"]]),"supplied-diagnostic-plan.rds")
    tab(budget_rows,"sampler-allocation-budget.tsv")
    for(address in c("observed.B","context.beta","context.tau")){
        mutation <- sub("m = Common.average",paste0("m = ",address),rawToChar(probe),fixed=TRUE)
        refuses(paste0("ordinary_method_access_",address),compile(bytes(mutation),fixture_ns))
    }
    wrong_parent <- sub("Y | B ~","Y | beta ~",rawToChar(probe),fixed=TRUE)
    refuses("incorrect_conditional_parent",compile(bytes(wrong_parent),fixture_ns))
    law_controls <- list(
        list(source="Poisson(-1)",code="MATHEMATICAL_DOMAIN"),
        list(source="Poisson(1025)",code="RC2_LAW_NUMERICAL_SCOPE"),
        list(source="Normal(0, -1)",code="MATHEMATICAL_DOMAIN"))
    law_results <- lapply(law_controls,function(c0){
        r <- f("sl_e4_core")(c0[["source"]],profile,list(),list(),"a5-law-probe",rc2=TRUE)
        o <- r[["outcome"]]
        code <- if(identical(r[["status"]],"Diagnostic"))o[["code"]]else o[["reasons"]][[1L]][["code"]]
        need(!identical(r[["status"]],"Available")&&identical(code,c0[["code"]]))
        data.frame(expression=c0[["source"]],status=r[["status"]],code=code)
    })
    tab(do.call(rbind,law_results),"law-domain-controls.tsv")
    # Supply a fixed small set of grid operands, never a generated RNG stream.
    chosen <- budget_rows[with(budget_rows,(n==5&beta==-2&tau==0.5)|(n==10&beta==-1&tau==1)),]
    need(nrow(chosen)==2L)
    cases <- list()
    rows <- list()
    s <- f("sl_c5_event_base")(life[["header"]])
    for(i in seq_len(nrow(chosen)))for(j in 1:4){
        b <- chosen[i,]
        slot <- as.integer(b[["first_slot"]]+j-1L)
        task <- f("sl_rc2_task_local")(plan,slot)
        order_seen <- character()
        delivered <- list()
        supply <- function(law,stream,name){
            order_seen <<- c(order_seen,name)
            width <- b[["n"]]
            uniforms <- if(name=="B")switch(j,c(0.5,0.25),c(0.22,0.14),c(0.58,0.51),c(0.31,0.22))else
                if(j==1L)rep(0.04,width)else seq(0.1,0.97,length.out=width)
            numerators <- as.double(floor(uniforms*4294967088))
            u <- numerators/4294967088
            law_record <- law[["outcome"]]
            d <- law_record[["payload"]][["rc2"]]
            need(d[["steps"]]==if(name=="B")2L else 1L)
            need(stream[["count"]]==if(name=="B")1L else width)
            need(length(u)==d[["steps"]]*stream[["count"]])
            work[["supplied_operands"]] <- work[["supplied_operands"]]+length(u)
            # As in the ordinary sampler, a scalar descriptor consumes one group per draw.
            z <- lapply(seq_len(stream[["count"]]),function(i){
                groups <- (i-1L)*d[["steps"]]+seq_len(d[["steps"]])
                a <- f("sl_rc2_transform_local")(law_record,u[groups],numerators[groups])
                need(identical(a[["status"]],"Available"))
                a[["value"]]
            })
            data <- as.double(unlist(z,use.names=FALSE))
            params <- f("sl_rc2_law_values_local")(d)
            if(name=="B"){
                near(params[["mean"]],0,0)
                near(params[["variance"]],b[["tau"]]^2,0)
                ref <- b[["tau"]]*sqrt(-2*log(u[[1L]]))*cos(2*pi*u[[2L]])
                near(data,ref)
            }else{
                lambda <- exp(b[["beta"]]+delivered[["B"]][["value"]])
                near(params[["rate"]],lambda)
                p <- cumsum(dpois(0:96,lambda))
                ref <- vapply(u,function(u0)as.double(which(u0<=p)[[1L]]-1L),numeric(1))
                near(data,ref,0)
            }
            delivered[[name]] <<- list(value=data,numerators=numerators,law_sha256=hash(law_record),
                allocation=stream[["record"]],parameters=params)
            items <- f("sl_a4_realize")(stream[["type"]],as.list(data),"native",paste0("supplied:",name),
                if(identical(stream[["type"]][["kind"]],"array"))f("sl_c4_shape")(stream[["type"]])else NULL)
            list(result=f("sl_e4_record")(items,exact=rep(name=="Y",length(data))),sample=NULL)
        }
        walk <- f("sl_rc2_generator_walk_local")(ctx,task,supply)
        need(!walk[["halt"]]&&identical(order_seen,c("B","Y"))&&
            identical(names(walk[["records"]]),c("B","Y"))&&
            !length(walk[["records"]][["B"]][["parents"]])&&
            identical(unlist(walk[["records"]][["Y"]][["parents"]],use.names=FALSE),"B"))
        need(!identical(delivered[["B"]][["allocation"]][["request"]][["address"]],
            delivered[["Y"]][["allocation"]][["request"]][["address"]]))
        for(n in order_seen)need(identical(delivered[[n]][["allocation"]],task[["streams"]][[n]][["record"]]))
        projected <- walk[["store"]]["Y"]
        obs_record <- list(unit=task[["unit"]],plan_id=task[["plan_id"]],producer=h[["generator"]],
            observed=projected,status="Available")
        obs <- list(record=obs_record,sha256=hash(obs_record))
        need(identical(names(obs[["record"]][["observed"]]),"Y"))
        work[["supplied_datasets"]] <- work[["supplied_datasets"]]+1L
        shared <- f("sl_rc1_shared_realize_local")(ctx,task,NULL,obs[["sha256"]],observation=obs)
        work[["shared_evaluations"]] <- work[["shared_evaluations"]]+1L
        need(length(shared)==1L)
        scenario <- ctx[["verified"]][["scenarios"]][[b[["scenario"]]]]
        mu <- mean(value(projected[["Y"]]))
        need(if(j==1L)mu==0 else mu>0)
        methods <- list()
        for(k in h[["methods"]]){
            token <- f("sl_key_token")(k)
            m <- scenario[["methods"]][[token]]
            session <- f("sl_rc2_method_session_local")(ctx,task,k,m,obs,shared)
            need(identical(names(session[["state"]][["store"]]),"m")&&
                identical(names(session[["links"]]),"m")&&length(session[["links"]])==1L)
            near(value(session[["state"]][["store"]][["m"]]),mu)
            work[["method_attempts"]] <- work[["method_attempts"]]+1L
            mtype <- if(grepl("LogExp",token,fixed=TRUE))"LogExp"else if(grepl("Shrink",token,fixed=TRUE))"Shrink"else"Mean"
            candidate <- track(paste0(mtype,"_supplied_slot_",slot),
                f("sl_m1_realize_method_local")(ctx,task,k,NULL,obs[["sha256"]],rounded=TRUE,session=session))
            need(!inherits(candidate,"error"),paste("supplied method",mtype,slot))
            outputs <- candidate[["outputs"]]
            a <- f("sl_m1_admit_method_local")(ctx,task,k,outputs,obs[["sha256"]],rounded=TRUE)
            candidate[["admission"]] <- a
            methods[[token]] <- candidate
            r <- outputs[["point"]][["record"]][["result"]]
            raw_status <- r[["status"]]
            admission <- a[["point"]][["status"]]
            reason <- a[["point"]][["reason"]]
            if(mtype=="LogExp"&&mu==0){
                need(identical(raw_status,"Diagnostic")&&identical(admission,"Withheld")&&
                    identical(reason,"MATHEMATICAL_DOMAIN"))
            }else{
                need(identical(raw_status,"Available")&&identical(admission,"Admitted"))
                near(value(r),if(mtype=="Shrink")0.8*mu else mu)
            }
            rows[[length(rows)+1L]] <- data.frame(slot,n=b[["n"]],scenario=b[["scenario"]],
                method=mtype,shared_mean=mu,represented_status=raw_status,scientific_disposition=admission,
                reason=if(is.null(reason))""else reason,shared_receipt=shared[[1L]][["sha256"]],
                observation_receipt=obs[["sha256"]])
        }
        cases[[length(cases)+1L]] <- list(task=task,walk=walk,delivery=delivered,observed=obs,shared=shared,methods=methods)
        rec <- list(unit=task[["unit"]],plan_id=task[["plan_id"]],observation=obs,methods=methods,status="Recorded")
        # This state is an in-memory supplied report fixture, never a written ledger.
        s[["status"]][[slot+1L]] <- "Recorded"
        s[["attempts"]][[slot+1L]] <- 1L
        s[["terminal"]][[slot+1L]] <- list(record=rec,sha256=hash(rec))
    }
    diagnostics <- do.call(rbind,rows)
    tab(diagnostics,"supplied-method-dispositions.tsv")
    put(cases,"supplied-production-path-probes.rds")
    need(work[["supplied_datasets"]]==8&&work[["method_attempts"]]==24&&work[["supplied_operands"]]==76)
    need(sum(diagnostics[["scientific_disposition"]]=="Withheld")==2L)
    need(!any(diagnostics[["scientific_disposition"]]=="TerminalScientificFailure"))
    report <- ref_cells(s,life)
    put(report,"supplied-in-memory-native-report.rds")
    # Check typed report projection on the in-memory test report only.
    report_view <- report
    report_view[["columns"]] <- life[["header"]][["request"]][["columns"]]
    inspection <- f("sl_c6_report_inspection_local")(report_view)
    summaries <- list()
    for(i in seq_len(nrow(chosen))){
        block <- chosen[i,]
        ri <- which(h[["scenario_order"]]==block[["scenario"]])
        cells <- report[["rows"]][[ri]][["cells"]]
        inspected <- inspection[["rows"]][[ri]][["cells"]]
        a <- diagnostics[diagnostics[["scenario"]]==block[["scenario"]]&diagnostics[["method"]]=="Mean",]
        x <- a[["shared_mean"]]
        expected <- c(MeanBias=mean(x)-1,MeanMSE=mean((x-1)^2),MeanRMSE=sqrt(mean((x-1)^2)),
            ShrinkBias=mean(0.8*x)-1,ShrinkMSE=mean((0.8*x-1)^2),ShrinkRMSE=sqrt(mean((0.8*x-1)^2)),
            TotalBiasContrast=0.2*mean(x))
        need(identical(names(cells),names(inspected))&&all(vapply(cells,function(x)!anyDuplicated(names(x)),logical(1))))
        for(n in names(cells))need(identical(inspected[[n]][["record"]],cells[[n]]))
        for(n in names(expected)){
            r <- cells[[n]]
            need(identical(r[["status"]],"Available")&&r[["denominator"]]==4L)
            near(r[["value"]],expected[[n]])
        }
        for(n in c("LogExpBias","LogExpMSE","LogExpRMSE")){
            r <- cells[[n]]
            need(identical(r[["status"]],"Withheld")&&is.null(r[["denominator"]])&&
                identical(r[["reason"]],"incomplete_admitted_operands"))
        }
        for(n in c("MeanBiasMCSE","TotalBiasContrastMCSE"))
            need(identical(cells[[n]][["status"]],"Withheld")&&is.null(cells[[n]][["denominator"]]))
        log_key <- Filter(function(k)grepl("LogExp",f("sl_key_token")(k),fixed=TRUE),h[["methods"]])[[1L]]
        # Exercise the lower-level failure reducer with actual supplied admissions.
        # The native source-level failure request is refused independently above.
        e <- list(producer=log_key,output="point",population="all_registered_outer_units_in_scenario")
        failure <- f("sl_rc3_failure_cell_local")(ctx,s,block[["scenario"]],
            seq.int(block[["first_slot"]],block[["last_slot"]])+1L,e)
        need(failure[["declared"]]==4L&&identical(as.integer(failure[["counts"]]),c(0L,1L,0L,3L))&&
            identical(failure[["status"]],"Withheld")&&is.null(failure[["denominator"]])&&
            identical(failure[["reason"]],"unresolved_method_outcomes"))
        report_rows <- c(cells,list(LogExpFailureKernel=failure))
        summaries[[i]] <- do.call(rbind,lapply(names(report_rows),function(n){
            r <- report_rows[[n]]
            data.frame(n=block[["n"]],beta=block[["beta"]],tau=block[["tau"]],evaluation=n,
                status=r[["status"]],reason=if(is.null(r[["reason"]]))""else r[["reason"]],
                value=if(is.null(r[["value"]]))NA_real_ else r[["value"]],
                denominator=if(is.null(r[["denominator"]]))NA_integer_ else r[["denominator"]])
        }))
    }
    tab(do.call(rbind,summaries),"supplied-report-diagnostic-summary.tsv")
    # The generic reducer has no role in upgrading the actual withheld port.
    terminal <- f("sl_fixed_terminal_failure_local")(4L,0L,0L,1L)
    unresolved <- f("sl_fixed_terminal_failure_local")(4L,0L,1L,0L)
    need(identical(terminal[["status"]],"Available")&&terminal[["denominator"]]==4L&&terminal[["value"]]==0.25)
    need(identical(unresolved[["status"]],"Withheld")&&is.null(unresolved[["denominator"]]))
    put(list(registered_terminal=terminal,unresolved=unresolved),"isolated-failure-reducer.rds")
    need(work[["blocked_calls"]]==0L&&identical(seed,get0(".Random.seed",envir=.GlobalEnv,inherits=FALSE))&&identical(rng,RNGkind()))
    writeLines("NO-GO. Frozen native plan refused. Zero scientific dispatch.",file.path(out,"STOCHASTIC_HOLD"))
    cat("A5 STATIC AND SUPPLIED DIAGNOSTICS PASS.",tested,"assertions. Frozen A5 plan refused. Zero scientific dispatch.\n")
}
run()
