point_metrics <- rbind(
    WaldCoverage=c("wald","coverage"),
    StudentCoverage=c("student","coverage"),
    WaldLength=c("wald","mean_interval_length"),
    StudentLength=c("student","mean_interval_length"),
    WaldReject=c("wald","rejection_rate"),
    StudentReject=c("student","rejection_rate"),
    LRReject=c("lr","rejection_rate"),
    WaldSize=c("wald","size"),
    StudentSize=c("student","size"),
    LRSize=c("lr","size"),
    WaldPower=c("wald","power"),
    StudentPower=c("student","power"),
    LRPower=c("lr","power"),
    WaldFailure=c("wald","failure_rate"),
    StudentFailure=c("student","failure_rate"),
    LRFailure=c("lr","failure_rate"),
    WaldIntervalFailure=c("wald","failure_rate"),
    StudentIntervalFailure=c("student","failure_rate"))
pairs <- rbind(
    GaussianCoverageContrast=c("StudentCoverage","WaldCoverage"),
    GaussianLengthContrast=c("StudentLength","WaldLength"),
    GaussianRejectContrast=c("StudentReject","WaldReject"),
    PoissonRejectContrast=c("LRReject","WaldReject"))

one_metric <- function(k,operation,sc,units) {
    gaussian <- sc[["family"]]=="Normal"
    active <- if(gaussian)k!="lr"else k!="student"
    truth <- sc[["beta"]][[2L]]==0
    eligible <- active && (operation!="size"||truth) && (operation!="power"||!truth)
    recorded <- sum(!vapply(units,is.null,logical(1)))
    states <- rep(if(eligible)"Pending"else"Ineligible",4L)
    values <- rep(NA_real_,4L)
    p <- list(status="Withheld",denominator=NULL,value=NULL,reason="incomplete_admitted_operands",
        eligible=as.integer(eligible)*4L,recorded=recorded)
    if(!eligible){
        p[["status"]] <- "EmptyEligibleCohort"
        p[["reason"]] <- "no_eligible_units"
    }else{
        for(j in which(!vapply(units,is.null,logical(1)))){
            r <- units[[j]][["reference"]][[k]]
            states[[j]] <- r[["status"]]
            if(operation=="failure_rate"&&r[["status"]]%in%c("Admitted","TerminalScientificFailure"))
                values[[j]] <- as.double(r[["status"]]=="TerminalScientificFailure")
            else if(r[["status"]]=="Admitted"){
                values[[j]] <- switch(operation,
                    coverage=as.double(r[["interval"]][[1L]]<=sc[["beta"]][[2L]]&&sc[["beta"]][[2L]]<=r[["interval"]][[2L]]),
                    mean_interval_length=diff(r[["interval"]]),
                    r[["reject"]])
            }
        }
        if(all(is.finite(values))){
            p[["status"]] <- "Available"
            p[["denominator"]] <- 4L
            p[["value"]] <- mean(values)
            p[["reason"]] <- NULL
            if(!gaussian&&operation%in%c("size","power")){
                p[["descriptive_complete_cohort_rate"]] <- p[["value"]]
                p[["descriptive_denominator"]] <- p[["denominator"]]
                p[["status"]] <- "Withheld"
                p[c("value","denominator")] <- list(NULL,NULL)
                p[["reason"]] <- "unconditional_inference_not_total"
            }
        }else if(operation=="mean_interval_length"&&recorded<4L)p[["reason"]] <- "incomplete_declared_cohort"
        else if(operation=="failure_rate")p[["reason"]] <- if(recorded<4L)"incomplete_declared_roster"else
            "unresolved_method_outcomes"
    }
    p[["states"]] <- states
    p[["values"]] <- values
    p
}

unique_fields <- function(x) {
    if(!is.list(x))return(TRUE)
    n <- names(x)
    (is.null(n)||(!anyNA(n)&&all(nzchar(n))&&!anyDuplicated(n)))&&
        all(vapply(x,unique_fields,logical(1)))
}

compare_optional_value <- function(actual,reference,label,tol=8e-8){
    if(is.null(reference))check(is.null(actual),label)else near(actual,reference,tol,label)
}

match_report_cell <- function(cell,reference,label){
    check(identical(cell[["status"]],reference[["status"]])&&
        identical(cell[["denominator"]],reference[["denominator"]])&&
        identical(cell[["reason"]],reference[["reason"]]),paste(label,"status, denominator, reason"))
    compare_optional_value(cell[["value",exact=TRUE]],reference[["value",exact=TRUE]],label)
}

verify_report <- function(view,completed,stage) {
    check(unique_fields(view)&&identical(view[["identity"]][["plan_id"]],plan[["plan_id"]])&&
        identical(view[["identity"]][["source_sha256"]],source_sha)&&identical(view[["snapshot_id"]],hash(view[["identity"]]))&&
        identical(view[["identity"]][["rows_sha256"]],hash(view[["rows"]]))&&length(view[["rows"]])==8L)
    evidence_rows <- list()
    for(i in seq_along(view[["rows"]])){
        row <- view[["rows"]][[i]]
        sid <- h[["scenario_order"]][[i]]
        indices <- which(vapply(tasks,function(t)identical(t[["unit"]][["scenario"]],sid),logical(1)))
        units <- unit_refs[indices]
        sc <- scenario(h[["blocks"]][[sid]])
        gaussian <- sc[["family"]]=="Normal"
        reported <- names(row[["cells"]])
        labels <- c(rownames(point_metrics),rownames(pairs))
        check(identical(row[["scenario"]],sid)&&row[["declared"]]==4L&&length(indices)==4L&&
            row[["attempts"]]==sum((indices-1L)%in%completed)&&
            identical(as.integer(row[["status_counts"]]),c(4L-as.integer(row[["attempts"]]),0L,0L,as.integer(row[["attempts"]])))&&
            length(reported)==44L&&setequal(reported,c(labels,paste0(labels,"MCSE"))))
        ref <- setNames(vector("list",length(labels)),labels)
        for(name in rownames(point_metrics)){
            k <- unname(point_metrics[name,1L])
            operation <- unname(point_metrics[name,2L])
            q <- one_metric(k,operation,sc,units)
            ref[[name]] <- q
            cell <- row[["cells"]][[name]]
            label <- paste(stage,i,name)
            match_report_cell(cell,q,label)
            check(identical(cell[["operation"]],operation)&&cell[["declared"]]==4L&&cell[["recorded"]]==q[["recorded"]]&&
                cell[["eligible"]]==q[["eligible"]]&&cell[["ineligible"]]==4L-q[["eligible"]]&&cell[["unknown_eligibility"]]==0L&&
                identical(cell[["population"]],"complete_declared_eligible_cohort")&&
                identical(cell[["population_status"]],if(!gaussian&&operation!="failure_rate")
                    "unconditional_inference_not_total"else"scoped"),paste(label,"metric cohort metadata"))
            truth <- if(operation%in%c("size","power")&&
                (if(gaussian)k!="lr"else k!="student"))sc[["beta"]][[2L]]==0 else NA
            check(identical(cell[["hypothesis_truth"]],truth),paste(label,"exact hypothesis truth and eligibility"))
            if(!is.null(q[["descriptive_denominator"]])){
                check(identical(cell[["descriptive_denominator"]],q[["descriptive_denominator"]]))
                compare_optional_value(cell[["descriptive_complete_cohort_rate"]],q[["descriptive_complete_cohort_rate"]],label)
            }
            contrib <- cell[["contributions"]]
            check(length(contrib)==4L)
            for(j in seq_along(contrib)){
                x <- contrib[[j]]
                check(identical(x[["unit"]],tasks[[indices[[j]]]][["unit"]])&&
                    identical(x[["observation_sha256"]],units[[j]][["observation_sha256"]])&&
                    identical(x[["status"]],q[["states"]][[j]]),paste(label,"contribution",j))
                if(is.na(q[["values"]][[j]]))check(identical(x[["value"]],NA_real_))else near(x[["value"]],q[["values"]][[j]],5e-8,label)
            }
        }
        for(name in rownames(pairs)){
            left <- ref[[pairs[name,1L]]]
            right <- ref[[pairs[name,2L]]]
            complete <- left[["status"]]=="Available"&&right[["status"]]=="Available"
            inactive <- "EmptyEligibleCohort"%in%c(left[["status"]],right[["status"]])
            d <- if(complete)left[["values"]]-right[["values"]] else NULL
            q <- list(status=if(complete)"Available"else if(inactive)"EmptyEligibleCohort"else"Withheld",
                denominator=if(complete)4L else NULL,value=if(complete)mean(d)else NULL,
                reason=if(complete)NULL else"incomplete_paired_inference_cohort",values=d)
            ref[[name]] <- q
            cell <- row[["cells"]][[name]]
            match_report_cell(cell,q,paste(stage,i,name))
            check(identical(cell[["operation"]],"paired_inference")&&length(cell[["contributions"]])==length(d))
            if(complete)for(j in seq_along(d)){
                item <- cell[["contributions"]][[j]]
                check(identical(item[["unit"]],tasks[[indices[[j]]]][["unit"]]))
                near(c(item[["value"]],item[["left"]],item[["right"]]),c(d[[j]],left[["values"]][[j]],right[["values"]][[j]]),8e-8,
                    "paired contributions over the same observations")
            }
        }
        for(name in labels){
            q <- ref[[name]]
            key <- paste0(name,"MCSE")
            cell <- row[["cells"]][[key]]
            available <- q[["status"]]=="Available"&&gaussian
            estimated <- if(available)sqrt(var(q[["values"]])/4)else NULL
            reason <- if(available)NULL else if(q[["status"]]=="Available")
                "inferential_replication_or_population_unestablished"else"point_unavailable"
            expected <- list(status=if(available)"ModelBasedMCSEAvailable"else"Withheld",
                denominator=if(available)4L else NULL,value=estimated,reason=reason)
            match_report_cell(cell,expected,paste(stage,i,key))
            check(identical(cell[["point_status"]],q[["status"]])&&identical(cell[["population_zero_variance_established"]],FALSE)&&
                identical(cell[["observed_zero_variation"]],if(available)all(q[["values"]]==q[["values"]][[1L]])else NULL)&&
                identical(cell[["variance_convention"]],"sample_variance_over_replication_count"))
            if(available){
                check(!is.null(cell[["model"]]),paste(key,"admitted model witness"))
                if(name%in%rownames(point_metrics)&&point_metrics[name,2L]!="mean_interval_length"){
                    rate <- mean(q[["values"]])
                    expected[["bernoulli_empirical_probability_plugin"]] <- sqrt(rate*(1-rate)/4)
                }
            }
            ref[[key]] <- expected
        }
        for(name in reported){
            c <- row[["cells"]][[name]]
            q <- ref[[name]]
            evidence_rows[[length(evidence_rows)+1L]] <- data.frame(stage,scenario=sid,metric=name,status=c[["status"]],
                value=if(is.null(c[["value",exact=TRUE]]))NA_real_ else c[["value",exact=TRUE]],
                reference=if(is.null(q[["value",exact=TRUE]]))NA_real_ else q[["value",exact=TRUE]],
                denominator=if(is.null(c[["denominator"]]))NA_integer_ else c[["denominator"]],
                descriptive_rate=if(is.null(c[["descriptive_complete_cohort_rate"]]))NA_real_ else c[["descriptive_complete_cohort_rate"]],
                bernoulli_empirical_probability_plugin=if(is.null(q[["bernoulli_empirical_probability_plugin"]]))
                    NA_real_ else q[["bernoulli_empirical_probability_plugin"]],
                reason=if(is.null(c[["reason"]]))""else c[["reason"]])
        }
    }
    tab(do.call(rbind,evidence_rows),paste0(stage,"-report-parity.tsv"))
    cat("Independent report parity",stage,length(evidence_rows),"cells across 8 scenarios.\n")
}

theoretical <- function()do.call(rbind,lapply(seq_along(h[["blocks"]]),function(i){
    sc <- scenario(h[["blocks"]][[i]])
    n <- sc[["n"]]
    df <- n-2L
    ncp <- sc[["beta"]][[2L]]*sqrt(n)
    cutoff <- c(qt(.975,df),qnorm(.975))
    is_gaussian <- sc[["family"]]=="Normal"
    failure <- if(is_gaussian)0 else {
        p0 <- exp(-n/2*exp(sc[["beta"]][[1L]]+c(-1,1)*sc[["beta"]][[2L]]))
        sum(p0)-prod(p0)
    }
    data.frame(scenario=h[["scenario_order"]][[i]],n,family=sc[["family"]],slope=sc[["beta"]][[2L]],
        procedure=if(is_gaussian)c("Student t","Normal Wald")else c("Normal Wald","Poisson LR"),
        population_rejection=if(is_gaussian)pt(-cutoff,df,ncp)+pt(cutoff,df,ncp,lower.tail=FALSE)else NA_real_,
        population_coverage=if(is_gaussian)1-2*pt(-cutoff,df)else NA_real_,
        population_mean_length=if(is_gaussian)2*cutoff/sqrt(n)*sqrt(2/df)*
            exp(lgamma((df+1)/2)-lgamma(df/2))else NA_real_,
        full_mle_nonexistence_probability=failure)
}))
