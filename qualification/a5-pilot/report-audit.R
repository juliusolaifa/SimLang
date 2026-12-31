# Independent empirical performance on the registered slot order.
key_token <- function(k) {
    need(is.list(k)&&length(k)==3L&&setequal(names(k),c("kind","id","revision")),
        "complete scientific key fields")
    k[c("kind","id","revision")]
}
cohort_counts <- function(values,present,selected) list(
    registered=4L,eligible=4L,ineligible=0L,unknown_eligibility=0L,recorded=as.integer(sum(present)),
    pending=as.integer(sum(!present)),running=0L,interrupted=0L,
    valid_port=as.integer(sum(present&!is.na(values))),
    scientific_failure=as.integer(sum(present&is.na(values))),generator_unavailable=0L,
    unresolved=0L,computational_failure=0L,selected=as.integer(sum(selected,na.rm=TRUE)),
    unknown_selection=as.integer(sum(is.na(selected))))

audit_report <- function(report,verified_units,stage,identity_check=TRUE) {
    h <- plan[["identity"]]
    need(unique_fields(report),"unique native report fields")
    must_equal(names(report[["rows"]]),h[["scenario_order"]],"report scenario identities and order")
    if(identity_check){
        must_equal(report[["identity"]][["plan_id"]],plan[["plan_id"]],"report plan")
        need(report[["identity"]][["sequence"]]==2L*sum(!vapply(verified_units,is.null,logical(1))),
            "report ledger sequence")
        must_equal(report[["identity"]][["software_manifest_sha256"]],h[["software_manifest_sha256"]],
            "report software identity")
        must_equal(report[["identity"]][["request"]][["keys"]],h[["evaluations"]],"request evaluation keys")
        must_equal(report[["identity"]][["rows_sha256"]],hash(report[["rows"]]),"report rows digest")
        must_equal(report[["identity"]][["receipt_versions"]],
            lapply(verified_units,function(x)x[["receipt"]]),"exact effective receipt inventory")
        must_equal(report[["snapshot_id"]],hash(report[["identity"]]),"report snapshot digest")
    }
    summary <- list()
    bounds <- list()
    for(i in seq_along(report[["rows"]])){
        sid <- h[["scenario_order"]][[i]]
        row <- report[["rows"]][[i]]
        p <- read_premises(h[["blocks"]][[sid]])
        ix <- seq.int(h[["blocks"]][[sid]][["first_slot"]],h[["blocks"]][[sid]][["last_slot"]])+1L
        refs <- verified_units[ix]
        present <- !vapply(refs,is.null,logical(1))
        vals <- function(field) do.call(rbind,lapply(refs,function(x)
            if(is.null(x))setNames(rep(NA_real_,3L),c("Mean","Shrink","LogExp"))else x[[field]]))
        x <- vals("independent")
        actual <- vals("realized")
        success <- ifelse(present,!is.na(x[,"LogExp"]),NA)
        full <- rep(TRUE,4L)
        cert <- h[["references"]][[sid]][[1L]]
        reference <- cert[["record"]]
        theta <- hex_value(reference[["representative_bits"]])
        theta_bounds <- numbers(reference[["enclosure_bits"]])
        near(theta,exp(p[["beta"]]+p[["tau"]]^2/2),"representative marginal mean")
        need(theta_bounds[[1L]]<=theta&&theta<=theta_bounds[[2L]],"target enclosure")
        must_equal(row[["scenario"]],sid,"exact report row scenario")
        need(row[["declared"]]==4L&&row[["attempts"]]==sum(present),"scenario declared and actual attempts")
        need(row[["status_counts"]][["Recorded"]]==sum(present)&&
            row[["status_counts"]][["Pending"]]==sum(!present),"scenario ledger counts")
        cells <- row[["cells"]]
        must_equal(names(cells),columns,"scientific evaluation columns")

        empirical <- list()
        point <- function(metric,data,target) {
            e <- data-target
            switch(metric,Bias=mean(e),MSE=mean(e^2),RMSE=sqrt(mean(e^2)),Failure=mean(data))
        }
        make <- function(k){
            if(grepl("Contrast$",k)){
                cond <- identical(k,"PositiveBiasContrast")
                left <- if(cond)"LogExp"else"Mean"
                right <- if(cond)"Mean"else"Shrink"
                joint <- if(cond)success else ifelse(present,TRUE,NA)
                selected <- if(cond)success else full
                return(list(method=left,operation="paired_difference",metric="Bias",conditional=cond,
                    target=0,selected=selected,data=x[,left]-x[,right],realized=actual[,left]-actual[,right],
                    partial=FALSE,paired=TRUE,cohort=list(registered=4L,eligible=4L,
                        selected=sum(selected,na.rm=TRUE),unknown_selection=sum(is.na(selected)),
                        jointly_successful=sum(joint,na.rm=TRUE),left=cohort_counts(x[,left],present,full),
                        right=cohort_counts(x[,right],present,full))))
            }
            method <- sub("^(Mean|Shrink|LogExp).*","\\1",k)
            metric <- sub("^(Mean|Shrink|LogExp)(Success)?","",k)
            cond <- startsWith(k,"LogExpSuccess")
            selected <- if(cond)success else full
            vector <- if(metric=="Failure")as.double(ifelse(present,is.na(x[,method]),NA))else x[,method]
            data <- if(metric=="Failure")vector else actual[,method]
            list(method=method,operation=if(metric=="Failure")"failure_rate"else tolower(metric),
                metric=metric,conditional=cond,target=if(metric=="Failure")0 else theta,selected=selected,
                data=vector,realized=data,partial=method=="LogExp"&&!cond&&metric!="Failure",
                paired=FALSE,cohort=cohort_counts(x[,method],present,selected))
        }
        for(j in seq_along(columns)){
            k <- columns[[j]]
            result <- cells[[k]]
            mcse <- endsWith(k,"MCSE")
            base <- sub("MCSE$","",k)
            v <- make(base)
            S <- v[["selected"]]
            K <- sum(S,na.rm=TRUE)
            metric <- v[["metric"]]
            point_status <- "Available"
            reason <- NULL
            if(v[["partial"]])reason <- "partial_estimator_unconditional"
            else if(metric=="Failure"&&!all(present))reason <- "incomplete_declared_roster"
            else if(anyNA(S))reason <- "unresolved_selection"
            else if(K==0){
                point_status <- "UndefinedEmptyCohort"
                reason <- "empty_selected_cohort"
            }else if(anyNA(v[["data"]][S]))reason <- "incomplete_admitted_operands"
            if(!is.null(reason)&&point_status=="Available")point_status <- "Withheld"
            status <- point_status
            expected <- NA_real_
            delta <- NA_real_
            factor <- NA_real_
            dispersion <- NA_real_
            if(identity_check)must_equal(key_token(result[["evaluation"]]),key_token(h[["evaluations"]][[j]]),paste(k,"evaluation key"))
            must_equal(result[["population"]],if(v[["conditional"]])"successful"else"eligible",paste(k,"population"))
            must_equal(result[["operation"]],if(mcse)"mcse"else v[["operation"]],paste(k,"operation"))
            observed <- result[["cohort"]]
            for(n in names(v[["cohort"]])){
                want <- v[["cohort"]][[n]]
                if(is.list(want))must_equal(observed[[n]],want,paste(k,"paired cohort",n))
                else need(isTRUE(observed[[n]]==want),paste(k,"cohort",n))
            }
            if(!mcse&&identity_check)must_equal(key_token(result[["target"]]),key_token(reference[["target"]][["key"]]),
                paste(k,"scientific target"))
            if(!mcse&&!v[["paired"]]&&identity_check){
                port <- h[["typed_dependencies"]][[sid]][["methods"]][[
                    f("sl_key_token")(h[["methods"]][[match(v[["method"]],c("Mean","Shrink","LogExp"))]])]][[
                    "ports"]][["point"]][["qualifiers"]][["port"]]
                must_equal(result[["port"]],port,paste(k,"scientific port"))
            }
            if(mcse){
                if(identity_check)must_equal(key_token(result[["operand"]]),key_token(h[["evaluations"]][[match(base,columns)]]),
                    paste(k,"preceding operand identity"))
                status <- "Withheld"
                reason <- if(point_status!="Available")"point_unavailable"else "insufficient_independent_replications"
                if(point_status=="Available"&&K>=2){
                    e <- v[["realized"]][S]-v[["target"]]
                    loss <- if(metric%in%c("MSE","RMSE"))e^2 else e
                    delta <- sd(loss)/sqrt(K)
                    dispersion <- all(loss==loss[[1L]])
                    if(v[["conditional"]]){
                        numerator <- numeric(4)
                        numerator[S] <- loss
                        selector <- as.numeric(S)
                        ratio <- sum(numerator)/sum(selector)
                        influence <- (numerator-ratio*selector)/mean(selector)
                        factor <- K*3/(4*(K-1))
                        near(sd(influence)/2*sqrt(factor),delta,paste(k,"random denominator influence"))
                    }
                    independent_loss <- v[["data"]][S]-v[["target"]]
                    if(metric%in%c("MSE","RMSE"))independent_loss <- independent_loss^2
                    expected <- sd(independent_loss)/sqrt(K)
                    if(metric=="RMSE"){
                        delta <- delta/(2*sqrt(mean(loss)))
                        expected <- expected/(2*sqrt(mean(independent_loss)))
                    }
                    status <- "ModelBasedMCSEAvailable"
                    reason <- NULL
                    # The native covariance guard may withhold a constant
                    # conditional loss after negative roundoff in a quadratic
                    # form. Require independently observed constant losses.
                    if(v[["conditional"]]&&isTRUE(dispersion)&&
                        identical(result[["status"]],"Withheld")&&
                        identical(result[["reason"]],"unavailable_delta_covariance")){
                        status <- "Withheld"
                        reason <- "unavailable_delta_covariance"
                    }else{
                        must_equal(result[["model"]],"fixed_iid_normal_conditional_poisson_r1",paste(k,"model"))
                        must_equal(result[["moment_order"]],if(metric%in%c("MSE","RMSE"))4L else 2L,paste(k,"moment order"))
                        must_equal(result[["population_zero_variance_established"]],FALSE,paste(k,"population uncertainty"))
                        must_equal(result[["observed_zero_variation"]],dispersion,paste(k,"observed variance semantics"))
                        need(result[["outer_denominator"]]==4L&&result[["covariance_denominator"]]==3L&&
                            result[["selected_variance_denominator"]]==K-1L,paste(k,"variance denominators"))
                        if(v[["conditional"]])near(result[["ratio_covariance_factor"]],factor,paste(k,"ratio factor"))
                        else need(is.null(result[["ratio_covariance_factor"]]),paste(k,"fixed denominator"))
                        tolerance <- if(v[["conditional"]]&&dispersion)
                            8*sqrt(.Machine$double.eps)*max(abs(loss),.Machine$double.xmin) else 3e-13
                        need(is.finite(result[["value"]])&&abs(result[["value"]]-delta)<=
                            tolerance*max(1,abs(delta)),paste(k,"represented Monte Carlo standard error"))
                        near(result[["value"]],expected,paste(k,"independent Monte Carlo standard error"),
                            tol=tolerance)
                    }
                }
            }else if(point_status=="Available"){
                expected <- point(metric,v[["data"]][S],v[["target"]])
                near(result[["value"]],expected,paste(k,"independent empirical point"))
            }
            must_equal(result[["status"]],status,paste(stage,i,k,"status"))
            must_equal(result[["reason"]],reason,paste(stage,i,k,"disposition"))
            if(status%in%c("Available","ModelBasedMCSEAvailable"))
                need(result[["denominator"]]==K,paste(k,"realized denominator"))
            else need("value"%in%names(result)&&is.null(result[["value"]])&&is.null(result[["denominator"]]),
                paste(k,"no value or realized denominator on withholding"))
            if(!mcse&&metric%in%c("Bias","MSE","RMSE")&&!v[["paired"]]){
                if(identity_check)must_equal(result[["reference"]][["sha256"]],cert[["sha256"]],
                    paste(k,"reference certificate"))
                must_equal(result[["reference"]][["form"]],"Bounded",paste(k,"bounded reference form"))
                if(status=="Available"){
                    b <- result[["reference_enclosure"]]
                    s <- cells[[paste0(k,"MCSE")]][["reference_sensitivity"]]
                    need(length(b)==2L&&all(is.finite(b))&&b[[1L]]<=b[[2L]],paste(k,"bounds"))
                    if(metric%in%c("MSE","RMSE")&&
                        cells[[paste0(k,"MCSE")]][["status"]]=="ModelBasedMCSEAvailable")
                        need(length(s)==2L&&all(is.finite(unlist(s)))&&s[[2L]]>=0&&s[[1L]]<=s[[2L]],paste(k,"reference sensitivity"))
                    bounds[[length(bounds)+1L]] <- data.frame(scenario=i,evaluation=k,metric=metric,
                        theta_lo=reference[["enclosure_bits"]][[1L]],theta_hi=reference[["enclosure_bits"]][[2L]],
                        estimates=paste(vapply(v[["realized"]][S],hex_bits,""),collapse=","),
                        lo=hex_bits(b[[1L]]),hi=hex_bits(b[[2L]]),
                        se_lo=if(length(s))hex_bits(s[[1L]])else"",
                        se_hi=if(length(s))hex_bits(s[[2L]])else"")
                }
            }
            if(!mcse&&v[["paired"]]){
                must_equal(result[["reference_cancellation"]],"same_fixed_target",paste(k,"shared truth cancellation"))
                if(identity_check){
                    must_equal(result[["reference_sha256"]],cert[["sha256"]],paste(k,"paired reference custody"))
                    matches <- if(v[["conditional"]])c("LogExpBias","MeanBias")else c("MeanBias","ShrinkBias")
                    must_equal(lapply(result[["operands"]],key_token),lapply(h[["evaluations"]][match(matches,columns)],key_token),paste(k,"paired operands"))
                }
            }
            summary[[length(summary)+1L]] <- data.frame(stage=stage,scenario=i,n=p[["n"]],evaluation=k,
                population=result[["population"]],status=status,reason=if(is.null(reason))""else reason,
                denominator=if(is.null(result[["denominator"]]))NA_integer_ else result[["denominator"]],
                registered=4L,recorded=sum(present),selected=K,value=if(is.null(result[["value"]]))NA_real_ else result[["value"]],
                independent=expected,observed_zero_variation=dispersion,ratio_factor=factor)
        }
    }
    list(summary=do.call(rbind,summary),bounds=if(length(bounds))do.call(rbind,bounds)else NULL)
}
