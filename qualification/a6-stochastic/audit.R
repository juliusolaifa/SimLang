# Read-only checks over committed scientific records. Numerical references
# decode the represented observations and use base R arithmetic.
num <- function(bits){
    stopifnot(is.character(bits),length(bits)==1L,!is.na(bits),grepl("^[0-9a-f]{16}$",bits))
    at <- seq.int(1L,15L,2L)
    readBin(as.raw(strtoi(substring(bits,at,at+1L),16L)),"double",n=1L,size=8L,endian="big")
}
values <- function(x)vapply(x[["outcome"]][["payload"]][["items"]],function(item)num(item[["bits"]]),numeric(1L))
has_unique_fields <- function(x){
    !is.list(x)||(!anyDuplicated(names(x))&&all(vapply(x,has_unique_fields,logical(1L))))
}
key <- function(x){
    need(is.list(x)&&length(x)==3L&&setequal(names(x),c("kind","id","revision")),"complete scientific key")
    x[c("kind","id","revision")]
}

audit_unit <- function(receipt,context,task){
    plan <- context[["plan"]]
    identity <- plan[["identity"]]
    unit <- task[["unit"]]
    r <- receipt[["record"]]
    eq(r[["schema"]],"SimLang-RC2-unit-v1","native unit schema")
    eq(r[["status"]],"Recorded","recorded unit")
    eq(r[["slot"]],task[["slot"]],"issuing slot")
    eq(r[["unit"]],unit,"scientific unit identity")
    eq(r[["plan_id"]],plan[["plan_id"]],"original issuing plan")
    eq(receipt[["sha256"]],hash(r),"immutable original unit digest")

    obs <- r[["observation"]]
    o <- obs[["record"]]
    eq(obs[["sha256"]],hash(o),"observation digest")
    eq(o[["unit"]],unit,"observation unit")
    eq(o[["plan_id"]],plan[["plan_id"]],"observation issuing plan")
    eq(o[["producer"]],identity[["generator"]],"exact observation producer")
    eq(o[["status"]],"Available","generator outcome")
    eq(names(o[["records"]]),"X","sole generating node")
    eq(names(o[["observed"]]),"X","exact observed projection")
    x <- o[["records"]][["X"]]
    need(!length(x[["parents"]]),"Normal observations have no generated parents")
    eq(x[["status"]],"Available","generating node outcome")
    eq(o[["observed"]][["X"]],x[["result"]],"released value is the original producer result")
    draw <- x[["sample"]]
    law <- x[["law"]][["outcome"]]
    descriptor <- law[["payload"]][["rc2"]]
    eq(law[["type"]][["law"]],"Normal","registered family")
    eq(num(descriptor[["parameters"]][["mean"]][[1L]]),1,"source Normal mean")
    eq(num(descriptor[["parameters"]][["variance"]][[1L]]),1,"source Normal variance")
    eq(descriptor[["steps"]],2L,"represented law primitive cost")
    eq(draw[["law_sha256"]],hash(law),"draw law receipt binding")
    eq(draw[["algorithm"]],"normal-box-muller-represented-v1","qualified Normal sampler")
    eq(x[["result"]][["backend"]],draw[["algorithm"]],"sample result uses the declared numerical transform")
    eq(draw[["count"]],10L,"one block of ten actual observations")
    eq(draw[["primitive_steps"]],20L,"twenty primitives for ten Normal observations")
    nums <- draw[["numerators"]]
    need(is.double(nums)&&length(nums)==20L&&all(nums==trunc(nums)&nums>0&nums<=4294967087),"exact twenty open-grid numerators")
    start <- draw[["start"]]
    eq(start[["config"]],identity[["allocation"]][["config"]],"exact prospective allocator config")
    eq(start[["record"]],task[["streams"]][["X"]][["record"]],"original slot and logical stream assignment")
    eq(start[["used"]],0L,"stream start usage")
    end <- draw[["cursor"]]
    eq(end[["used"]],20L,"cursor advanced by the registered width")
    eq(end[["record"]],start[["record"]],"original stream assignment retained at end")
    eq(end[["config"]],start[["config"]],"same master stream configuration")
    eq(start[["state"]],f("sl_5b_at")(start[["config"]],start[["record"]],0L)[["state"]],"registered start state without sampling")
    words <- function(x)paste(sprintf("%.0f",x),collapse=",")
    stream <- data.frame(scientific_slot=task[["slot"]],stream_slot=start[["record"]][["slot"]],
        seed=start[["config"]][["seed"]],start=words(start[["state"]]),end=words(end[["state"]]),
        used=end[["used"]],numerators=words(nums))
    observed <- unname(values(x[["result"]]))
    u <- nums*0x1.000000d00000bp-32
    independent <- 1+sqrt(-2*log(u[seq.int(1L,19L,2L)]))*cos((2*pi)*u[seq.int(2L,20L,2L)])
    near(observed,independent,"all ten observations against independent Box-Muller arithmetic")
    eq(unlist(x[["result"]][["element_exactness"]],use.names=FALSE),rep(FALSE,10L),"represented Normal observation exactness")

    scenario <- context[["verified"]][["scenarios"]][[unit[["scenario"]]]]
    shared <- r[["shared"]]
    eq(names(shared),names(scenario[["operations"]]),"exact sole shared producer")
    need(length(shared)==1L,"one shared result")
    producer <- shared[[1L]]
    p <- producer[["record"]]
    eq(producer[["sha256"]],hash(p),"shared producer digest")
    eq(p[["plan_id"]],plan[["plan_id"]],"shared result issuing plan")
    eq(p[["unit"]],unit,"shared result unit")
    eq(p[["observation_sha256"]],obs[["sha256"]],"shared result links exact observations")
    eq(p[["operation"]],scenario[["operations"]][[1L]][["owner"]],"shared computation identity")
    point <- p[["ports"]][["average"]]
    eq(point[["unit"]],unit,"shared average unit")
    eq(point[["result_sha256"]],hash(point[["result"]]),"shared average result digest")
    eq(point[["result"]][["status"]],"Available","shared average status")
    sample_mean <- sum(independent)/length(independent)
    near(values(point[["result"]]),sample_mean,"independent shared sample mean")
    expected <- c(Mean=sample_mean,Shrink=0.8*sample_mean)

    methods <- r[["methods"]]
    keys <- identity[["methods"]]
    eq(names(methods),vapply(keys,f("sl_key_token"),character(1L)),"both registered method invocations in order")
    need(length(methods)==2L,"exact two estimator outputs")
    admitted <- vapply(seq_along(methods),function(i){
        m <- methods[[i]]
        k <- keys[[i]]
        definition <- scenario[["methods"]][[names(methods)[[i]]]][["definition"]]
        eq(m[["invocation"]],k,"original invocation")
        eq(m[["definition"]],definition,"source method definition")
        eq(m[["unit"]],unit,"method unit")
        eq(m[["observation_sha256"]],obs[["sha256"]],"method observed operand version")
        need(!length(m[["adapter_fits"]]),"method has zero fit receipts")
        eq(names(m[["shared_inputs"]]),"statistic","one shared formal")
        link <- m[["shared_inputs"]][["statistic"]]
        eq(link[["producer_sha256"]],producer[["sha256"]],"method consumes original shared result")
        eq(link[["result_sha256"]],point[["result_sha256"]],"method consumes exact shared port result")
        eq(link[["port"]],point[["port"]],"method shared port identity")
        out <- m[["outputs"]][["point"]]
        row <- out[["record"]]
        eq(out[["sha256"]],hash(row),"estimator output digest")
        eq(row[["plan_id"]],plan[["plan_id"]],"estimator output issuing plan")
        eq(row[["unit"]],unit,"estimator output scientific unit")
        eq(row[["definition"]],definition,"output definition")
        eq(row[["observation_sha256"]],obs[["sha256"]],"output observation identity")
        eq(row[["status"]],"Available","available numerical estimator")
        eq(row[["port"]],scenario[["methods"]][[names(methods)[[i]]]][["ports"]][["point"]][["role"]][["qualifiers"]][["port"]],"registered estimator port")
        near(values(row[["result"]]),expected[[i]],"independent estimator formula")
        a <- m[["admission"]][["point"]]
        eq(a[["status"]],"Admitted","scientific estimator admission")
        eq(a[["unit"]],unit,"admission unit")
        eq(a[["output_sha256"]],out[["sha256"]],"admitted version")
        eq(a[["role"]],row[["role"]],"admitted scientific role")
        out[["sha256"]]
    },character(1L))
    list(unit=unit,plan_id=r[["plan_id"]],version=receipt[["sha256"]],schema=r[["schema"]],
        observations=observed,independent_observations=independent,shared=sample_mean,expected=expected,outputs=admitted,
        observation_sha256=obs[["sha256"]],shared_sha256=producer[["sha256"]],
        allocation_sha256=hash(start[["record"]]),stream_start_sha256=hash(start[["state"]]),stream=stream,
        law_parameters=descriptor[["parameters"]])
}

audit_assumptions <- function(actual,model,order,expected_slope){
    eq(actual[["id"]],"fixed_iid_affine_normal_mean_delta_v1","registered Normal affine uncertainty model")
    eq(actual[["replication"]],"fixed_iid_conditional_on_scenario_mathematical_model","fixed independent outer model")
    eq(actual[["reference"]],"exact_fixed","fixed exact uncertainty reference")
    eq(actual[["port"]],model[["port"]],"uncertainty applies to the exact estimator port")
    eq(actual[["basis_sha256"]],hash(model[["basis"]]),"verified observed producer and sampler in applicability witness")
    eq(actual[["slope"]],model[["slope"]],"source-derived slope witness")
    eq(actual[["offset"]],model[["offset"]],"source-derived offset witness")
    eq(actual[["population_error_moment_order"]],order,"sufficient population moment order")
    eq(actual[["covariance_denominator"]],"R-1","sample covariance divisor")
    eq(actual[["mc_denominator"]],"R","Monte Carlo covariance divisor")
    eq(actual[["fallback"]],FALSE,"registered applicability without numerical fallback")
    ratio <- function(x){
        need(length(x)==2L&&x[[2L]]>0,"exact rational affine coefficient")
        x[[1L]]/x[[2L]]
    }
    near(ratio(actual[["slope"]]),expected_slope,"independent affine slope")
    eq(ratio(actual[["offset"]]),0,"zero affine intercept")
}

audit_delta_column <- function(numerical,contributions,unit_hashes,n){
    moments <- numerical[["moments"]]
    eq(moments[["status"]],"MomentsAvailable","complete ordered contribution moments")
    eq(moments[["denominator"]],n,"complete covariance sample cohort")
    eq(moments[["units"]],unit_hashes,"ordered contribution identities in moments")
    eq(moments[["covariance_denominator"]],"R-1","sample moment denominator semantics")
    near(moments[["mean"]],mean(contributions),"independent combined contribution mean")
    near(moments[["physical_covariance"]],var(contributions),"independent combined sample variance")
    need(!any(moments[["physical_unrepresentable"]]),"representable combined sample variance")
    factored <- numerical[["covariance"]]
    near(factored[["normalized"]]*factored[["scale"]]^2,var(contributions)/n,"independent mean variance")
}

audit_report <- function(report,context,audits,n){
    h <- context[["plan"]][["identity"]]
    rid <- report[["identity"]]
    need(has_unique_fields(report),"recursively unique native report fields")
    eq(rid[["plan_id"]],context[["plan"]][["plan_id"]],"native report destination plan")
    eq(rid[["software_manifest_sha256"]],h[["software_manifest_sha256"]],"report qualified software")
    eq(rid[["source_sha256"]],h[["source_sha256"]],"report exact native source")
    eq(rid[["sequence"]],2L*n,"exact cumulative event count")
    eq(rid[["rows_sha256"]],hash(report[["rows"]]),"report rows digest")
    eq(report[["snapshot_id"]],hash(rid),"snapshot derived from exact report identity")
    eq(rid[["receipt_versions"]],lapply(audits,`[[`,"version"),"ordered effective receipts in the report")
    eq(names(report[["rows"]]),h[["scenario_order"]],"single registered scenario")
    row <- report[["rows"]][[1L]]
    eq(row[["scenario"]],h[["scenario_order"]][[1L]],"row scientific identity")
    eq(row[["declared"]],n,"registered stage cohort")
    eq(row[["attempts"]],n,"one attempt per admitted unit")
    eq(as.integer(row[["status_counts"]]),c(0L,0L,0L,n),"complete recorded roster")
    cells <- row[["cells"]]
    eq(names(cells),columns,"exact fourteen native results")
    eq(rid[["request"]][["columns"]],columns,"registered report request")
    sources <- h[["evaluations"]]
    eq(lapply(rid[["request"]][["keys"]],key),lapply(sources,key),"evaluation request identities")
    units <- lapply(audits,`[[`,"unit")
    unit_hashes <- vapply(units,hash,character(1L))
    models <- lapply(c("MeanBias","ShrinkBias"),function(k)f("sl_rc3_affine_model_local")(
        context,row[["scenario"]],cells[[k]][["port"]]))
    need(all(vapply(models,is.list,logical(1L))),"source-derived Normal applicability models")
    eq(models[[1L]][["basis"]],models[[2L]][["basis"]],"methods use the same registered Normal basis")
    basis <- models[[1L]][["basis"]]
    eq(basis[["count"]],10L,"Normal applicability observation width")
    eq(basis[["producer"]],h[["generator"]],"Normal applicability producer")
    eq(basis[["component"]],"X","Normal applicability observed component")
    need(all(vapply(audits,function(a)identical(a[["law_parameters"]],basis[["parameters"]]),logical(1L))),
        "retained law receipts establish the source-derived Normal premises")
    estimators <- do.call(rbind,lapply(audits,`[[`,"expected"))
    errors <- estimators-1
    reference <- c(MeanBias=mean(errors[,"Mean"]),MeanMSE=mean(errors[,"Mean"]^2),
        MeanRMSE=sqrt(mean(errors[,"Mean"]^2)),ShrinkBias=mean(errors[,"Shrink"]),
        ShrinkMSE=mean(errors[,"Shrink"]^2),ShrinkRMSE=sqrt(mean(errors[,"Shrink"]^2)),
        ShrinkMinusMean=mean(estimators[,"Shrink"]-estimators[,"Mean"]))
    # Fixed cohort plug-in standard errors from its aligned contribution rows.
    marginal <- lapply(seq_len(2L),function(m){
        e <- errors[,m]
        z <- cbind(error=e,squared_error=e^2)
        J <- diag(c(1,1/(2*sqrt(mean(z[,2L])))))
        V <- J %*% cov(z) %*% J / n
        dimnames(V) <- rep(list(c("bias","rmse")),2L)
        list(contributions=z,joint=V,mcse=c(sqrt(V[1L,1L]),sd(z[,2L])/sqrt(n),sqrt(V[2L,2L])))
    })
    pair <- errors[,"Shrink"]-errors[,"Mean"]
    paired_covariance <- cov(errors)
    near(var(pair),sum(paired_covariance*matrix(c(1,-1,-1,1),2L)),"independent paired sample covariance identity")
    se <- c(marginal[[1L]][["mcse"]],marginal[[2L]][["mcse"]],sd(pair)/sqrt(n))
    joint_rows <- list()
    for(j in seq_along(cells))eq(key(cells[[j]][["evaluation"]]),key(sources[[j]]),"exact evaluation identity")
    for(j in seq_along(reference)){
        name <- names(reference)[[j]]
        cell <- cells[[name]]
        eq(cell[["status"]],"Available",paste(name,"available"))
        eq(cell[["denominator"]],n,paste(name,"complete denominator"))
        near(cell[["value"]],reference[[j]],paste(name,"independent combined cohort arithmetic"))
        if(j<=6L){
            m <- if(j<=3L)1L else 2L
            eq(cell[["declared"]],n,paste(name,"declared"))
            eq(cell[["evaluable"]],n,paste(name,"evaluable"))
            ref <- cell[["reference"]]
            eq(ref[["target"]],cell[["target"]],paste(name,"reference target"))
            eq(ref[["form"]],"Exact",paste(name,"reference representation"))
            eq(ref[["source_sha256"]],h[["source_sha256"]],paste(name,"reference source"))
            eq(num(ref[["bits"]]),1,paste(name,"reference value"))
            ref_hash <- ref[["sha256"]]
            ref[["sha256"]] <- NULL
            eq(ref_hash,hash(ref),paste(name,"reference version"))
            contribution <- cell[["contributions"]]
            eq(lapply(contribution,`[[`,"unit"),units,paste(name,"ordered contribution membership"))
            eq(vapply(contribution,`[[`,character(1L),"status"),rep("Admitted",n),paste(name,"admitted contributions"))
            eq(vapply(contribution,`[[`,character(1L),"output_sha256"),
                vapply(audits,function(x)x[["outputs"]][[m]],character(1L)),paste(name,"contribution version and original output"))
            eq(vapply(contribution,`[[`,character(1L),"reference_sha256"),rep(ref_hash,n),paste(name,"fixed reference version"))
            near(vapply(contribution,`[[`,numeric(1L),"value"),estimators[,m],paste(name,"retained contribution numerical value"))
        }else{
            eq(lapply(cell[["operands"]],key),lapply(sources[c(4L,1L)],key),"exact paired bias operands")
            eq(cell[["contribution_sha256"]],lapply(c("ShrinkBias","MeanBias"),function(k)hash(cells[[k]][["contributions"]])),
                "paired cohort points to the same original contributions")
        }
        mcse <- cells[[paste0(name,"MCSE")]]
        eq(mcse[["status"]],"ModelBasedMCSEAvailable",paste(name,"registered Normal MCSE admitted"))
        eq(mcse[["reason"]],NULL,paste(name,"no uncertainty refusal"))
        eq(mcse[["denominator"]],n,paste(name,"complete Monte Carlo denominator"))
        eq(mcse[["scope"]],"registered_affine_normal_model_conditional",paste(name,"applicability scope"))
        eq(key(mcse[["operand"]]),key(sources[[j]]),paste(name,"MCSE operand identity"))
        eq(mcse[["point_sha256"]],hash(cell),paste(name,"MCSE bound to exact point evidence"))
        eq(mcse[["target"]],cell[["target"]],paste(name,"same scientific MCSE target"))
        need(identical(mcse[["population_zero_variance_established"]],FALSE)&&
            identical(mcse[["ideal_law_exactness"]],FALSE),paste(name,"bounded represented empirical MCSE"))
        near(mcse[["value"]],se[[j]],paste(name,"independent combined cohort MCSE"))
        procedure <- mcse[["procedure"]]
        numerical <- mcse[["numerical"]]
        eq(procedure[["uncertainty"]],"empirical_model_conditional_plugin","plug-in uncertainty claim")
        if(j==7L){
            eq(procedure[["functional"]],"paired_difference","paired functional")
            assumptions <- procedure[["assumptions"]]
            audit_assumptions(assumptions[[1L]],models[[2L]],2L,0.8)
            audit_assumptions(assumptions[[2L]],models[[1L]],2L,1)
            audit_delta_column(numerical,pair,unit_hashes,n)
        }else{
            m <- if(j<=3L)1L else 2L
            metric <- c("bias","mse","rmse")[[(j-1L)%%3L+1L]]
            eq(procedure[["functional"]],metric,"scalar uncertainty functional")
            audit_assumptions(procedure[["assumptions"]],models[[m]],if(metric=="bias")2L else 4L,c(1,0.8)[[m]])
            z <- marginal[[m]][["contributions"]]
            if(metric=="mse")audit_delta_column(numerical,z[,2L],unit_hashes,n)
            else{
                moments <- numerical[["moments"]]
                a <- max(abs(z[,1L]))
                normalized <- cbind(z[,1L]/a,(z[,1L]/a)^2)
                near(moments[["scale"]],a,"independent contribution normalization scale")
                near(moments[["normalized_mean"]],colMeans(normalized),"independent error and square means")
                near(moments[["normalized_sample_covariance"]],cov(normalized),"independent error and square sample covariance")
                joint <- mcse[["joint"]]
                other <- if(metric=="bias")"rmse"else"bias"
                order <- c(metric,other)
                eq(joint[["rows"]],order,"ordered joint bias/RMSE covariance")
                eq(lapply(joint[["evaluations"]],key),lapply(list(cell[["evaluation"]],
                    cells[[paste0(c("Mean","Shrink")[[m]],if(other=="bias")"Bias"else"RMSE")]][["evaluation"]]),key),
                    "joint covariance identifies both registered point evaluations")
                need(!any(joint[["physical_unrepresentable"]]),"joint covariance representable")
                expected_joint <- marginal[[m]][["joint"]][order,order]
                near(joint[["physical"]],expected_joint,"independent physical delta covariance")
                near(joint[["normalized"]]*joint[["scale"]]^2,expected_joint,"independent factored delta covariance")
                if(metric=="bias")joint_rows[[length(joint_rows)+1L]] <- data.frame(replications=n,
                    estimator=c("Mean","Shrink")[[m]],row=rep(order,2L),column=rep(order,each=2L),
                    native=as.double(joint[["physical"]]),independent=as.double(expected_joint))
            }
        }
    }
    list(matrix=data.frame(replications=n,evaluation=columns,status=vapply(cells,`[[`,character(1L),"status"),
        native=vapply(cells,`[[`,numeric(1L),"value"),independent=c(unname(reference),unname(se)),
        denominator=vapply(cells,`[[`,integer(1L),"denominator")),
        joint=do.call(rbind,joint_rows),paired_sample_covariance=paired_covariance)
}
