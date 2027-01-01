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
    need(!length(x[["parents"]]),"PointMass does not consume generated parents")
    eq(x[["status"]],"Available","generating node outcome")
    eq(o[["observed"]][["X"]],x[["result"]],"released value is the original producer result")
    draw <- x[["sample"]]
    law <- x[["law"]][["outcome"]]
    descriptor <- law[["payload"]][["rc2"]]
    eq(law[["type"]][["law"]],"PointMass","registered family")
    eq(num(descriptor[["parameters"]][["x"]][[1L]]),2,"source generating parameter")
    eq(descriptor[["steps"]],0L,"represented law primitive cost")
    need(all(unlist(descriptor[["evidence"]][["x"]][["exact"]],use.names=FALSE)),"exact represented PointMass parameter")
    eq(draw[["law_sha256"]],hash(law),"draw law receipt binding")
    eq(draw[["algorithm"]],"scalar-point-mass-represented-v1","qualified PointMass sampler")
    eq(draw[["count"]],10L,"one block of ten actual observations")
    eq(draw[["primitive_steps"]],0L,"no primitive consumption")
    need(length(draw[["numerators"]])==0L,"no generated uniform numerator")
    start <- draw[["start"]]
    eq(start[["config"]],identity[["allocation"]][["config"]],"exact prospective allocator config")
    eq(start[["record"]],task[["streams"]][["X"]][["record"]],"original slot and logical stream assignment")
    eq(start[["used"]],0L,"stream start usage")
    eq(start,draw[["cursor"]],"untouched cursor")
    eq(start[["state"]],f("sl_5b_at")(start[["config"]],start[["record"]],0L)[["state"]],"registered start state without sampling")
    observed <- unname(values(x[["result"]]))
    eq(observed,rep(2,10L),"independent all ten deterministic observations")
    need(all(unlist(x[["result"]][["element_exactness"]],use.names=FALSE)),"exact PointMass observations")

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
    sample_mean <- sum(observed)/length(observed)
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
        observations=observed,shared=sample_mean,expected=expected,outputs=admitted,
        observation_sha256=obs[["sha256"]],shared_sha256=producer[["sha256"]],
        allocation_sha256=hash(start[["record"]]),stream_start_sha256=hash(start[["state"]]))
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
    estimators <- do.call(rbind,lapply(audits,`[[`,"expected"))
    errors <- estimators-1
    reference <- c(MeanBias=mean(errors[,"Mean"]),MeanMSE=mean(errors[,"Mean"]^2),
        MeanRMSE=sqrt(mean(errors[,"Mean"]^2)),ShrinkBias=mean(errors[,"Shrink"]),
        ShrinkMSE=mean(errors[,"Shrink"]^2),ShrinkRMSE=sqrt(mean(errors[,"Shrink"]^2)),
        ShrinkMinusMean=mean(estimators[,"Shrink"]-estimators[,"Mean"]))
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
        expected_status <- if(j==7L&&n==1L)"InsufficientReplications" else "Withheld"
        expected_reason <- if(j<7L)"registered_affine_model_unestablished" else if(n==1L)
            "sample_covariance_requires_two_units" else "registered_affine_joint_model_unestablished"
        eq(mcse[["status"]],expected_status,paste(name,"MCSE disposition"))
        eq(mcse[["reason"]],expected_reason,paste(name,"MCSE withholding reason"))
        eq(key(mcse[["operand"]]),key(sources[[j]]),paste(name,"MCSE operand identity"))
        eq(mcse[["point_sha256"]],hash(cell),paste(name,"MCSE bound to exact point evidence"))
        need(all(c("value","denominator","joint")%in%names(mcse))&&is.null(mcse[["value"]])&&
            is.null(mcse[["denominator"]])&&is.null(mcse[["joint"]])&&
            identical(mcse[["population_zero_variance_established"]],FALSE),paste(name,"no inferred MCSE or variance claim"))
    }
    data.frame(stage=n,evaluation=columns,status=vapply(cells,`[[`,character(1L),"status"),
        native=vapply(cells,function(x)if(is.null(x[["value"]]))NA_real_ else x[["value"]],numeric(1L)),
        independent=c(unname(reference),rep(NA_real_,7L)),
        denominator=vapply(cells,function(x)if(is.null(x[["denominator"]]))NA_integer_ else as.integer(x[["denominator"]]),integer(1L)),
        reason=vapply(cells,function(x)if(is.null(x[["reason"]]))"" else x[["reason"]],character(1L)))
}
