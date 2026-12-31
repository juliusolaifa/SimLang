# Opt-in limits for the existing common probability lifecycle. Scientific
# counts come from elaboration; these fields only bound operational work.
sl_rc2_resources_local <- function(resources,capability="common_probability") {
    if(is.null(resources))return(NULL)
    need<-sl_w1b_need
    fields<-c("max_scenarios","max_units","max_streams","max_elements_per_unit",
        "max_observations","max_elements","max_primitives","max_methods","max_shared","max_fits",
        "max_attempts","reserve_units")
    if("max_procedures"%in%names(resources))fields<-c(fields,"max_procedures")
    need(identical(capability,"common_probability")&&is.list(resources)&&
        identical(names(attributes(resources)),"names")&&!anyDuplicated(names(resources))&&
        setequal(names(resources),fields),"RC2_RESOURCE_CONTRACT","exact common probability resource limits required")
    upper<-setNames(rep(2^53-1,length(fields)),fields)
    upper[c("max_scenarios","max_units","max_streams","max_elements_per_unit","max_attempts","reserve_units")]<-
        c(256,1000000,1000000,4096,8,1000000)
    lower<-setNames(rep(0,length(fields)),fields)
    lower[c("max_scenarios","max_units","max_streams","max_attempts")]<-1
    as_list<-lapply(fields,function(n){
        x<-resources[[n]]
        need(is.numeric(x)&&is.null(attributes(x))&&length(x)==1L&&is.finite(x)&&
            x==floor(x)&&x>=lower[[n]]&&x<=upper[[n]],"RC2_RESOURCE_CONTRACT",
            paste("bounded exact resource limit required for",n))
        as.double(x)
    })
    setNames(as_list,fields)
}

sl_rc2_resource_roster_local <- function(resources,ids,replication,streams,composed) {
    need<-sl_w1b_need
    n<-as.double(length(ids))*replication$replicates
    reserve<-resources$reserve_units
    need(identical(replication$policy,"fixed")&&identical(replication$scope,"per_scenario")&&
        is.integer(replication$replicates)&&replication$replicates>=1L&&length(ids)>0L,
        "RC2_ROSTER","positive fixed per-scenario cohort required")
    need(reserve==0||(composed&&length(ids)==1L&&reserve>=n),
        "RC2_RESOURCE_RESERVATION","reserve must cover one composed scenario's declared cohort")
    capacity<-max(n,reserve)*streams
    need(n<=resources$max_units&&capacity<=resources$max_streams&&capacity<=1000000,
        "RC2_RESOURCE_ROSTER","declared units or reserved streams exceed the resource contract")
    events<-2*n*resources$max_attempts
    need(events<10^6,"RC2_RESOURCE_EVENTS","attempt budget exceeds six-digit ledger event format")
    extent<-sl_c5_roster_extent(ids,replication$replicates,streams,as.integer(capacity),reserve==0)
    c(extent,list(capacity=as.integer(capacity),max_events=events,reservation=reserve>0))
}

sl_rc2_resource_inventory_local <- function(resources,roster,blocks,scenarios,methods) {
    inference<-any(vapply(scenarios,function(s)any(vapply(s$methods,function(m)
        !is.null(m$inference),logical(1))),logical(1)))
    sl_w1b_need(!inference||!is.null(resources$max_procedures)&&resources$max_attempts==1,
        "RC2_RESOURCE_CONTRACT","explicit procedure limit and one registered attempt required for inference")
    per_unit<-lapply(names(blocks),function(sid){
        b<-blocks[[sid]]
        s<-scenarios[[sid]]
        total<-function(f)sum(vapply(b$streams,f,numeric(1)))
        work<-c(observations=total(function(x)if(is.null(x$response_rows))x$count else x$response_rows),
            elements=total(function(x)prod(as.double(sl_c4_shape(x$type))))+sum(b$fixed_elements),
            primitives=total(function(x)x$primitive_bound),methods=length(methods),
            shared=sum(vapply(s$operations,function(x)length(x$ports),integer(1))),
            fits=sum(vapply(s$methods,function(m)sum(vapply(m$locals,
                function(x)!is.null(x$adapter)&&!identical(x$active,FALSE),logical(1))),integer(1))))
        if(inference)work<-c(work,procedures=sum(vapply(s$methods,function(m)
            sum(vapply(m$inference,function(p)isTRUE(p$active),logical(1))),integer(1))))
        work
    })
    inventory<-Reduce(`+`,Map(function(b,work)b$replications*work,blocks,per_unit))
    attempted<-inventory*resources$max_attempts
    peak<-max(vapply(per_unit,function(x)x[["elements"]],numeric(1)))
    budget<-unlist(resources[paste0("max_",names(attempted))],use.names=FALSE)
    sl_w1b_need(peak<=resources$max_elements_per_unit,"RC2_RESOURCE_WORK",
        "represented elements per unit exceed the resource contract")
    excess<-names(attempted)[attempted>budget]
    sl_w1b_need(!length(excess),"RC2_RESOURCE_WORK",
        paste("attempted work exceeds the resource contract:",paste(excess,collapse=", ")))
    list(schema="SimLang-common-probability-resources-v1",limits=resources,roster=roster,
        declared_work=as.list(inventory),attempted_work_bound=as.list(attempted),
        max_elements_per_unit=peak,audit_replay=FALSE)
}
