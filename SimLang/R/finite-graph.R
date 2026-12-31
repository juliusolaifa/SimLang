# Registered graph profile. Internal input records originate only in validated
# generator receipts or exact public/explicitly granted source values.
sl_finite_oracle_local <- function(source,profile,namespace,revision,study,purpose) {
    if(is.null(purpose))return(NULL)
    manifest <- sl_installed_manifest()
    relative <- "inst/provenance/finite-oracle.tsv"
    lines <- readLines(manifest,warn=FALSE)
    record <- lines[endsWith(lines,paste0("  ",relative))]
    path <- file.path(dirname(manifest),"finite-oracle.tsv")
    need <- sl_w1b_need
    need(length(record)==1L && identical(substr(record,1L,64L),
        digest::digest(file=path,algo="sha256",serialize=FALSE)),
        "ORACLE_REGISTRATION","checked installed registration required")
    tab <- utils::read.delim(path,colClasses="character",check.names=FALSE,quote="",comment.char="")
    need(identical(tab$field,c("issuer","authorization_revision","namespace","source_revision",
        "study","source_sha256","source_node","consumer","formal","purpose","regime")),
        "ORACLE_REGISTRATION","exact registration fields required")
    v <- setNames(tab$value,tab$field)
    need(identical(unname(v[c("issuer","namespace","source_revision","study","source_sha256","purpose")]),
        c("trusted_serial",namespace,revision,study,sl_m1_source_hash(source),purpose)),
        "ORACLE_REGISTRATION","source, revision and authorized purpose must match")
    base <- sl_c15b_resolve(source,profile,namespace,revision,study)
    method <- base$policy$consumers[[v[["consumer"]]]]$key
    need(!is.null(method),"ORACLE_REGISTRATION","exact consumer invocation required")
    grant <- list(method=method,input=v[["formal"]],source=v[["source_node"]],reason=purpose)
    resolved <- sl_c7_oracle_policy_local(source,profile,namespace,revision,study,list(grant))
    regime <- resolved$identity$regimes[[v[["consumer"]]]]$regime_id
    need(identical(resolved$status,"conditional_oracle_interface_authorized") &&
        identical(regime,v[["regime"]]),"ORACLE_REGISTRATION","registered positive regime required")
    list(registration=v,identity=resolved$identity,capability_id=resolved$capability_id,
        policy=resolved$policy,access=resolved$access,regime=regime)
}

sl_finite_oracle_access_local <- function(context,key,kind,name,node) {
    o <- context$oracle
    v <- o$registration
    entry <- o$access[[node]]
    need <- sl_w1b_need
    need(!is.null(entry)&&entry$status %in% c("authorized","no_external_information"),
        "ORACLE_ACCESS","unresolved use of granted regime")
    if(is.null(entry$information))return(invisible(TRUE))
    check <- sl_d_access(o$policy,key,entry$information)
    need(identical(check,entry$access)&&identical(check$status,"authorized"),
        "ORACLE_ACCESS","verified exact consumer policy required")
    if(isTRUE(check$oracle)&&identical(kind,"input"))
        need(identical(name,v[["formal"]])&&!is.null(o$identity$grants[[node]]),
            "ORACLE_ACCESS","only the single registered formal can receive the oracle input")
    invisible(TRUE)
}

# The procedure witness checks the admitted law and the authored statistical
# expression. Every procedure uses the same source-expression executor.
sl_finite_graph_witness_local <- function(ctx,task,selected) {
    need <- sl_w1b_need
    g <- Filter(function(x)x$tag=="generate_declaration"&&x$name==task$name,ctx$ast)[[1L]]
    body <- Filter(function(x)x$tag!="observe",g$body)
    need(length(body)==4L&&identical(vapply(body,function(x)x$tag,""),
        c("draw","binding","draw","draw")),"FINITE_GRAPH_PROFILE",
        "registered Bernoulli intercept and two conditional batches required")
    nodes <- vapply(body,function(x)x$name,"")
    expr <- function(text)sl_i3_canonical(sl_ast_payload(
        sl_parse(charToRaw(text),ctx$profile,"expression")$tree))
    same <- function(ast,text)identical(sl_i3_canonical(sl_ast_payload(ast)),expr(text))
    prior <- sl_b_ungroup(body[[1L]]$law)
    need(is.null(body[[1L]]$count)&&sl_f_call(prior,"Bernoulli",1L),
        "FINITE_GRAPH_PROFILE","registered private Bernoulli scalar required")
    probability <- sl_m1_exact_scalar_local(sl_c_type("Probability"),
        sl_f_literal(prior$arguments[[1L]]$expression),"intercept-probability")
    p <- sl_a4_unhex(probability$payload$items[[1L]]$bits)
    need(p %in% c(0,0.5,1)&&
        same(body[[2L]]$expression,paste("1 +",nodes[1L]))&&
        same(body[[3L]]$law,paste0("Normal(",nodes[2L],", 1)"))&&
        same(body[[4L]]$law,paste0("Normal(",nodes[2L],", 4)"))&&
        identical(names(task$generator$observed),nodes[3:4])&&
        all(unlist(task$counts[nodes[3:4]],use.names=FALSE)==4L),
        "FINITE_GRAPH_PROFILE","registered exact law, release and extent witness failed")
    ir <- ctx$verified$ir
    for(m in selected$methods) {
        token <- sl_key_token(m$owner)
        oracle <- !is.null(ctx$oracle)&&identical(token,ctx$oracle$registration[["consumer"]])
        input <- m$inputs
        need(length(input)==if(oracle)3L else 2L,"FINITE_GRAPH_INPUT","exact witnessed formals required")
        need(all(vapply(input,function(x)identical(x$status,"satisfied"),logical(1))),
            "FINITE_GRAPH_INPUT","resolved typed inputs required")
        observed <- Filter(function(x)identical(x$actual$source$form,"observed"),input)
        need(length(observed)==1L&&identical(observed[[1L]]$actual$source$owner,ir$B$G[[1L]]),
            "FINITE_GRAPH_INPUT","exact observed release is required")
        projection <- observed[[1L]]$actual$source$name
        name <- names(observed)[[1L]]
        extent <- Filter(function(x)identical(x$expected,sl_c_type("PositiveInteger")),input)
        need(length(extent)==1L&&identical(extent[[1L]]$actual$source$form,"context")&&
            identical(sl_f_integer(extent[[1L]]$actual$value,4L),4L),
            "FINITE_GRAPH_INPUT","authorized exact extent required")
        n <- names(extent)[[1L]]
        port <- m$ports$estimate
        need(length(m$ports)==1L&&!is.null(port)&&identical(port$role$role,"Estimate"),
            "FINITE_GRAPH_METHOD","one registered scalar estimate required")
        definition <- Filter(function(x)x$tag=="method_declaration"&&
            identical(sl_key("method",sl_i3_path(ir$rho$lineage,"module",x$name),m$owner$revision),
                m$definition),ctx$ast)[[1L]]
        computation <- Filter(function(x)x$tag %in% c("binding","output"),definition$body)
        output <- computation[[length(computation)]]$expression
        target <- sl_d_instance_check(ir$rho,port$role$identity)
        if(oracle) {
            k <- ctx$oracle$registration[["formal"]]
            need(p==0.5&&identical(projection,nodes[4L])&&length(computation)==1L&&
                same(output,sprintf("((%s - %s) @ (%s - %s)) / %s - (%s - 1) * (2 - %s)",
                    name,k,name,k,n,k,k))&&
                sl_m1_exact_scalar_local(input[[k]]$expected,input[[k]]$actual$value,k)$payload$items[[1L]]$bits==sl_a4_hex(1.5),
                "FINITE_GRAPH_WITNESS","registered known-center variance procedure required")
        }else if(identical(projection,nodes[3L])) {
            need(length(computation)==1L&&same(output,paste0("mean(",name,")")),
                "FINITE_GRAPH_WITNESS","registered marginal sample mean required")
        }else{
            need(identical(projection,nodes[4L])&&length(computation)==2L&&
                same(computation[[1L]]$expression,paste0("mean(",name,")")),
                "FINITE_GRAPH_WITNESS","registered within-batch sample variance required")
            center <- computation[[1L]]$name
            need(same(output,sprintf("((%s - %s) @ (%s - %s)) / (%s - 1)",name,center,name,center,n)),
                "FINITE_GRAPH_WITNESS","registered within-batch quadratic variance required")
        }
        expected <- if(identical(projection,nodes[3L]))1+p else 4.0
        need(identical(sl_finite_graph_truth_local(ctx,selected$id,target),sl_a4_hex(expected)),
            "FINITE_GRAPH_TARGET","reference must match the witnessed sampling law")
    }
    invisible(TRUE)
}

sl_finite_graph_truth_local <- function(ctx,sid,target) {
    d <- target$definition
    ir <- ctx$verified$ir
    design <- sl_reg_get(ir$rho,ir$B$D[[1L]],"design")$payload
    sl_w1b_need(d$tag %in% c("name","number"),"FINITE_GRAPH_TARGET",
        "literal or direct factor required")
    value <- if(d$tag=="name")design$assignments[[sid]][[d$name]] else sl_b_scalar(d$value)
    sl_m1_exact_scalar_local(target$carrier,value,"reference")$payload$items[[1L]]$bits
}

sl_finite_graph_context_local <- function(source,namespace,revision,study,purpose) {
    profile <- sl_installed_profile()
    verified <- sl_c16a_elaborate(source,profile,namespace,revision,study)
    ir <- verified$ir
    g <- ir$B$G[[1L]]
    reg <- ir$rho
    generator <- sl_reg_get(reg,g,"generator")$payload
    need <- sl_w1b_need
    need(!is.null(generator$definition)&&!length(generator$inputs),
        "FINITE_GRAPH_GENERATOR","a closed reusable generator is required")
    oracle <- sl_finite_oracle_local(source,profile,namespace,revision,study,purpose)
    access <- if(is.null(oracle))verified$access else oracle$access
    need(!any(vapply(access,function(a)identical(a$status,"denied"),logical(1))),
        "FINITE_GRAPH_ACCESS","executable plan has denied information uses")
    r <- sl_reg_get(reg,ir$B$R[[1L]],"replication")$payload
    ids <- sort(names(verified$scenarios),method="radix")
    need(identical(r$policy,"fixed")&&r$replicates %in% 1:4 && length(ids) %in% 1:4,
        "FINITE_GRAPH_ROSTER","bounded fixed registered roster required")
    txt <- rawToChar(source);Encoding(txt) <- "UTF-8"
    ast <- sl_parse(source,profile,"module")$tree$declarations
    templates <- Filter(function(x)x$tag=="generate_declaration"&&
        identical(sl_key_check(sl_key("generator",sl_i3_path(namespace,"module",x$name),revision)),
            sl_key_check(generator$definition)),ast)
    need(length(templates)==1L,"FINITE_GRAPH_GENERATOR","exact selected generator template required")
    name <- templates[[1L]]$name
    ctx <- list(m2=FALSE,graph=TRUE,verified=verified,profile=profile,text=txt,ast=ast,oracle=oracle)
    tasks <- lapply(ids,function(sid) lapply(seq_len(r$replicates),function(j)
        sl_c7_batch_generator_plan_local(source,profile,namespace,revision,name,sid,j,r$seed)))
    templates <- lapply(tasks,function(units)units[[1L]])
    for(j in seq_along(ids)) {
        t <- templates[[j]]
        need(identical(as.list(names(t$generator$observed)),generator$observation_names)&&
            identical(lapply(t$generator$draws,function(x)as.list(x$parents)),
                lapply(generator$draws,function(x)x$parents)),
            "FINITE_GRAPH_GENERATOR","verified graph and release identities must agree")
        sl_finite_graph_witness_local(ctx,t,verified$scenarios[[ids[[j]]]])
    }
    slots <- unname(do.call(c,tasks))
    requests <- unname(do.call(c,lapply(slots,function(t)t$requests)))
    mult <- as.integer(length(templates[[1L]]$requests))
    config <- sl_5a_config(namespace,r$seed,as.integer(length(requests)))
    registered <- sl_5a_register(sl_5a_start(config),requests)$registry
    blocks <- setNames(lapply(seq_along(ids),function(i) {
        t <- templates[[i]]
        list(scenario=ids[[i]],replications=r$replicates,first_slot=as.integer((i-1L)*r$replicates),
            last_slot=as.integer(i*r$replicates-1L),
            streams=lapply(t$requests,function(q)list(request_template=q)))
    }),ids)
    identity <- list(schema="SimLang-finite-graph-plan-v1",purpose="trusted_serial_fixed_graph",
        study=ir$s,source_sha256=sl_m1_source_hash(source),ir_sha256=sl_w1e4_hash(ir),
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo="sha256",serialize=FALSE),
        namespace=namespace,revision=revision,replication=r,scenario_order=ids,
        declared_units=as.integer(length(slots)),declared_streams=as.integer(length(requests)),
        streams_per_unit=mult,config=config,blocks=blocks,allocation=registered,generator=g,
        methods=ir$B$M,evaluations=ir$B$E,
        authorization=if(is.null(oracle))NULL else list(revision=oracle$registration[["authorization_revision"]],
            capability=oracle$capability_id,regime=oracle$regime))
    ctx$plan <- sl_c5_roster_plan_local(list(schema=identity$schema,identity=identity,
        plan_id=sl_w1e4_hash(identity),registered_state_realized=FALSE,
        scientific_admission=FALSE,dispatch_authorized=FALSE))
    ctx$tasks <- slots
    ctx
}

sl_finite_graph_session_local <- function(ctx,task,key,receipt,releases) {
    token <- sl_key_token(key)
    inputs <- ctx$verified$scenarios[[task$unit$scenario]]$methods[[token]]$inputs
    observed <- list();public <- list();bindings <- list();lineage <- list()
    regime <- if(!is.null(ctx$oracle)&&identical(token,ctx$oracle$registration[["consumer"]]))
        ctx$plan$identity$authorization else NULL
    for(name in names(inputs)) {
        sl_m1_access_local(ctx,key,"input",name)
        b <- inputs[[name]];src <- b$actual$source
        bindings[[name]] <- sl_c_binding(b$expected,authorized=TRUE)
        if(identical(src$form,"context")) {
            public[[name]] <- sl_m1_exact_scalar_local(b$expected,b$actual$value,name)
            lineage[[name]] <- list(kind="source_context",source=src,
                regime=if(!is.null(regime)&&identical(name,ctx$oracle$registration[["formal"]]))regime else NULL)
        }else{
            p <- releases[[src$name]]
            x <- receipt$observed[[src$name]]
            sl_w1b_need(identical(src$form,"observed")&&!is.null(p)&&
                identical(src$owner,p$producer)&&identical(src$name,p$port)&&
                identical(task$unit,p$unit)&&identical(p$value_sha256,sl_w1e4_hash(x)),
                "FINITE_GRAPH_RELEASE","exact authorized effective release required")
            sl_e4_lookup(src$name,x$outcome$type,receipt$observed)
            sl_w1b_need(identical(sl_b_type_same(x$outcome$type,b$expected)$status,"satisfied"),
                "FINITE_GRAPH_RELEASE_TYPE","exactly aligned realized extent required")
            # Substitute the formal's resolved shape annotation. Preserve
            # represented bits, per-element exactness and stochastic origin.
            x$outcome$type <- b$expected
            observed[[name]] <- x
            lineage[[name]] <- list(kind="observation_release",release=p)
        }
    }
    base <- sl_e4_start(bindings,public,ctx$profile)
    state <- sl_e4_replay(base,ctx$profile)
    state$store <- c(state$store,observed)
    list(base=base,state=state,lineage=lineage,regime=regime)
}

sl_finite_graph_releases_local <- function(h,unit,generated,hash) {
    releases <- lapply(names(generated$observed),function(name)list(unit=unit,producer=h$generator,
        port=name,source_sha256=h$source_sha256,graph_sha256=hash,
        value_sha256=sl_w1e4_hash(generated$observed[[name]])))
    names(releases) <- names(generated$observed)
    releases
}

sl_finite_graph_admit_local <- function(ctx,task,key,row,inputs,regime) {
    admission <- lapply(names(row$outputs),function(name){
        out <- row$outputs[[name]]
        sl_m1_port_check_local(ctx,task,key,name,out,inputs)
        admitted <- identical(out$record$status,"Available")
        list(status=if(admitted)"Admitted"else"Withheld",role=out$record$role,
            unit=task$unit,output_sha256=out$sha256,regime=regime)
    })
    names(admission) <- names(row$outputs)
    admission
}

sl_finite_graph_skips_local <- function(generated) {
    lapply(generated$records,function(x){
        if(!identical(x$status,"Blocked"))return(NULL)
        blocked <- Filter(function(n) !identical(generated$records[[n]]$status,"Available"),x$parents)
        list(reason=if(length(blocked))"dependency_unavailable"else"atomic_group_skip",parents=blocked)
    })
}

sl_finite_graph_unit_local <- function(ctx,slot) {
    h <- ctx$plan$identity
    g <- ctx$tasks[[slot+1L]]
    unit <- list(study=h$study,scenario=g$scenario,replicate=g$replicate)
    task <- list(plan_id=ctx$plan$plan_id,unit=unit)
    generated <- sl_c7_scalar_generator_execute_local(h$allocation,g,ctx$profile)
    methods <- setNames(vector("list",length(h$methods)),vapply(h$methods,sl_key_token,""))
    status <- if(identical(generated$status,"ConditionalGeneratorPreview"))"Recorded"else"GeneratorUnavailable"
    hash <- sl_w1e4_hash(generated)
    releases <- sl_finite_graph_releases_local(h,unit,generated,hash)
    skipped <- sl_finite_graph_skips_local(generated)
    if(status=="Recorded")for(key in h$methods){
        session <- sl_finite_graph_session_local(ctx,task,key,generated,releases)
        inputs <- sl_w1e4_hash(list(lineage=session$lineage,regime=session$regime))
        row <- sl_m1_realize_method_local(ctx,task,key,NULL,inputs,TRUE,session)
        row$inputs <- session$lineage
        row$regime <- session$regime
        row$admission <- sl_finite_graph_admit_local(ctx,task,key,row,inputs,session$regime)
        methods[[sl_key_token(key)]] <- row
    }
    record <- list(schema="SimLang-finite-graph-unit-v1",plan_id=ctx$plan$plan_id,
        slot=slot,unit=unit,status=status,generator_audit=generated,releases=releases,
        skipped=skipped,methods=methods)
    list(record=record,sha256=sl_w1e4_hash(record))
}

sl_finite_graph_cell_local <- function(ctx,s,sid,indices,key) {
    ir <- ctx$verified$ir
    q <- sl_reg_get(ir$rho,key,"evaluation")$payload
    expected <- ctx$verified$scenarios[[sid]]$evaluations[[sl_key_token(key)]]
    sl_m1_access_local(ctx,key,"reference_request")
    target <- sl_d_instance_check(ir$rho,expected$truth$identity)
    bits <- sl_finite_graph_truth_local(ctx,sid,target)
    ref <- sl_w1e4_hash(list(target=expected$truth$identity,bits=bits,source=ctx$plan$identity$source_sha256))
    units <- lapply(indices,function(i){
        r <- s$terminal[[i]]$record
        m <- r$methods[[sl_key_token(q$producer)]]
        a <- m$admission[[q$output]]
        if(is.null(a))return(list(status=if(is.null(r))s$status[[i]]else r$status,value=NA_real_))
        out <- m$outputs[[q$output]]
        sl_w1b_need(identical(a$role,expected$estimate)&&identical(a$unit,r$unit)&&
            identical(a$output_sha256,out$sha256),"FINITE_GRAPH_EVALUATION","exact admitted operand required")
        value <- if(a$status=="Admitted")sl_m1_numeric_bits_local(out$record$result,"FINITE_GRAPH_METRIC")else NA_real_
        list(status=a$status,value=value,output_sha256=a$output_sha256)
    })
    values <- vapply(units,function(x)x$value,numeric(1))
    recorded <- as.integer(sum(s$status[indices]=="Recorded"))
    n <- as.integer(length(indices))
    metric <- sl_c4_point_functional(values,sl_a4_unhex(bits),"rmse",n,recorded)
    regime <- if(!is.null(ctx$oracle) && identical(sl_key_token(q$producer),
        ctx$oracle$registration[["consumer"]]))ctx$plan$identity$authorization else NULL
    # Report shows lineage, dispositions and the declared aggregate, without
    # the private factor, latent, stream, numeric reference or per-unit data.
    list(evaluation=key,target_sha256=sl_w1e4_hash(expected$truth$identity),
        port=expected$estimate$qualifiers$port,reference_sha256=ref,regime=regime,
        declared=n,recorded=recorded,evaluable=as.integer(sum(!is.na(values))),
        denominator=metric$denominator,status=metric$status,value=metric$value,
        contributions=lapply(units,function(x)x[setdiff(names(x),"value")]),uncertainty="NotRequested")
}

sl_finite_graph_unit_check_local <- function(ctx,slot,receipt) {
    h <- ctx$plan$identity
    task <- ctx$tasks[[slot+1L]]
    r <- receipt$record
    unit <- list(study=h$study,scenario=task$scenario,replicate=task$replicate)
    aligned <- list(plan_id=ctx$plan$plan_id,unit=unit)
    need <- sl_w1b_need
    check_custody <- function(ok)need(ok,"FINITE_GRAPH_CUSTODY","exact source, graph and effective port custody required")
    check_custody(identical(receipt$sha256,sl_w1e4_hash(r))&&
        identical(r$schema,"SimLang-finite-graph-unit-v1")&&identical(r$plan_id,ctx$plan$plan_id)&&
        identical(r$slot,slot)&&identical(r$unit,unit)&&
        identical(names(r$methods),vapply(h$methods,sl_key_token,"")))
    generated <- r$generator_audit
    compact_plan <- list(plan_id=ctx$plan$plan_id,tasks=ctx$tasks,
        identity=list(task_sha256=lapply(ctx$tasks,sl_w1e4_hash)))
    compact <- sl_c7_generator_compact_local(compact_plan,slot,generated)
    sl_c7_generator_compact_check_local(compact,compact_plan,slot)
    check_custody(identical(names(generated$records),names(task$generator$entries)))
    for(n in names(task$requests)){
        sample <- generated$records[[n]]$sample
        if(!is.null(sample))check_custody(identical(sample$start$record,
            sl_5a_lookup(h$allocation,task$requests[[n]]$address)))
    }
    releases <- sl_finite_graph_releases_local(h,unit,generated,sl_w1e4_hash(generated))
    check_custody(identical(r$releases,releases)&&identical(r$skipped,sl_finite_graph_skips_local(generated)))
    if(generated$status=="Withheld"){
        check_custody(identical(r$status,"GeneratorUnavailable")&&all(vapply(r$methods,is.null,logical(1))))
    }else{
        check_custody(identical(r$status,"Recorded")&&identical(names(releases),names(task$generator$observed)))
        for(n in names(releases))check_custody(identical(generated$observed[[n]],generated$records[[n]]$result))
        for(key in h$methods){
            m <- r$methods[[sl_key_token(key)]]
            session <- sl_finite_graph_session_local(ctx,aligned,key,generated,releases)
            input_sha <- sl_w1e4_hash(list(lineage=session$lineage,regime=session$regime))
            expected <- ctx$verified$scenarios[[unit$scenario]]$methods[[sl_key_token(key)]]
            check_custody(identical(m$executor,"m1-common-w1c-r1")&&identical(m$invocation,key)&&
                identical(m$unit,unit)&&identical(m$definition,expected$definition)&&
                identical(m$regime,session$regime)&&identical(m$inputs,session$lineage)&&
                identical(m$observation_sha256,input_sha)&&identical(names(m$outputs),names(expected$ports)))
            check_custody(identical(m$admission,sl_finite_graph_admit_local(ctx,aligned,key,m,input_sha,session$regime)))
        }
    }
    invisible(TRUE)
}

sl_finite_graph_lifecycle_local <- function(source,namespace,revision,study,purpose) {
    ctx <- sl_finite_graph_context_local(source,namespace,revision,study,purpose)
    header <- sl_w1g3_header(ctx$plan)
    header$schema <- "SimLang-finite-graph-ledger-v1"
    header$retention <- "trusted_full_graph_audit"
    header$request <- sl_m1_requests_local(ctx,study)
    validator <- function(receipt,plan,slot) {
        sl_w1b_need(identical(plan$plan_id,ctx$plan$plan_id),
            "FINITE_GRAPH_CUSTODY","exact graph plan required")
        sl_finite_graph_unit_check_local(ctx,slot,receipt)
    }
    list(context=ctx,header=header,validator=validator)
}

sl_finite_graph <- function(source,namespace,revision,study,action,path=NULL,slots=NULL,
        retry=FALSE,reason=NULL,purpose=NULL,store=NULL,anchor=NULL) {
    sl_w1b_need(is.character(action)&&length(action)==1L&&!is.na(action)&&
        action %in% c("plan","start","run","restore","recover","audit","report","export","inspect"),
        "FINITE_GRAPH_ACTION","explicit registered graph action required")
    lifecycle <- sl_finite_graph_lifecycle_local(source,namespace,revision,study,purpose)
    switch(action,
        plan=lifecycle$context$plan,
        report=sl_m1_report_entry_local(source,namespace,revision,study,path,FALSE,lifecycle),
        export=sl_m1_export_entry_local(source,namespace,revision,study,path,store,FALSE,lifecycle),
        inspect=sl_m1_inspect_entry_local(source,namespace,revision,study,store,anchor,FALSE,lifecycle),
        sl_m1_execute_local(source,namespace,revision,study,path,action,slots,retry,reason,FALSE,lifecycle))
}
