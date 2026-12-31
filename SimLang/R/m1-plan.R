# M1B: the only planning input is a fresh, verified common scientific candidate.
# The prospective plan does not carry a bearer dispatch credential.
sl_m1_context_local <- function(source, namespace, revision, study, candidate=NULL, m2=FALSE, rc1=FALSE) {
    profile <- sl_installed_profile()
    verified <- if(rc1)sl_rc1_static_local(source,profile,namespace,revision,study)else sl_c16a_elaborate(source, profile, namespace, revision, study, m1=TRUE, m2=m2)
    sl_w1b_need(is.null(candidate) || identical(candidate, verified), "IR_REPLAY",
        "candidate differs from exact source reconstruction")
    ir <- verified$ir
    g <- ir$B$G[[1L]]
    fields <- sl_reg_get(ir$rho, g, "generator")$payload
    sl_w1b_need(length(fields$draws)==1L && length(fields$body)==1L &&
        identical(fields$body_names, fields$observation_names) && is.null(fields$definition),
        "M1_GENERATOR", "one inline directly observed draw required")
    observation <- fields$observation_names[[1L]]
    ast <- sl_parse(source, profile, "module")$tree$declarations
    selected <- Filter(function(x) x$tag=="study_declaration" &&
        identical(sl_key("study",sl_i3_path(namespace,"module",x$name),revision),ir$s), ast)[[1L]]
    generator <- Filter(function(x) x$tag=="generate", selected$body)[[1L]]
    draw <- Filter(function(x) x$tag=="draw", generator$body)[[1L]]
    sl_w1b_need(identical(sl_i3_canonical(sl_ast_payload(draw)), fields$body[[1L]]$rule),
        "M1_GENERATOR_CUSTODY", "draw must match the normalized contract")
    law <- sl_b_ungroup(draw$law)
    if(rc1)m2<-sl_f_call(law,"MVNormal",2L)
    if(m2){
        count_factor <- sl_b_ungroup(draw$count)$name
        factors <- character()
    }else{
        sl_w1b_need(sl_f_call(law,"Normal",2L) && length(draw$parents)==0L && !is.null(draw$count) &&
            sl_b_ungroup(draw$count)$tag=="name", "M1_GENERATOR", "fixed scalar Normal law and direct count required")
        factors <- vapply(law$arguments,function(a) {
            x <- sl_b_ungroup(a$expression)
            sl_w1b_need(x$tag=="name", "M1_LAW_PARAMETER", "law requires direct design factor bindings")
            x$name
        },character(1),USE.NAMES=FALSE)
        names(factors) <- c("mean","variance")
        count_factor <- sl_b_ungroup(draw$count)$name
        sl_w1b_need(length(unique(c(factors,count_factor)))==3L, "M1_GENERATOR_CONTEXT", "distinct count and private law factors required")
    }
    design <- sl_reg_get(ir$rho,ir$B$D[[1L]],"design")$payload
    public <- unlist(design$public_requested,use.names=FALSE)
    sl_w1b_need(setequal(public,count_factor) && all(c(count_factor,factors) %in% names(design$types)),
        "M1_INFORMATION", "only the sample count may be visible to ordinary methods")
    access <- vapply(verified$access,function(x)x$status,character(1))
    sl_w1b_need(all(access %in% c("authorized","no_external_information","pending_scientific_port_admission")),
        "M1_INFORMATION", "all applicable static information uses must be authorized")
    replication <- sl_reg_get(ir$rho,ir$B$R[[1L]],"replication")$payload
    scenarios <- sort(names(design$assignments),method="radix")
    sl_w1b_need(identical(replication$policy,"fixed") && replication$replicates %in% 1:4 &&
        length(scenarios) %in% 1:2, "M1_ROSTER", "bounded fixed cohort required")
    if(m2&&!rc1)sl_w1b_need(length(scenarios)==1L&&identical(replication$replicates,4L)&&
        identical(replication$seed,2026L),
        "M2_ROSTER","exact four-replication bivariate fixture required")
    if(rc1)sl_w1b_need(length(ir$B$M)%in%1:4,"RC1_METHOD_SCOPE","one to four compatible method invocations required")
    capacity <- as.integer(length(scenarios)*replication$replicates)
    config <- sl_5a_config(namespace,replication$seed,capacity)
    text <- rawToChar(source); Encoding(text) <- "UTF-8"
    law_source <- if(m2)NULL else sl_5d_text(text,draw$law)
    component <- sl_i3_path(sl_key_token(g),"local",observation)
    blocks <- setNames(lapply(seq_along(scenarios),function(i) {
        sid <- scenarios[[i]]
        row <- design$assignments[[sid]]
        for (method in verified$scenarios[[sid]]$methods) {
            registered <- sl_reg_get(ir$rho,method$owner,"method")$payload
            if(rc1){
                sl_w1b_need(all(vapply(method$inputs,function(b){
                    a<-b$actual$source
                    identical(b$status,"satisfied") && (a$form!="operation" ||
                        identical(b$actual$type,b$expected))
                },logical(1))),"RC1_INPUTS","resolved compatible method inputs required")
                next
            }
            target <- sl_d_target_get(ir$rho,registered$procedure$target)
            if(m2){
                sl_w1b_need(identical(method$inputs$n$actual$source$form,"context")&&
                    identical(method$inputs$n$actual$source$name,count_factor)&&
                    identical(method$inputs$Z$actual$source$form,"observed")&&
                    identical(method$inputs$Z$actual$source$name,observation)&&
                    all(vapply(method$inputs,function(b) identical(b$status,"satisfied"),logical(1))),
                    "M2_INPUTS","exact public extent and authorized observation projection required")
            }else{
                expected <- factors[[registered$procedure$witness$estimand]]
                sl_w1b_need(identical(names(target$context_schema),expected) &&
                    identical(target$definition$tag,"name") && identical(target$definition$name,expected),
                    "M1_TARGET", "procedure must address the corresponding scientific Normal parameter")
                sl_w1b_need(identical(method$inputs$n$actual$source$form,"context") &&
                    identical(method$inputs$n$actual$source$name,count_factor) &&
                    identical(method$inputs$X$actual$source$form,"observed") &&
                    identical(method$inputs$X$actual$source$name,observation) &&
                    all(vapply(method$inputs,function(b)identical(b$status,"satisfied"),logical(1))),
                    "M1_INPUTS","qualified method requires its bound public count and observed vector")
            }
        }
        if(rc1){
            scenario <- verified$scenarios[[sid]]
            for(e in scenario$evaluations){
                sl_c3_reference_check(ir$rho,e$reference,e$truth$identity)
                sl_rc1_reference_outcome_local(verified,profile,e$truth$identity)
            }
        }
        n <- sl_f_integer(row[[count_factor]],8L)
        if(m2){
            sl_w1b_need(identical(n,4L),"M2_EXTENT","approved extent four required")
            law_plan <- sl_w3c2_normal_contract(n,2L,"MVNormal")
            budget <- law_plan$budget
        }else{
            sl_w1b_need(n %in% c(4L,8L),"M1_EXTENT","only generated extents 4 and 8 are qualified")
            bindings <- lapply(design$types[factors],function(t)sl_c_binding(t,authorized=TRUE))
            inputs <- lapply(names(bindings),function(k)sl_m1_exact_scalar_local(design$types[[k]],row[[k]],k))
            names(inputs) <- names(bindings)
            base <- sl_e4_start(bindings,inputs,profile)
            law_plan <- sl_5c_plan(base,law_source,profile)
            budget <- as.integer(n*law_plan$steps_per_sample)
        }
        request <- sl_5a_request(sl_5a_address(namespace,sid,1L,"data",component),law_plan$contract,budget)
        list(scenario=sid,replications=replication$replicates,
            first_slot=as.integer((i-1L)*replication$replicates),
            last_slot=as.integer(i*replication$replicates-1L),count=n,
            request_template=request,law=law_plan)
    }),scenarios)
    requests <- unname(do.call(c,lapply(blocks,function(b) lapply(seq_len(b$replications),function(j)
        sl_c5_project_record(b$request_template,j,b$first_slot+j-1L)$request))))
    allocation <- sl_5a_register(sl_5a_start(config),requests)
    id <- list(schema=if(rc1)"SimLang-RC1-plan-v1"else if(m2)"SimLang-M2-plan-v1"else"SimLang-M1-plan-v1",purpose="trusted_serial_fixed_cohort",
        study=ir$s,source_sha256=sl_m1_source_hash(source),ir_sha256=sl_w1e4_hash(ir),
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo="sha256",serialize=FALSE),
        environment=list(R=R.version.string,platform=R.version$platform,arch=R.version$arch),
        namespace=namespace,revision=revision,replication=replication,scenario_order=scenarios,
        declared_units=capacity,config=config,blocks=blocks,allocation=allocation$registry,
        generator=g,observation=observation,methods=ir$B$M,evaluations=ir$B$E)
    if(m2)id$axes <- list(rows=as.list(seq_len(4L)),features=list("1","2"),order="row-major")
    if(rc1){
        id$dependency_graph <- verified$computational
        id$typed_dependencies <- sl_rc1_plan_contracts_local(verified)
        id$information <- list(policy=verified$policy,access=verified$access,
            observation_boundaries=verified$observation_boundaries)
    }
    plan <- sl_c5_roster_plan_local(list(schema=id$schema,plan_id=sl_w1e4_hash(id),identity=id,
        registered_state_realized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE))
    context <- list(plan=plan,verified=verified,profile=profile,text=text,ast=ast,m2=m2)
    if(rc1)context$rc1<-TRUE
    context
}

sl_m1_exact_scalar_local <- function(type, value, name) {
    x <- sl_a4_realize(type,list(value$literal),"literal",name)
    sl_w1b_need(identical(x$status,"Available") && identical(x$payload$items[[1L]]$relation,"exact"),
        "M1_EXACT_OPERAND","exact represented scenario premise required")
    x
}

sl_m1_plan <- function(source, namespace, revision, study, candidate=NULL) {
    sl_m1_context_local(source,namespace,revision,study,candidate)$plan
}

sl_m1_task_local <- function(plan,slot) {
    if(identical(plan$schema,"SimLang-RC2-plan-v1"))return(sl_rc2_task_local(plan,slot))
    h <- plan$identity
    loc <- sl_c5_roster_location(plan,slot)
    b <- h$blocks[[loc$scenario_index]]
    request <- sl_c5_project_record(b$request_template,loc$replication,slot)$request
    record <- sl_5a_lookup(h$allocation,request$address)
    sl_w1b_need(identical(request,record$request)&&identical(record$slot,slot),
        "M1_ALLOCATION","exact declared draw reservation required")
    list(plan_id=plan$plan_id,slot=slot,
        unit=list(study=h$study,scenario=b$scenario,replicate=loc$replication),
        port=list(producer=h$generator,output=h$observation),
        request=request,count=b$count,law=b$law)
}

sl_m1_observe_local <- function(context,slot) {
    plan <- context$plan
    task <- sl_m1_task_local(plan,slot)
    reg <- plan$identity$allocation
    if(context$m2){
        record <- sl_5a_lookup(reg,task$request$address)
        sample <- sl_w3c2_sample_local(reg$config,list(record=record,law=task$law))
    }else{
        cursor <- sl_5b_open(reg,task$request$address,task$request$contract)
        sample <- sl_5c_sample(reg,cursor,task$law,task$count,context$profile)
    }
    id <- list(unit=task$unit,port=task$port,plan_id=task$plan_id,slot=slot,
        sample_sha256=sl_w1e4_hash(sample))
    if(context$m2)id$axes <- plan$identity$axes
    list(identity=id,receipt_sha256=sl_w1e4_hash(id),sample=sample)
}

sl_m1_observation_check_local <- function(context,slot,receipt,replay=FALSE) {
    task <- sl_m1_task_local(context$plan,slot)
    sample <- receipt$sample
    expected <- list(unit=task$unit,port=task$port,plan_id=task$plan_id,slot=slot,
        sample_sha256=sl_w1e4_hash(sample))
    if(context$m2)expected$axes <- context$plan$identity$axes
    law_matches <- if(context$m2)identical(sample$algorithm,task$law$algorithm)&&
        identical(sample$component_algorithm,task$law$component_algorithm) else identical(sample$law,task$law$law)
    sl_w1b_need(identical(receipt$identity,expected) &&
        identical(receipt$receipt_sha256,sl_w1e4_hash(expected)) &&
        identical(sample$start$record$request,task$request) &&
        identical(sample$start$record$slot,slot) && identical(sample$start$used,0L) &&
        identical(sample$cursor$record,sample$start$record) &&
        identical(sample$contract,task$law$contract) && law_matches &&
        identical(sample$count,task$count) && identical(sample$primitive_steps,task$request$budget) &&
        identical(sample$cursor$used,task$request$budget),
        "M1_OBSERVATION_CUSTODY","observation does not match the exact planned unit and draw")
    if(context$m2){
        if(identical(sample$status,"Available")){
            sl_w1b_need(identical(sample$payload$order,"row-major")&&
                identical(sample$type,sl_c_type("Real",lapply(task$law$shape,sl_c_dim))),
                "M2_OBSERVATION_CARRIER","exact ordered observation carrier required")
            sl_w3c2_decode(sample,task$law$shape)
        }else sl_w1b_need(identical(sample$status,"Unavailable")&&is.null(sample$payload),
            "M2_OBSERVATION_CARRIER","an unavailable draw cannot expose a partial sample")
        if(replay)sl_w1b_need(identical(receipt,sl_m1_observe_local(context,slot)),
            "M2_OBSERVATION_REPLAY","same-build sample differs from reconstructed draw")
    }else if(replay)sl_5c_replay(context$plan$identity$allocation,task$law,sample,context$profile)
    invisible(TRUE)
}

sl_m2_plan <- function(source,namespace,revision,study,candidate=NULL) {
    sl_m1_context_local(source,namespace,revision,study,candidate,m2=TRUE)$plan
}
