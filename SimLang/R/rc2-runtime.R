# I3/I5/I6: a verified common IR feeds the existing allocation and event engine.
sl_rc2_static_local <- function(source,profile,namespace,revision,study=NULL,max_rows=256L,evaluation_profile=NULL) {
    ds<-sl_parse(source,profile,"module")$tree$declarations
    studies<-Filter(function(d)d$tag=="study_declaration"&&(is.null(study)||d$name==study),ds)
    sl_w1b_need(length(studies)==1L,"RC2_STUDY","one selected native study required")
    candidate<-sl_c16a_elaborate(source,profile,namespace,revision,studies[[1L]]$name,
        max_rows=max_rows,m1=TRUE,m2=TRUE,rc1=TRUE,rc2=TRUE,evaluation_profile=evaluation_profile)
    sl_w1b_need(all(vapply(candidate$access,function(a)
        a$status%in%c("authorized","no_external_information","pending_scientific_port_admission"),logical(1))),
        "RC2_INFORMATION","authorized ordinary graph required")
    for(s in candidate$scenarios)for(m in s$methods)for(n in names(m$locals))
        if(!is.null(m$locals[[n]]$adapter))sl_rc2_adapter_access_local(candidate,m$owner,n)
    candidate
}

sl_rc2_graph_plan_local <- function(source,namespace,revision,study=NULL,resources=NULL,evaluation_profile=NULL) {
    evaluation_profile<-sl_sr_profile_local(evaluation_profile,"common_probability")
    resources<-sl_rc2_resources_local(resources)
    profile<-sl_installed_profile()
    verified<-sl_rc2_static_local(source,profile,namespace,revision,study,
        if(is.null(resources))256L else as.integer(resources$max_scenarios),evaluation_profile)
    ir<-verified$ir
    g<-ir$B$G[[1L]]
    generator<-sl_reg_get(ir$rho,g,"generator")$payload
    ds<-sl_parse(source,profile,"module")$tree$declarations
    selected<-Filter(function(d)d$tag=="study_declaration"&&identical(
        sl_key("study",sl_i3_path(namespace,"module",d$name),revision),ir$s),ds)[[1L]]
    g_ast<-if(is.null(generator$definition))Filter(function(d)d$tag=="generate",selected$body)[[1L]]else
        Filter(function(d)d$tag=="generate_declaration"&&identical(
            sl_key("generator",sl_i3_path(namespace,"module",d$name),revision),generator$definition),ds)[[1L]]
    need<-sl_w1b_need
    names_body<-unlist(generator$body_names,use.names=FALSE)
    entries<-setNames(generator$body,names_body)
    draws<-generator$draws
    composed<-any(vapply(verified$scenarios,function(s)length(s$operations)>0L,logical(1)))
    generator_sha256<-if(composed)sl_w1e4_hash(sl_ast_payload(g_ast))else NULL
    need(length(draws) %in% 1:16&&length(entries)<=32L&&length(ir$B$M)%in%1:4,
        "RC2_GRAPH_RESOURCE","bounded stochastic graph and method roster required")
    replication<-sl_reg_get(ir$rho,ir$B$R[[1L]],"replication")$payload
    design<-sl_reg_get(ir$rho,ir$B$D[[1L]],"design")$payload
    scenario_ids<-sort(names(design$assignments),method="radix")
    stream_count<-as.integer(length(draws))
    if(is.null(resources)){
        need(!any(vapply(verified$scenarios,function(s)any(vapply(s$methods,function(m)
            !is.null(m$inference),logical(1))),logical(1))),"RC2_RESOURCE_CONTRACT","inference requires explicit work limits")
        need(identical(replication$policy,"fixed")&&replication$replicates%in%1:4&&length(scenario_ids)%in%1:4,
            "RC2_ROSTER","bounded fixed serial roster required")
    }else roster<-sl_rc2_resource_roster_local(resources,scenario_ids,replication,stream_count,composed)
    source_hash<-sl_m1_source_hash(source)
    software<-digest::digest(file=sl_installed_manifest(),algo="sha256",serialize=FALSE)
    profiles<-sl_rc2_sampler_profiles(rows=TRUE)
    blocks<-setNames(lapply(seq_along(scenario_ids),function(i){
        sid<-scenario_ids[[i]]
        scenario<-verified$scenarios[[sid]]
        row<-design$assignments[[sid]]
        genotype<-lapply(names(generator$inputs),function(n){
            t<-generator$inputs[[n]]$type
            value<-if(is.null(generator$definition))row[[n]]else scenario$generator_inputs[[n]]$actual$value
            need(!is.null(value),"RC2_GENERATOR_INPUT","deterministic scenario premise required")
            outcome<-sl_a4_realize(t,list(value$literal),"literal",n)
            need(outcome$status=="Available","RC2_GENERATOR_INPUT","finite represented premise required")
            list(type=t,premise=sl_b_scalar(value$literal),outcome=outcome)
        })
        names(genotype)<-names(generator$inputs)
        dimensions<-lapply(genotype,function(a)sl_b_dim_binding(a$type$domain,a$premise,TRUE))
        template<-function(n){
            d<-draws[[n]];statement<-entries[[n]]$rule
            law<-d$law$type$law;sampler<-profiles[[law]]
            need(!is.null(sampler),"RC2_LAW_UNQUALIFIED","registered RC2 realization required")
            t<-sl_c_resolve_extents_local(d$law$type$sample,dimensions)
            if(law=="PointMass"&&identical(t$kind,"array"))sampler$algorithm<-"vector-point-mass-exact-v1"
            count<-if(is.null(statement$count))1L else {
                dim<-sl_b_dimension(statement$count,dimensions,positive=FALSE)
                need(identical(dim$status,"satisfied"),"RC2_DRAW_COUNT","resolved exact deterministic extent required")
                sl_5a_int(dim$value,0L,4096L)
            }
            outcome_type<-if(is.null(statement$count))t else
                sl_c_type(t$domain,c(list(sl_c_dim(count)),t$dimensions))
            bound<-sampler$bound_per_sample
            rows<-law %in% sl_row_law_names
            if(rows){
                need(!is.null(resources)&&count==1L,"ROW_RESOURCE","explicit resource contract and one ordered product required")
                family<-switch(law,IndependentNormal="Normal",IndependentPoisson="Poisson",{
                    selector<-sl_b_ungroup(statement$law$arguments[[1L]]$expression)
                    need(identical(selector$tag,"name")&&selector$name %in% unlist(design$public_requested,use.names=FALSE),
                        "ROW_FAMILY","exact public scenario selector required")
                    sl_row_family(sl_c4_values(genotype[[selector$name]]$outcome))
                })
                bound<-sl_c4_shape(t)[[1L]]*if(family=="Normal")2L else 1L
            }
            if(!is.null(resources)&&law=="MVNormal"&&all(vapply(t$dimensions,function(d)d$status=="satisfied",logical(1))))
                bound<-min(bound,2L*sl_c4_shape(t)[[1L]])
            a<-sl_5a_address(namespace,sid,1L,"data",sl_i3_path(sl_key_token(g),"local",n))
            contract<-sl_i3_path(if(composed)"RC4-declared-draw-r1"else"RC2-declared-draw-r1",
                if(composed)generator_sha256 else source_hash,software,sl_key_token(g),sampler$algorithm,
                sl_w1e4_hash(d),as.character(count))
            stream<-list(component=n,visibility=if(n%in%unlist(generator$observation_names,use.names=FALSE))"observed"else"private",
                count=count,type=outcome_type,law=law,request_template=sl_5a_request(a,contract,
                    as.integer(max(1L,count*bound))))
            if(rows){
                stream$row_family<-family
                stream$response_rows<-sl_c4_shape(t)[[1L]]
            }
            if(!is.null(resources))stream$primitive_bound<-count*bound
            stream
        }
        streams<-setNames(lapply(names(draws),template),names(draws))
        need(sum(vapply(streams,function(a)prod(as.double(sl_c4_shape(a$type))),numeric(1)))<=4096,
            "RC2_GRAPH_RESOURCE","unit represented draw resource exceeded")
        for(method in scenario$methods)for(b in method$inputs){
            f<-b$actual$source
            need(identical(b$status,"satisfied")&&f$form%in%c("observed","context","literal","operation"),
                "RC2_METHOD_INPUT","resolved ordinary method operands required")
            if(f$form=="observed")
                need((!is.null(streams[[f$name]])||identical(entries[[f$name]]$form,"alias"))&&identical(f$owner,g)&&
                    identical(sl_c4_shape(scenario$observed[[f$name]]$type),sl_c4_shape(b$expected)),
                    "RC2_OBSERVATION_SHAPE","exact observed draw producer and shape required")
        }
        for(op in scenario$operations)for(p in op$ports)for(a in p$inputs)
            if(a$form=="observed")need(!is.null(streams[[a$name]])&&
                identical(streams[[a$name]]$visibility,"observed")&&
                identical(sl_c4_shape(streams[[a$name]]$type),sl_c4_shape(a$type)),
                "RC2_OBSERVATION_SHAPE","exact released observation shape required for auxiliary computation")
        if(is.null(evaluation_profile))
            for(e in scenario$evaluations)if(!is.null(e$truth))
                sl_rc1_reference_outcome_local(verified,profile,e$truth$identity)
        block<-list(scenario=sid,replications=replication$replicates,
            first_slot=as.integer((i-1L)*replication$replicates),last_slot=as.integer(i*replication$replicates-1L),
            streams=streams,premises=genotype)
        fixed<-setdiff(names(scenario$observed),names(streams))
        if(length(fixed))block$fixed_elements<-sum(vapply(fixed,
            function(n)prod(sl_c4_shape(scenario$observed[[n]]$type)),numeric(1)))
        block
    }),scenario_ids)
    units<-as.integer(length(scenario_ids)*replication$replicates)
    # A one-scenario composed plan reserves the existing four-unit limit.
    # Ordinary plans retain their exact-capacity registration.
    if(is.null(resources)){
        reserved<-composed&&length(scenario_ids)==1L
        capacity<-if(reserved)4L*stream_count else units*stream_count
    }else{
        reserved<-roster$reservation
        capacity<-roster$capacity
        inventory<-sl_rc2_resource_inventory_local(resources,roster,blocks,verified$scenarios,ir$B$M)
    }
    config<-sl_5a_config(namespace,replication$seed,capacity)
    requests<-vector("list",units*stream_count)
    position<-0L
    for(b in blocks)for(j in seq_len(b$replications))for(s in b$streams){
        a<-s$request_template
        a$address$replicate<-j
        position<-position+1L
        requests[[position]]<-a
    }
    allocation<-sl_5a_register(sl_5a_start(config),requests)$registry
    h<-list(schema="SimLang-RC2-plan-v1",purpose="trusted_serial_fixed_cohort",study=ir$s,
        source_sha256=source_hash,ir_sha256=sl_w1e4_hash(ir),software_manifest_sha256=software,
        environment=list(R=R.version.string,platform=R.version$platform,arch=R.version$arch),
        namespace=namespace,revision=revision,replication=replication,scenario_order=scenario_ids,
        declared_units=units,streams_per_unit=stream_count,declared_streams=units*stream_count,config=config,
        blocks=blocks,allocation=allocation,generator=g,methods=ir$B$M,evaluations=ir$B$E,
        dependency_graph=verified$computational,typed_dependencies=sl_rc1_plan_contracts_local(verified,rc2=TRUE),
        trusted_adapters=sl_rc2_adapter_registry_local(),
        information=list(policy=verified$policy,access=verified$access,
            observation_boundaries=verified$observation_boundaries))
    if(any(vapply(verified$scenarios,function(s)any(vapply(s$methods,function(m)
        any(vapply(m$locals,function(l)isTRUE(l$adapter$regression),logical(1))),logical(1))),logical(1))))
        h$trusted_adapters<-c(h$trusted_adapters,sl_regression_registry_local())
    if(!is.null(resources)&&!is.null(inventory$declared_work$procedures))
        h$trusted_adapters<-c(h$trusted_adapters,sl_regression_registry_local(TRUE))
    if(composed)h$shared_contract<-"ordinary_verified_observation_producers_v1"
    if(!is.null(resources))h$resources<-inventory
    if(!is.null(evaluation_profile)){
        h$evaluation_profile<-evaluation_profile
        h$references<-sl_sr_references_local(verified,profile,source_hash,evaluation_profile)
    }
    plan<-sl_c5_roster_plan_local(list(schema=h$schema,identity=h,plan_id=sl_w1e4_hash(h),
        registered_state_realized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE),
        exact_capacity=!reserved)
    list(plan=plan,verified=verified,ast=ds,text=enc2utf8(rawToChar(source)),entries=entries,
        generation=g_ast,study=selected$name,profile=profile,rc1=TRUE,rc2=TRUE,m2=FALSE)
}

sl_rc2_unit_key_local <- function(plan,slot) {
    loc<-sl_c5_roster_location(plan,slot)
    list(study=plan$identity$study,scenario=plan$identity$scenario_order[[loc$scenario_index]],
        replicate=loc$replication)
}

sl_rc2_task_local <- function(plan,slot) {
    h<-plan$identity
    unit<-sl_rc2_unit_key_local(plan,slot)
    b<-h$blocks[[unit$scenario]]
    streams<-lapply(seq_along(b$streams),function(i){
        s<-b$streams[[i]]
        record<-sl_c5_project_record(s$request_template,unit$replicate,
            as.integer(slot*h$streams_per_unit+i-1L))
        # The opt-in registry is built and validated during source reconstruction.
        assigned<-if(is.null(h$resources))sl_5a_lookup(h$allocation,record$request$address)else
            h$allocation$records[[record$slot+1L]]
        sl_w1b_need(identical(record,assigned),
            "RC2_ALLOCATION","exact allocated draw identity required")
        c(s,list(record=record))
    })
    names(streams)<-names(b$streams)
    list(plan_id=plan$plan_id,slot=slot,unit=unit,streams=streams,premises=b$premises)
}

sl_rc2_sample_local <- function(D,t,count,allocation,stream,id) {
    d<-D$payload$rc2
    if(identical(D$type$law,"MVNormal")){
        q<-sl_c4_shape(D$type$sample)
        represented_shape<-sl_c4_shape(t)
        rank<-d$factor$rank
        sl_w1b_need(length(q)==1L&&identical(t,stream$type)&&identical(count,stream$count)&&
            identical(stream$law,D$type$law)&&identical(utils::tail(represented_shape,1L),q)&&
            identical(d$factor$order,q)&&length(d$parameters$mean)==q&&
            length(d$parameters$covariance)==q*q&&length(rank)==1L&&rank>=0L&&rank<=q&&
            length(d$factor$factor_bits)==q*rank&&identical(d$steps,2L*rank)&&
            identical(d$profile$algorithm,sl_rc2_sampler_profiles()$MVNormal$algorithm),
            "RC2_SAMPLE_SHAPE","exact multivariate sampler width, rank, law and plan required")
    }
    if(D$type$law %in% sl_row_law_names)
        sl_w1b_need(count==1L&&identical(d$family,stream$row_family)&&
            length(d$rows)==stream$response_rows&&identical(t,stream$type),
            "ROW_SAMPLER_CUSTODY","exact planned row family and extent required")
    sl_w1b_need(d$steps*count<=stream$record$request$budget,
        "RC2_SAMPLE_BUDGET","realized sampler exceeds reserved primitive transitions")
    start<-sl_5b_open(allocation,stream$record$request$address,stream$record$request$contract)
    batch<-sl_5b_draw(allocation,start,as.integer(d$steps*count))
    values<-lapply(seq_len(count),function(i){
        ix<-(i-1L)*d$steps+seq_len(d$steps)
        sl_rc2_transform_local(D,batch$uniforms[ix],batch$numerators[ix])
    })
    bad<-which(!vapply(values,function(x)x$status=="Available",logical(1)))
    provenance<-sl_a4_provenance(id,"rc2_generated_representation")
    exact<-D$type$law%in%c("Bernoulli","Binomial","Poisson","IndependentPoisson") ||
        identical(d$family,"Poisson") ||
        (D$type$law=="PointMass"&&all(unlist(d$evidence$x$exact,use.names=FALSE)))
    o<-if(length(bad))sl_a4_unavailable(t,values[[bad[[1L]]]]$code,provenance,
        "represented transformation unavailable")else{
        items<-unname(as.list(unlist(lapply(values,`[[`,"value"),use.names=FALSE)))
        sl_a4_realize(t,items,"native",id,if(t$kind=="array")sl_c4_shape(t)else NULL)
    }
    if(o$status=="Available"){
        for(i in seq_along(o$payload$items))o$payload$items[[i]]$relation<-"stochastic_represented"
        o$provenance<-provenance
    }
    list(result=sl_e4_record(o,exact=rep(exact,length(o$payload$items)),backend=d$profile$algorithm),
        sample=list(algorithm=d$profile$algorithm,start=start,cursor=batch$cursor,
            count=count,numerators=batch$numerators,primitive_steps=batch$primitive_steps,
            law_sha256=sl_w1e4_hash(D),evidence="represented_law_fixed_grid"))
}

sl_rc2_generator_walk_local <- function(context,task,realize_draw) {
    for(n in names(task$premises))
        sl_m1_access_local(context,context$plan$identity$generator,"input",n)
    env<-lapply(task$premises,function(a)sl_c_binding(a$type,authorized=TRUE))
    store<-lapply(task$premises,function(a)sl_e4_input(a$outcome,a$type))
    entries<-context$entries
    for(n in names(task$streams))entries[[n]]$type<-task$streams[[n]]$type
    generator<-context$plan$identity$generator
    dimensions<-lapply(task$premises,function(a)sl_b_dim_binding(a$type$domain,a$premise,TRUE))
    for(n in names(entries))if(entries[[n]]$form=="alias")
        entries[[n]]$type<-sl_c_resolve_extents_local(entries[[n]]$type,dimensions)
    evaluate<-function(a,env,store,id){
        if(startsWith(id,"generator:"))sl_m1_access_local(context,generator,"local",substring(id,11L))
        sl_e4_core(sl_5d_text(context$text,a),context$profile,env,store,id,rc2=TRUE,dimensions=dimensions)
    }
    draw<-function(x,e,env,store){
        sl_m1_access_local(context,generator,"local",x$name)
        covariance_source<-sl_rc2_covariance_source_local(x$law,entries,task$premises)
        law<-sl_e4_core(sl_5d_text(context$text,x$law),context$profile,env,store,
            "rc2-sampling-law",rc2=TRUE,dimensions=dimensions,covariance_source=covariance_source)
        if(law$status!="Available")return(list(status=law$status,parents=e$parents,law=law,
            sample=NULL,result=NULL))
        s<-task$streams[[x$name]]
        sl_w1b_need(identical(law$outcome$type$law,s$law),"RC2_LAW_CUSTODY","exact declared law required")
        r<-realize_draw(law,s,x$name)
        if(!is.null(s$row_family)&&!is.null(r$sample))r$sample$row_steps<-law$outcome$payload$rc2$row_steps
        c(list(status=if(is.null(r$result))"Withheld"else r$result$status,parents=e$parents,law=law),r)
    }
    sl_c7_generator_walk_local(context$generation$body,entries,evaluate,draw,env,store)
}

sl_rc2_generator_local <- function(context,task) {
    y<-sl_rc2_generator_walk_local(context,task,function(law,s,name)
        sl_rc2_sample_local(law$outcome,s$type,s$count,context$plan$identity$allocation,s,
            paste0("generated:",name)))
    generator<-context$plan$identity$generator
    observed<-if(y$halt)list()else y$store[names(context$verified$scenarios[[task$unit$scenario]]$observed)]
    id<-list(unit=task$unit,plan_id=task$plan_id,producer=generator,records=y$records,
        observed=observed,status=if(y$halt)"Withheld"else"Available")
    list(record=id,sha256=sl_w1e4_hash(id))
}

sl_rc2_observed_operand_local <- function(context,observation,owner,name,type) {
    r<-observation$record$observed[[name]]
    sl_w1b_need(identical(owner,context$plan$identity$generator)&&
        identical(owner,observation$record$producer)&&identical(r$status,"Available")&&
        identical(sl_c4_shape(r$outcome$type),sl_c4_shape(type)),
        "RC2_OBSERVATION_CUSTODY","exact released producer and compatible observation carrier required")
    r$outcome$type<-type
    sl_i3_canonical(r)
}

sl_rc2_method_session_local <- function(context,task,key,m,observation,shared) {
    bindings<-lapply(m$inputs,function(b)sl_c_binding(b$expected,authorized=TRUE))
    links<-list()
    input<-setNames(lapply(names(m$inputs),function(n){
        b<-m$inputs[[n]];a<-b$actual$source
        sl_m1_access_local(context,key,"input",n)
        if(a$form%in%c("literal","context")){
            o<-sl_a4_realize(b$expected,list(b$actual$value$literal),"literal",n)
            sl_w1b_need(o$status=="Available","RC2_METHOD_INPUT","finite represented binding required")
            return(sl_e4_input(o,b$expected))
        }
        if(identical(a$form,"operation")){
            r<-sl_rc1_shared_read_local(context,task,key,n,b,shared,observation$sha256)
            links[[n]]<<-r$link
            return(r$result)
        }
        sl_rc2_observed_operand_local(context,observation,a$owner,a$name,b$expected)
    }),names(m$inputs))
    dimensions <- lapply(Filter(function(b)!is.null(b$actual$value),m$inputs),
        function(b)sl_b_dim_binding(b$expected$domain,b$actual$value,TRUE))
    list(base=NULL,state=list(env=bindings,store=input,dimensions=dimensions),links=links)
}

sl_rc2_unit_local <- function(context,slot) {
    task<-sl_rc2_task_local(context$plan,slot)
    obs<-sl_rc2_generator_local(context,task)
    composed<-!is.null(context$plan$identity$shared_contract)
    shared<-if(composed&&obs$record$status=="Available")
        sl_rc1_shared_realize_local(context,task,NULL,obs$sha256,observation=obs)else list()
    keys<-context$plan$identity$methods
    methods<-setNames(lapply(keys,function(k){
        if(obs$record$status!="Available")return(NULL)
        m<-context$verified$scenarios[[task$unit$scenario]]$methods[[sl_key_token(k)]]
        session<-sl_rc2_method_session_local(context,task,k,m,obs,shared)
        r<-sl_m1_realize_method_local(context,task,k,NULL,obs$sha256,rounded=TRUE,session=session)
        r$admission<-sl_m1_admit_method_local(context,task,k,r$outputs,obs$sha256,
            rounded=TRUE,fits=r$adapter_fits,session=session)
        r
    }),vapply(keys,sl_key_token,character(1)))
    record<-list(schema="SimLang-RC2-unit-v1",plan_id=task$plan_id,slot=slot,unit=task$unit,
        observation=obs,methods=methods,status=if(obs$record$status=="Available")"Recorded"else"GeneratorUnavailable")
    if(composed)record$shared<-shared
    list(record=record,sha256=sl_w1e4_hash(record))
}

sl_rc2_receipt_check_local <- function(context,slot,receipt) {
    task<-sl_rc2_task_local(context$plan,slot)
    r<-receipt$record
    obs<-r$observation
    need<-sl_w1b_need
    need(identical(r$schema,"SimLang-RC2-unit-v1")&&identical(r$plan_id,task$plan_id)&&
        identical(r$slot,slot)&&identical(r$unit,task$unit)&&identical(receipt$sha256,sl_w1e4_hash(r))&&
        identical(obs$record$unit,task$unit)&&identical(obs$record$plan_id,task$plan_id)&&
        identical(obs$record$producer,context$plan$identity$generator)&&
        identical(obs$sha256,sl_w1e4_hash(obs$record)),
        "RC2_RECEIPT_CUSTODY","exact effective source, unit and observation version required")
    need(identical(names(obs$record$records),names(context$entries))&&
        identical(names(r$methods),vapply(context$plan$identity$methods,sl_key_token,character(1))),
        "RC2_RECEIPT_INVENTORY","exact declared graph and method inventory required")
    for(n in names(task$streams)){
        graph_record<-obs$record$records[[n]]
        sample<-graph_record$sample
        if(is.null(sample))next
        s<-task$streams[[n]]
        d<-graph_record$law$outcome$payload$rc2
        if(!is.null(s$row_family))need(identical(d$family,s$row_family)&&
            identical(sample$row_steps,d$row_steps)&&length(d$row_steps)==s$response_rows&&
            sum(unlist(d$row_steps))==d$steps,
            "ROW_SAMPLER_CUSTODY","exact row-to-primitive assignments required")
        k<-as.integer(d$steps*s$count)
        allocation<-context$plan$identity$allocation
        need(identical(sample$start,sl_5b_at(allocation$config,s$record,0L))&&
            identical(sample$cursor,sl_5b_at(allocation$config,s$record,k))&&
            identical(sample$primitive_steps,k)&&length(sample$numerators)==k&&
            identical(sample$law_sha256,sl_w1e4_hash(graph_record$law$outcome))&&
            identical(sample$algorithm,d$profile$algorithm),
            "RC2_SAMPLE_CUSTODY","exact reserved stream and realized law receipt required")
    }
    composed<-!is.null(context$plan$identity$shared_contract)
    if(obs$record$status!="Available"){
        need(identical(r$status,"GeneratorUnavailable")&&!length(obs$record$observed)&&
            all(vapply(r$methods,is.null,logical(1)))&&(!composed||identical(r$shared,list())),
            "RC2_BLOCKED_CUSTODY","unavailable generation cannot supply method results")
        return(invisible(TRUE))
    }
    expected<-names(context$verified$scenarios[[task$unit$scenario]]$observed)
    need(identical(r$status,"Recorded")&&identical(names(obs$record$observed),expected),
        "RC2_OBSERVATION_CUSTODY","complete effective observation projection required")
    for(n in expected)need(identical(obs$record$observed[[n]],obs$record$records[[n]]$result),
        "RC2_OBSERVATION_CUSTODY","projection must be the effective producer result")
    if(composed)sl_rc1_shared_check_local(context,task,r$shared,obs$sha256)
    for(k in context$plan$identity$methods){
        m<-r$methods[[sl_key_token(k)]]
        expected_method<-context$verified$scenarios[[task$unit$scenario]]$methods[[sl_key_token(k)]]
        shared_inputs<-Filter(function(b)identical(b$actual$source$form,"operation"),expected_method$inputs)
        links<-lapply(names(shared_inputs),function(n)sl_rc1_shared_read_local(context,task,k,n,
            shared_inputs[[n]],r$shared,obs$sha256)$link)
        if(length(links))names(links)<-names(shared_inputs)
        need(identical(m$shared_inputs,links),"RC1_SHARED_CUSTODY","exact consuming formal producer links required")
        expected_fits<-Filter(function(x)!is.null(x$adapter)&&!identical(x$active,FALSE),expected_method$locals)
        # Selecting fits from named non-adapter locals can yield named list().
        # Both empty inventories denote zero fits.
        need(is.list(m$adapter_fits)&&identical(as.character(names(m$adapter_fits)),
            as.character(names(expected_fits))),"RC2_ADAPTER_CUSTODY","exact fit inventory required")
        for(n in names(expected_fits)){
            f<-m$adapter_fits[[n]]
            need(identical(f$sha256,sl_w1e4_hash(f$record))&&identical(f$record$plan_id,task$plan_id)&&
                identical(f$record$unit,task$unit)&&identical(f$record$invocation,k)&&
                identical(f$record$observation_sha256,obs$sha256)&&
                identical(f$record$entry_sha256,expected_fits[[n]]$adapter$entry_sha256),
                "RC2_ADAPTER_CUSTODY","fit must belong to exact effective observed input and registration")
            spec<-expected_fits[[n]]$adapter
            if(isTRUE(spec$regression)){
                session<-sl_rc2_method_session_local(context,task,k,expected_method,obs,r$shared)
                entry<-context$plan$identity$trusted_adapters[[spec$key]]
                operands<-sl_rc2_fit_operands_local(entry,session$state)
                need(identical(f$record$operands_sha256,sl_w1e4_hash(operands)),
                    "REGRESSION_OPERAND_CUSTODY","exact ordered observed operands required")
                if(isTRUE(spec$inference)&&identical(f$record$fit$status,"Available")){
                    out<-f$record$fit
                    evidence<-sl_inf_fit_evidence_local(entry,out,operands[[1L]],operands[[2L]],
                        out$diagnostics$rank,out$inference$residual_df)
                    need(identical(evidence,out$inference),"INFERENCE_FIT_CUSTODY","fitted quantities must replay from authenticated operands")
                }
            }
        }
        if(!is.null(expected_method$inference)){
            session<-sl_rc2_method_session_local(context,task,k,expected_method,obs,r$shared)
            recreated<-sl_m1_realize_method_local(context,task,k,NULL,obs$sha256,rounded=TRUE,
                session=session,retained_fits=m$adapter_fits)
            need(identical(m$outputs,recreated$outputs),"INFERENCE_OUTPUT_CUSTODY",
                "deterministic projections must replay from retained fits without refitting")
        }
        session<-if(is.null(context$plan$identity$evaluation_profile))NULL else
            sl_rc2_method_session_local(context,task,k,expected_method,obs,r$shared)
        need(identical(m$invocation,k)&&identical(m$definition,expected_method$definition)&&
            identical(m$unit,task$unit)&&identical(m$observation_sha256,obs$sha256)&&
            identical(m$admission,sl_m1_admit_method_local(context,task,k,m$outputs,obs$sha256,TRUE,m$adapter_fits,session)),
            "RC2_METHOD_CUSTODY","exact effective observations and admitted output ports required")
    }
    invisible(TRUE)
}

sl_rc2_lifecycle_local <- function(source,namespace,revision,study=NULL,store=NULL,snapshot_label=NULL,resources=NULL,evaluation_profile=NULL) {
    ctx<-sl_rc2_graph_plan_local(source,namespace,revision,study,resources,evaluation_profile)
    request<-sl_m1_requests_local(ctx,ctx$study)
    if(!is.null(evaluation_profile))request$evaluation_profile<-evaluation_profile
    if(!is.null(store)||!is.null(snapshot_label))
        sl_w1b_need(identical(store,request$store)&&identical(snapshot_label,request$snapshot),
            "RC2_REQUEST_CUSTODY","exact declared store and snapshot required")
    header<-sl_w1g3_header(ctx$plan)
    header$schema<-"SimLang-RC2-ledger-v1"
    header$request<-request
    header$retention<-"full_bounded_represented_evidence"
    if(!is.null(ctx$plan$identity$resources))header$max_attempts<-as.integer(ctx$plan$identity$resources$limits$max_attempts)
    list(context=ctx,header=header,validator=function(receipt,plan,slot){
        sl_w1b_need(identical(plan$plan_id,ctx$plan$plan_id),"RC2_LEDGER_PLAN","exact common plan required")
        sl_rc2_receipt_check_local(ctx,slot,receipt)
    })
}
