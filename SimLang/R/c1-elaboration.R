# C1.6A: one source-bound common elaboration entry, scoped normalized
# scientific candidate. Book II root I=(v,s,rho,B). No new executor.
sl_c16a_elaborate <- function(source,profile,namespace,revision,study,max_rows=256L,m1=FALSE,m2=FALSE,rc1=FALSE,rc2=FALSE,evaluation_profile=NULL) {
    need<-sl_c12a_need
    q<-sl_c15c_resolve(source,profile,namespace,revision,study,max_rows,m1=m1,m2=m2,rc1=rc1,rc2=rc2,evaluation_profile=evaluation_profile)
    info<-q$information;m<-info$dependency$elaboration;p<-m$ports;u<-p$inputs
    st<-u$structural;sk<-st$study
    root<-Filter(function(r)identical(r$study,sk),st$declaration$roots)[[1L]]
    B<-root$B;syntax<-st$declaration$index$registry
    need(identical(names(B),c("A","D","G","T","M","E","R"))&&
        all(lengths(B[c("A","D","G","M","E","R")])>0L)&&
        all(lengths(B[c("D","G","R")])==1L),
        "IR_ROOT","complete selected responsibility collections required")
    need(rc1||!length(root$auxiliary),"IR_AUXILIARY_PROFILE","auxiliary operation normalization pending")
    reg<-sl_registry(namespace)
    put<-function(k,payload,edges=list()){
        reg<<-sl_reg_add(reg,sl_record(k,payload,edges))
    }
    # Registered mathematical operations are shared, exact declarations.
    for(r in (if(rc2)sl_c2_registry("common_probability")else if(m1)sl_c2_registry("W1C")else sl_c_registry())$records)reg<-sl_reg_add(reg,r)
    if(rc2){
        scoped<-sl_c2_rc2s_signatures()
        used<-unlist(lapply(q$reported_expression_candidates,function(b)
            vapply(b$operations,function(o)sl_i3_path(o$form,o$id),character(1))),
            use.names=FALSE)
        for(k in intersect(names(scoped),used))
            put(sl_key("operation",k,scoped[[k]]$revision),scoped[[k]])
    }
    if(rc2)for(r in p$registry$records)
        if(identical(r$payload$scope,"registered_inference_procedure"))reg<-sl_reg_add(reg,r)
    for(k in B$A)put(k,list(question=sl_reg_get(syntax,k,"aim")$payload,
        evaluation_link_status="pending_aim_interpretation"))
    d<-u$design;dc<-d$composition$source_contract
    dk<-B$D[[1L]];gk<-B$G[[1L]];rk<-B$R[[1L]]
    put(dk,list(types=d$types,factor_rules=dc$syntax,
        dependencies=lapply(dc$dependencies,as.list),
        assignments=d$assignments,public_requested=d$public_requested,
        restrictions=dc$restriction_contracts,selection_ledger=dc$selection_ledger,
        weighting="not_declared",status=d$status))
    definitions<-list()
    for(v in st$invocations){
        k<-v$definition
        definitions[[sl_key_token(k)]]<-k
    }
    for(k in definitions){
        x<-sl_reg_get(syntax,k)$payload
        put(k,list(form="reusable_template",body=x$body))
    }
    g<-u$generator_contract
    gi<-st$invocations[[sl_key_token(gk)]]
    gb<-lapply(g$entries,function(a)list(form=a$form,type=a$type,
        rule=a$syntax,parents=as.list(a$parents)))
    gd<-lapply(g$draws,function(a)list(type=a$type,law=a$law$contract,
        count=if(is.null(a$count))NULL else a$count$contract,
        parents=as.list(a$parents),realization="pending"))
    ge<-list(sl_edge("data",dk))
    if(!is.null(gi))ge<-c(ge,list(sl_edge("template",gi$definition)))
    put(gk,list(definition=if(is.null(gi))NULL else gi$definition,
        inputs=lapply(g$inputs,function(x)list(type=x$type,syntax=x$syntax)),
        bindings=if(is.null(gi))NULL else gi$bindings,body=unname(gb),
        body_names=as.list(names(gb)),draws=gd,
        observation_names=as.list(names(g$observed)),realization="pending"),ge)
    for(k in B$T){
        t<-p$target_contracts[[sl_key_token(k)]]
        put(k,t$contract,list(sl_edge("data",dk)))
    }
    if(rc1)for(op in u$inventory$operations)put(op$owner,
        list(form="declared_pure_operation",ports=op$ports),
        list(sl_edge("data",gk),sl_edge("data",dk)))
    for(v in p$inventory){
        k<-v$owner;edges<-list(sl_edge("template",v$definition))
        forms<-vapply(v$inputs,function(b)b$actual$source$form,character(1))
        if("context" %in% forms)edges<-c(edges,list(sl_edge("data",dk)))
        if("observed" %in% forms)edges<-c(edges,list(sl_edge("data",gk)))
        if(rc1&&"operation" %in% forms){
            owners<-lapply(v$inputs[forms=="operation"],function(b)b$actual$source$owner)
            tokens<-vapply(owners,sl_key_token,character(1))
            edges<-c(edges,lapply(unname(owners[!duplicated(tokens)]),function(k)sl_edge("data",k)))
        }
        tk<-lapply(v$targets,function(t)t$key)
        if(length(tk)){
            tk<-tk[!duplicated(vapply(tk,sl_key_token,character(1)))]
            # Target slots are a named map; registry dependencies are a sequence.
            edges<-c(edges,lapply(unname(tk),function(t)sl_edge("descriptive",t)))
        }
        payload<-list(definition=v$definition,inputs=v$inputs,targets=v$targets,
            locals=v$locals,local_order=as.list(names(v$locals)),ports=v$ports,
            failure_policy="pending",sharing_authorized=FALSE)
        if(m1){
            payload$procedure<-v$procedure
            payload$failure_policy<-v$procedure$witness$exact_zero_sd
        }
        put(k,payload,edges)
    }
    mt<-list()
    for(v in m$requests)if(v$form=="metric"){
        mk<-v$template_key
        mt[[sl_key_token(mk)]]<-list(key=mk,contract=v$template)
    }
    for(v in mt)put(v$key,v$contract)
    for(v in m$requests){
        k<-v$key
        edges<-if(v$form=="metric")list(sl_edge("template",v$template_key),
            sl_edge("data",v$producer),sl_edge("data",v$target))else if(v$form=="failure_rate")
            list(sl_edge("data",v$producer),sl_edge("data",v$target))else if(v$form=="inferential_metric")
            list(sl_edge("data",v$producer),sl_edge("descriptive",v$target))else
            lapply(if(v$form=="comparison")v$operands else list(v$operand),function(o)sl_edge("data",o))
        put(k,v,edges)
    }
    # Fixed replication syntax is recorded, not realized or inferred iid.
    # Retain unsupported policy explicitly rather than substitute a default.
    rx<-sl_reg_get(syntax,rk,"replication")$payload
    rb<-rx$body
    rn<-vapply(rb,function(a)if(is.null(a$name))""else a$name,character(1))
    fixed<-length(rb)==2L&&setequal(rn,c("seed","replicates"))&&
        all(vapply(rb,function(a)a$tag=="binding"&&is.null(a$type),logical(1)))
    replication<-list(policy="unresolved",syntax=rx,realization="pending")
    if(fixed){
        seed<-sl_f_integer(sl_f_literal(rb[[match("seed",rn)]]$expression),2147483647L,FALSE)
        count<-sl_f_integer(sl_f_literal(rb[[match("replicates",rn)]]$expression))
        replication<-list(policy="fixed",seed=seed,replicates=count,scope="per_scenario",
            dependence="pending_qualification",realization="pending")
    }
    put(rk,replication)
    put(sk,list(name=study,responsibilities=B),
        lapply(unlist(B,recursive=FALSE,use.names=FALSE),function(k)sl_edge("descriptive",k)))
    sl_reg_check(reg)
    # The selected registry is the sole normalized contract snapshot.
    # Source syntax and receipts are separate custody/evidence, not a second IR.
    ir<-list(v="0.1",s=sk,rho=reg,B=B)
    scenarios<-lapply(names(p$scenarios),function(sid){
        x<-p$scenarios[[sid]];y<-u$scenarios[[sid]]
        scenario<-list(id=sid,observed=y$observed,generator_inputs=y$generator_inputs,
            instances=x$instances,methods=x$methods,evaluations=m$scenarios[[sid]])
        if(rc1)scenario$operations<-y$operations
        scenario
    })
    names(scenarios)<-names(p$scenarios)
    # Verify referenced registered operations against the actual contract registry.
    for(b in q$reported_expression_candidates)for(o in b$operations)
        sl_reg_get(reg,sl_key("operation",sl_i3_path(o$form,o$id),o$revision),"operation")
    candidate<-list(schema=if(rc2)"SimLang-RC2-static-v1"else if(rc1)"SimLang-RC1-static-v1"else if(m2)"SimLang-M2-static-v1"else if(m1)"SimLang-M1-static-v1"else"SimLang-C1.6A-static-v0.1",status="normalized_scientific_candidate",
        authority=sl_c16c_authority(),
        ir=ir,source_custody=list(source_sha256=st$declaration$source_sha256,
            syntax_index=st$declaration$index,pending_requests=st$declaration$index$requests),
        scenarios=scenarios,computational=info$dependency$analysis,
        policy=info$policy,information_origins=info$information_origins,
        observation_boundaries=info$observation_boundaries,access=info$access,
        validation=list(requirements=q$requirements,mechanical_evidence=q$mechanical_evidence,
            reported_expression_candidates=q$reported_expression_candidates,
            inventory=q$inventory,preflight=q$preflight,full_gate=q$full_gate),
        limitations=list(if(m2)"bounded_bivariate_normal_structured_moments"else"scoped_inline_design_reusable_method_scalar_target_metric",
            "no_general_normalization","no_reference_admission","no_realization",
            "no_aggregation","no_execution","legacy_default_not_migrated"),
        scientific_admission=FALSE,authorization_granted=FALSE,
        runnable=FALSE,dispatch_authorized=FALSE)
    sl_c16c_boundary(candidate,m1=m1,m2=m2,rc1=rc1,rc2=rc2)
    candidate
}
sl_c16a_check <- function(candidate,source,profile,namespace,revision,study,max_rows=256L,m1=FALSE,m2=FALSE) {
    sl_c12a_need(identical(candidate,sl_c16a_elaborate(source,profile,namespace,revision,study,max_rows,m1=m1,m2=m2)),
        "IR_REPLAY","normalized candidate differs from source reconstruction")
    invisible(TRUE)
}
