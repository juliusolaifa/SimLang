# C1.5C: source-bound obligation inventory and I3E gate. Mechanical
# evidence concerns the checked contract only; no runtime or truth admission.
sl_c15c_resolve <- function(source,profile,namespace,revision,study,max_rows=256L,m1=FALSE,m2=FALSE,rc1=FALSE,rc2=FALSE,evaluation_profile=NULL) {
    q<-sl_c15b_resolve(source,profile,namespace,revision,study,max_rows,m1=m1,m2=m2,rc1=rc1,rc2=rc2,evaluation_profile=evaluation_profile)
    m<-q$dependency$elaboration;p<-m$ports;u<-p$inputs;g<-u$generator_contract
    sk<-u$structural$study;scope<-sl_key_token(sk)
    root<-Filter(function(r)identical(r$study,sk),u$structural$declaration$roots)[[1L]]
    graph<-q$dependency$analysis$graph
    requirements<-list();evidence<-list();reported<-list();inventory<-list()
    put<-function(id,k,predicate,dimension,stage,status=NULL,basis="mechanical"){
        r<-sl_e_requirement(id,scope,k,predicate,dimension,stage,list("execution_readiness"),
            bases=list(basis))
        requirements[[length(requirements)+1L]]<<-r
        if(!is.null(status))evidence[[length(evidence)+1L]]<<-sl_e_evidence(
            sl_i3_path(id,"source_reconstruction"),r,stage,basis,"predicate",status,
            u$structural$declaration$source_sha256,admitted=TRUE)
    }
    expr<-function(x,k,occurrence,stage){
        bridge<-sl_e_import_expression(x,scope,k,occurrence,stage,
            list("execution_readiness"),list("mechanical","analytical","declared_assumption","qualified_capability"))
        requirements<<-c(requirements,bridge$requirements)
        reported[[occurrence]]<<-bridge
    }
    id<-function(k,...)sl_i3_path(sl_key_token(k),...)
    put(id(sk,"structure"),sk,list(check="source_bound_contract_graph"),"structure","declaration","satisfied")
    put(id(sk,"nonempty_roster"),sk,list(check="nonempty_selected_design"),"structure","scenario",
        if(length(u$design$assignments))"satisfied"else"violated")
    for(n in names(q$access)){
        a<-q$access[[n]];k<-graph$nodes[[n]]$contract
        # Interface access is checked mechanically; realized port admission
        # is a different obligation, not a successful source access receipt.
        if(a$status=="pending_scientific_port_admission")
            put(sl_i3_path(n,"port_admission"),k,list(check="scientific_operand_admission"),"evidence","evaluation")
        else put(sl_i3_path(n,"interface_access"),k,list(check="declared_interface_access"),
            "typing_access","scenario",if(a$status %in% c("authorized","no_external_information"))"satisfied"else"violated")
    }
    gk<-root$B$G[[1L]]
    for(n in names(g$entries)){
        a<-g$entries[[n]]
        if(a$form=="alias"){
            expr(a$expression$contract,gk,id(gk,"alias",n),"post_realization")
            put(id(gk,"alias_annotation",n),gk,list(check="generator_alias_annotation",annotation=a$annotation),
                "typing_access","preflight")
        }else{
            z<-g$draws[[n]]
            expr(z$law$contract,gk,id(gk,"law",n),"preflight")
            if(!is.null(z$count))expr(z$count$contract,gk,id(gk,"count",n),"preflight")
            put(id(gk,"sampler",n),gk,list(check="qualified_law_realization"),"execution_capability","preflight")
        }
    }
    # Declaration-only types are retained as inventory, not misrepresented
    # as failed concrete scenario bindings. Per-scenario checks below are exact.
    inventory<-list(generator_inputs=u$inventory$generator_inputs,method_inputs=u$inventory$method_inputs,
        observed=u$inventory$observed,design_restrictions=u$design$composition$source_contract$restriction_contracts)
    input_checks<-function(inputs,k,sid){
        for(n in names(inputs)){
            b<-inputs[[n]]
            put(id(k,"input_type",sid,n),k,list(check="conditional_input_compatibility",scenario=sid,
                expected=b$expected,actual=b$actual$type),"typing_access","scenario",b$status)
        }
    }
    for(sid in names(u$scenarios)){
        z<-u$scenarios[[sid]]
        input_checks(z$generator_inputs,gk,sid)
        for(n in names(z$observed)){
            t<-z$observed[[n]]$type
            ds<-vapply(t$dimensions,function(x)x$status,character(1))
            status<-if(any(ds=="violated"))"violated"else if(all(ds=="satisfied"))"satisfied"else"unresolved"
            put(id(gk,"observation_shape",sid,n),gk,list(check="conditional_observation_shape",scenario=sid,
                type=t),"typing_access","scenario",status)
        }
        if(rc1)for(op in z$operations)for(n in names(op$ports))
            expr(op$ports[[n]]$contract,op$owner,id(op$owner,"shared_port",sid,n),"post_realization")
        for(method in p$scenarios[[sid]]$methods){
            k<-method$owner
            input_checks(method$inputs,k,sid)
            for(n in names(method$locals)){
                a<-method$locals[[n]]
                expr(a$expression$contract,k,id(k,"local",sid,n),"post_realization")
                # An inferred annotation is a type candidate, not evidence
                # that a runtime value belongs to that type.
                put(id(k,"local_annotation",sid,n),k,list(check="local_value_membership",annotation=a$annotation),
                    "mathematical_assumption","post_realization")
            }
            for(n in names(method$ports)){
                a<-method$ports[[n]]
                expr(a$expression$contract,k,id(k,"port",sid,n),"post_realization")
                put(id(k,"realized_port",sid,n),k,list(check="realized_port_validity"),"evidence","post_realization")
            }
        }
    }
    # Keep inventory expression checks even when there are no selected scenarios.
    if(!length(u$scenarios))for(method in p$inventory){
        k<-method$owner
        for(n in names(method$locals))expr(method$locals[[n]]$expression$contract,k,id(k,"inventory_local",n),"post_realization")
        for(n in names(method$ports))expr(method$ports[[n]]$expression$contract,k,id(k,"inventory_port",n),"post_realization")
    }
    for(r in m$requests){
        if(r$form=="metric"){
            for(n in c("reference_admission","replication_contract","complete_eligible_cohort","qualified_reduction"))
                put(id(r$key,n),r$key,list(check=n),"evidence","evaluation")
        }else if(r$form=="failure_rate"){
            for(n in r$conditions)put(id(r$key,n),r$key,list(check=n),"evidence","evaluation")
        }else for(n in unlist(r$conditions,use.names=FALSE))
            put(id(r$key,"uncertainty",n),r$key,list(check=n),"mathematical_assumption","evaluation")
    }
    put(id(sk,"serial_execution"),sk,list(check="qualified_scientific_execution_path"),"execution_capability","preflight")
    # No handler is registered by this increment. Future requirements cannot
    # be declared safely deferred just because they are scheduled later.
    pre<-sl_e_gate(scope,"execution_readiness","preflight",requirements,evidence)
    full<-sl_e_gate(scope,"execution_readiness","report_policy",requirements,evidence)
    list(schema="SimLang-C1.5C-validation-candidate-v0.1",information=q,inventory=inventory,
        requirements=requirements,mechanical_evidence=evidence,reported_expression_candidates=reported,
        preflight=pre,full_gate=full,scientific_ir=FALSE,scientific_admission=FALSE,
        authorization_granted=FALSE,sharing_authorized=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c15c_check <- function(candidate,source,profile,namespace,revision,study,max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c15c_resolve(source,profile,namespace,revision,study,max_rows)),
        "VALIDATION_REPLAY","validation candidate differs from source reconstruction")
    invisible(TRUE)
}
