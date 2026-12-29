# C1.5B: scoped declared-interface authorization using I3D. The I3E
# computational graph is not itself an access policy. Direct observed draws
# introduce an explicitly declared observation source, not raw parameter access.
sl_c15b_resolve <- function(source,profile,namespace,revision,study,max_rows=256L) {
    need<-sl_c12a_need
    q<-sl_c15a_resolve(source,profile,namespace,revision,study,max_rows)
    m<-q$elaboration;p<-m$ports;u<-p$inputs;d<-u$design;g<-u$generator_contract
    st<-u$structural;sk<-st$study;reg<-p$registry
    root<-Filter(function(r)identical(r$study,sk),st$declaration$roots)[[1L]]
    graph<-q$analysis$graph
    id<-function(k,...)sl_i3_path(sl_key_token(k),...)
    gk<-root$B$G[[1L]]
    sources<-list();consumers<-list();boundaries<-list()
    add_source<-function(n,class,truth=FALSE){
        need(n %in% names(graph$nodes),"INFORMATION_NODE","unknown source graph identity")
        sources[[n]]<<-sl_d_source(reg,sk,n,class,truth)
    }
    add_consumer<-function(k,role){consumers[[sl_key_token(k)]]<<-sl_d_consumer(reg,sk,k,role)}
    factorid<-function(n)id(d$owner,"factor",n)
    # The current target profile is literal or direct factor. Do not infer
    # general truth-bearing status for arbitrary mathematical target rules.
    truth<-unique(as.character(unlist(lapply(p$target_contracts,function(t)names(t$contract$context_schema)),use.names=FALSE)))
    public<-unlist(d$public_requested,use.names=FALSE)
    for(n in names(d$types))add_source(factorid(n),if(n %in% public)"public"else"generator_private",n %in% truth)
    for(n in names(g$draws))add_source(id(gk,"local",n),"generator_private")
    for(n in names(g$observed)){
        need(n %in% names(g$draws),"INFORMATION_OBSERVE_PROFILE","direct observed draw required")
        k<-id(gk,"observed",n)
        add_source(k,"observed")
        boundaries[[k]]<-list(draw=id(gk,"local",n),basis="explicit_observe_directive",
             scope="direct_draw_projection",raw_parameter_access=FALSE)
    }
    for(t in p$target_contracts)add_source(id(t$key,"target"),"evaluation_only",TRUE)
    add_consumer(gk,"generator")
    for(z in p$inventory)add_consumer(z$owner,"method")
    for(r in m$requests)add_consumer(r$key,"evaluation")
    policy<-sl_d_policy(reg,sk,unname(sources),unname(consumers))
    tokens<-lapply(sources,sl_d_source_token)
    # Only value/type/stochastic reads transmit information within an
    # interface. Roster validation and descriptive/identity edges do not
    # themselves read a value. Observation resets the declared access source,
    # while its raw computational ancestry is preserved in C1.5A.
    parents<-setNames(rep(list(character()),length(graph$nodes)),names(graph$nodes))
    for(e in graph$edges)if(e$relation %in% c("value","type","stochastic"))
        parents[[e$consumer]]<-union(parents[[e$consumer]],e$producer)
    origins<-list()
    for(n in unlist(q$analysis$order,use.names=FALSE)){
        inherited<-if(n %in% names(boundaries))character()else
            as.character(unlist(origins[parents[[n]]],use.names=FALSE))
        own<-if(n %in% names(tokens))tokens[[n]]else character()
        origins[[n]]<-sort(unique(c(inherited,own)),method="radix")
    }
    grant<-function(src,k,mode,reason){
        k0<-sl_i3_path(src,sl_key_token(k))
        if(!k0 %in% names(policy$grants))policy<<-sl_d_grant(policy,src,k,mode,reason)
    }
    # Scope grants to bound generator inputs and generator-local origins.
    # The generator may read its private scientific premises; that does not
    # authorize a method or an evaluator to read arbitrary private inputs.
    for(n in names(graph$nodes)){
        v<-graph$nodes[[n]]
        if(is.null(v$consumer)||sl_key_token(v$consumer)!=sl_key_token(gk))next
        for(t in origins[[n]]){
            a<-policy$sources[[t]]
            mode<-switch(a$class,public="public",generator_private="generator",observed="observed",NULL)
            if(!is.null(mode))grant(t,gk,mode,"source_bound_generator_contract")
        }
    }
    # Only the actual external input projection is a grant request. A
    # public derived factor cannot automatically release private ancestors.
    # A truth-bearing public factor is refused by the inherited I3D rule.
    for(z in p$inventory)for(n in names(z$inputs)){
        a<-z$inputs[[n]]$actual$source
        k<-if(a$form=="context")factorid(a$name)else if(a$form=="observed")id(gk,"observed",a$name)else NULL
        if(is.null(k))next
        t<-tokens[[k]]
        need(!is.null(t),"INFORMATION_SOURCE","unregistered actual source")
        mode<-if(a$form=="context")"public"else"observed"
        if(sl_d_grant_rule(policy$sources[[t]],policy$consumers[[sl_key_token(z$owner)]],mode))
            grant(t,z$owner,mode,if(mode=="public")"explicit_public_bound_input"else"explicit_observed_bound_input")
    }
    # Reference requests receive only their target and relevant context.
    # Method port/evaluation handoff needs separate scientific admission;
    # it is not a license to read method internals or source data.
    reference_nodes<-character()
    for(r in m$requests)if(r$form=="metric"){
        n<-id(r$key,"reference_request");reference_nodes<-c(reference_nodes,n)
        for(t in origins[[n]]){
            a<-policy$sources[[t]]
            mode<-switch(a$class,public="public",generator_private="reference",evaluation_only="reference",NULL)
            if(!is.null(mode))grant(t,r$key,mode,"explicit_reference_request")
        }
    }
    access<-list()
    for(n in names(graph$nodes)){
        v<-graph$nodes[[n]]
        if(is.null(v$consumer))next
        c0<-policy$consumers[[sl_key_token(v$consumer)]]
        if(c0$role=="evaluation"&&!n %in% reference_nodes){
            access[[n]]<-list(status="pending_scientific_port_admission",information=NULL,
                access=NULL,realized_value=NULL)
            next
        }
        src<-origins[[n]]
        if(!length(src)){
            access[[n]]<-list(status="no_external_information",information=NULL,access=NULL,realized_value=NULL)
            next
        }
        info<-sl_d_derive(policy,lapply(src,function(t)sl_d_information(policy,t)))
        a<-sl_d_access(policy,v$consumer,info)
        access[[n]]<-list(status=a$status,information=info,access=a,realized_value=NULL)
    }
    denied<-sort(as.character(names(Filter(function(z)z$status=="denied",access))),method="radix")
    list(schema="SimLang-C1.5B-information-policy-candidate-v0.1",dependency=q,
        policy=policy,source_nodes=tokens,observation_boundaries=boundaries,
        information_origins=origins,access=access,denied=as.list(denied),
        status=if(length(denied))"blocked_information_access"else"declared_interface_access_candidate",
        external_adapter_sandbox=FALSE,scientific_ir=FALSE,scientific_admission=FALSE,
        authorization_granted=FALSE,sharing_authorized=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c15b_check <- function(candidate,source,profile,namespace,revision,study,max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c15b_resolve(source,profile,namespace,revision,study,max_rows)),
        "INFORMATION_REPLAY","information policy differs from source reconstruction")
    invisible(TRUE)
}
