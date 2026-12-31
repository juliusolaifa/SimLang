# C1.5A: source-derived structural computational DAG, using I3E.
# Computational ancestry is not information provenance across a declared
# observation boundary; explicit source/consumer authorization follows.
sl_c15a_resolve <- function(source,profile,namespace,revision,study,max_rows=256L,confidence_metadata=NULL,m1=FALSE,m2=FALSE,rc1=FALSE,rc2=FALSE,evaluation_profile=NULL) {
    need<-sl_c12a_need
    q<-sl_c14d_resolve(source,profile,namespace,revision,study,max_rows,confidence_metadata,m1=m1,m2=m2,rc1=rc1,rc2=rc2,evaluation_profile=evaluation_profile)
    p<-q$ports;u<-p$inputs;d<-u$design;g<-u$generator_contract
    st<-u$structural;sk<-st$study
    root<-Filter(function(r)identical(r$study,sk),st$declaration$roots)[[1L]]
    need(identical(d$composition$form,"literal_or_dependent"),
        "DEPENDENCY_DESIGN_PROFILE","inline finite design graph required; composed design ancestry pending")
    nodes<-list();edges<-list()
    id<-function(k,...)sl_i3_path(sl_key_token(k),...)
    node<-function(n,k,stage,frequency,effect="pure",consumer=NULL){
        need(!n %in% names(nodes),"DEPENDENCY_NODE","duplicate source graph identity")
        nodes[[n]]<<-sl_e_node(n,stage,frequency,effect,consumer=consumer,
            obligations=list("scientific_readiness_pending"),contract=k)
        n
    }
    edge<-function(a,b,relation){
        z<-sl_e_edge(a,b,relation)
        edges[[sl_i3_path(a,b,relation)]]<<-z
    }
    read_names<-function(r)unique(vapply(r$references,function(z)z$path[[1L]],character(1)))
    factor_id<-function(n)id(d$owner,"factor",n)
    for(n in names(d$types))node(factor_id(n),d$owner,"scenario","scenario")
    dc<-d$composition$source_contract
    for(n in names(dc$dependencies))for(m in dc$dependencies[[n]])edge(factor_id(n),factor_id(m),"value")
    roster<-node(id(d$owner,"selection"),d$owner,"scenario","scenario")
    for(n in names(d$types))edge(roster,factor_id(n),"value")
    # The design candidate retains the restriction syntax and selection ledger.
    # The roster depends conservatively on all factors, not on an invented
    # factor-to-factor edge induced by a predicate.
    gk<-root$B$G[[1L]]
    gi<-Filter(function(v)v$kind=="generator",st$invocations)
    ginput<-function(n)id(gk,"input",n)
    glocal<-function(n)id(gk,"local",n)
    obsid<-function(n)id(gk,"observed",n)
    definition<-function(k){
        n<-id(k,"definition")
        if(!n %in% names(nodes))node(n,k,"declaration","constant")
        n
    }
    gdef<-if(length(gi))definition(gi[[1L]]$definition)else NULL
    for(n in names(g$inputs)){
        a<-node(ginput(n),gk,"scenario","scenario",consumer=gk)
        if(!is.null(gdef))edge(a,gdef,"template")
        if(length(gi)){
            v<-u$inventory$generator_inputs[[n]]$actual$source
            if(v$form=="context")edge(a,factor_id(v$name),"value")
        }else edge(a,factor_id(n),"value")
        edge(a,roster,"validation")
    }
    gref<-function(n)if(n %in% names(g$inputs))ginput(n)else glocal(n)
    for(n in names(g$entries)){
        x<-g$entries[[n]];draw<-g$draws[[n]]
        a<-node(glocal(n),gk,"post_realization","replicate",
            if(x$form=="draw")"stochastic"else"pure",gk)
        if(!is.null(gdef))edge(a,gdef,"template")
        edge(a,roster,"validation")
        if(x$form=="alias"){
            for(m in read_names(x$expression$references))edge(a,gref(m),"value")
        }else{
            for(m in read_names(draw$law$references))edge(a,gref(m),"stochastic")
            if(!is.null(draw$count))for(m in read_names(draw$count$references)){
                edge(a,gref(m),"stochastic")
                edge(a,gref(m),"type")
            }
            for(m in draw$parents)edge(a,glocal(m),"stochastic")
        }
    }
    for(n in names(g$observed)){
        a<-node(obsid(n),gk,"post_realization","replicate",consumer=gk)
        edge(a,gref(n),"value")
    }
    targetid<-function(k)id(k,"target")
    for(z in p$target_contracts){
        a<-node(targetid(z$key),z$key,"scenario","scenario")
        edge(a,roster,"validation")
        for(n in names(z$contract$context_schema))edge(a,factor_id(n),"value")
    }
    portid<-function(k,n)id(k,"port",n)
    if(rc1)for(op in u$inventory$operations){
        k<-op$owner
        for(n in names(op$ports)){
            a<-node(portid(k,n),k,"post_realization","replicate",consumer=k)
            for(ref in op$ports[[n]]$inputs){
                if(ref$form=="observed")edge(a,obsid(ref$name),"value")
                else edge(a,factor_id(ref$name),"value")
            }
        }
    }
    for(m in p$inventory){
        k<-m$owner;md<-definition(m$definition)
        inputid<-function(n)id(k,"input",n)
        for(n in names(m$inputs)){
            b<-m$inputs[[n]];a<-node(inputid(n),k,"post_realization","replicate",consumer=k)
            edge(a,md,"template")
            v<-b$actual$source
            if(v$form=="context")edge(a,factor_id(v$name),"value")
            if(v$form=="observed")edge(a,obsid(v$name),"value")
            if(v$form=="operation")edge(a,portid(v$owner,v$name),"value")
            for(t in sl_b_dim_names(b$formal$type))edge(a,inputid(t),"type")
        }
        for(n in names(m$locals)){
            z<-m$locals[[n]];a<-node(id(k,"local",n),k,"post_realization","replicate",consumer=k)
            edge(a,md,"template")
            if(!is.null(z$guard))edge(a,inputid(z$guard$formal),"validation")
            if(isTRUE(z$adapter$inference))edge(a,inputid(z$adapter$selector),"validation")
            for(r in z$expression$references$references)edge(a,r$producer,r$relation)
        }
        for(n in names(m$ports)){
            z<-m$ports[[n]];a<-node(portid(k,n),k,"post_realization","replicate",consumer=k)
            edge(a,md,"template")
            edge(a,targetid(z$target),"identity")
            if(!is.null(z$guard))edge(a,inputid(z$guard$formal),"validation")
            for(r in z$expression$references$references)edge(a,r$producer,r$relation)
        }
    }
    evid<-function(k)id(k,"evaluation")
    for(r in q$requests){
        k<-r$key;a<-node(evid(k),k,"evaluation","evaluation",consumer=k)
        if(r$form=="uncertainty")edge(a,evid(r$operand),"value")
        else if(r$form=="failure_rate")edge(a,portid(r$producer,r$output),"value")
        else if(r$form=="inferential_metric"){
            edge(a,portid(r$producer,r$output),"value")
            if(!is.null(r$reference_target)){
                ref<-node(id(k,"reference_request"),k,"evaluation","evaluation",consumer=k)
                edge(ref,targetid(r$reference_target),"value")
                edge(a,ref,"value")
            }
        }
        else if(r$form=="comparison")for(o in r$operands)edge(a,evid(o),"value")
        else{
            md<-definition(r$template_key)
            ref<-node(id(k,"reference_request"),k,"evaluation","evaluation",consumer=k)
            edge(ref,targetid(r$reference_target),"value")
            edge(a,md,"template")
            edge(a,targetid(r$target),"identity")
            edge(a,portid(r$producer,r$output),"value")
            edge(a,ref,"value")
        }
    }
    graph<-sl_e_graph(sl_key_token(sk),unname(nodes),unname(edges))
    analysis<-sl_e_analyze(graph)
    list(schema="SimLang-C1.5A-dependency-candidate-v0.1",elaboration=q,analysis=analysis,
        authorization_status="pending_source_consumer_policy",
        information_provenance_status="not_derived_from_computational_ancestry",
        scientific_ir=FALSE,scientific_admission=FALSE,authorization_granted=FALSE,
        sharing_authorized=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c15a_check <- function(candidate,source,profile,namespace,revision,study,max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c15a_resolve(source,profile,namespace,revision,study,max_rows)),
        "DEPENDENCY_REPLAY","dependency candidate differs from source reconstruction")
    invisible(TRUE)
}
