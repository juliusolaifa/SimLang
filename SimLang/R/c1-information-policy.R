# C1.5B: scoped declared-interface authorization using I3D. The I3E
# computational graph is not itself an access policy. Direct observed draws
# introduce an explicitly declared observation source, not raw parameter access.
sl_c15b_resolve <- function(source,profile,namespace,revision,study,max_rows=256L,confidence_metadata=NULL,m1=FALSE,m2=FALSE,rc1=FALSE,rc2=FALSE,evaluation_profile=NULL) {
    need<-sl_c12a_need
    q<-sl_c15a_resolve(source,profile,namespace,revision,study,max_rows,confidence_metadata,m1=m1,m2=m2,rc1=rc1,rc2=rc2,evaluation_profile=evaluation_profile)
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
    # Dependent target identity retains shape premises. Only a verified
    # elementwise constructor can establish that a premise affects shape alone.
    truth<-unique(as.character(unlist(lapply(p$target_contracts,function(t)
        setdiff(names(t$contract$context_schema),unlist(t$contract$shape_only_context,use.names=FALSE))),
        use.names=FALSE)))
    public<-unlist(d$public_requested,use.names=FALSE)
    for(n in names(d$types))add_source(factorid(n),if(n %in% public)"public"else"generator_private",n %in% truth)
    for(n in names(g$draws))add_source(id(gk,"local",n),"generator_private")
    for(n in names(g$observed)){
        fixed<-!n %in% names(g$draws)
        need(!fixed||identical(g$entries[[n]]$form,"alias")&&
            sl_f_call(g$entries[[n]]$syntax$expression,"repeat_blocks",3L)&&
            !length(g$entries[[n]]$parents)&&all(vapply(g$entries[[n]]$expression$references$references,
                function(r)r$path[[1L]] %in% setdiff(public,truth),logical(1))),
            "INFORMATION_OBSERVE_PROFILE","direct draw or verified fixed public projection required")
        k<-id(gk,"observed",n)
        add_source(k,"observed")
        boundaries[[k]]<-list(draw=id(gk,"local",n),basis="explicit_observe_directive",
             scope=if(fixed)"fixed_public_projection"else"direct_draw_projection",raw_parameter_access=FALSE)
    }
    for(t in p$target_contracts)add_source(id(t$key,"target"),"evaluation_only",TRUE)
    add_consumer(gk,"generator")
    for(z in p$inventory)add_consumer(z$owner,"method")
    if(rc1)for(z in u$inventory$operations)add_consumer(z$owner,"method")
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
    if(rc1)for(n in names(graph$nodes)){
        v<-graph$nodes[[n]]
        if(is.null(v$consumer))next
        k<-v$consumer
        is_shared<-identical(k$kind,"operation") ||
            (identical(k$kind,"method") && any(vapply(parents[[n]],function(a)
                identical(graph$nodes[[a]]$contract$kind,"operation"),logical(1))))
        if(!is_shared)next
        for(t in origins[[n]]){
            mode<-policy$sources[[t]]$class
            if(mode %in% c("public","observed") &&
                sl_d_grant_rule(policy$sources[[t]],policy$consumers[[sl_key_token(k)]],mode))
                grant(t,k,mode,"explicit_shared_port_public_or_observed_operand")
        }
    }
    # Reference requests receive only their target and relevant context.
    # Method port/evaluation handoff needs separate scientific admission;
    # it is not a license to read method internals or source data.
    reference_nodes<-character()
    for(r in m$requests)if(r$form=="metric"||
        r$form=="inferential_metric"&&!is.null(r$reference_target)){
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

# C7.6E2A: explicit positive oracle capability for direct truth-bearing
# scalar context actuals of a reusable method. The original ordinary
# source-bound policy is reconstructed unchanged. The oracle regime has
# a distinct identity and cannot authorize execution or external adapters.
# No native shorthand is defined by the adopted Book II grammar.
sl_c7_oracle_policy_local <- function(source,profile,namespace,revision,study,grants,max_rows=256L){
    need<-sl_c12a_need
    base<-sl_c15b_resolve(source,profile,namespace,revision,study,max_rows)
    need(is.list(grants)&&is.null(names(grants))&&length(grants)>0L,
        'ORACLE_CONTRACT','explicit nonempty list of method-input oracle grants required')
    q<-base$dependency$elaboration;p<-base$policy;ports<-q$ports
    design<-ports$inputs$design
    graph<-base$dependency$analysis$graph
    node_id<-function(k,...)sl_i3_path(sl_key_token(k),...)
    records<-list();allowed<-list()
    for(g in grants){
        need(is.list(g)&&identical(names(g),c('method','input','source','reason')),
            'ORACLE_CONTRACT','exact method key, input name, source node and scientific reason required')
        # Registry and policy/graph maps may differ in field order.
        # Validate the complete key and normalize with the original registry
        # constructor before comparison and retention. No partial match.
        g$method<-sl_key_check(g$method)
        k<-sl_key_token(g$method);sl_i3_id(g$input);sl_i3_id(g$source);sl_i3_id(g$reason)
        need(k %in% names(p$consumers)&&identical(sl_key_check(p$consumers[[k]]$key),g$method)&&
            identical(p$consumers[[k]]$role,'method'),
            'ORACLE_CONSUMER','exact registered method invocation required')
        hits<-Filter(function(z)identical(sl_key_check(z$owner),g$method),ports$inventory)
        need(length(hits)==1L,'ORACLE_CONSUMER','one selected method invocation required')
        m<-hits[[1L]];input<-m$inputs[[g$input]]
        need(!is.null(input)&&identical(input$actual$source$form,'context')&&
            sl_c12b_scalar(input$actual$type)&&sl_c12b_scalar(input$expected),
            'ORACLE_INPUT','explicit direct scalar context actual required')
        n<-node_id(g$method,'input',g$input)
        src<-node_id(design$owner,'factor',input$actual$source$name)
        need(identical(src,g$source)&&src %in% names(base$source_nodes),
            'ORACLE_SOURCE','grant must match bound source graph identity')
        t<-base$source_nodes[[src]];a<-p$sources[[t]]
        need(identical(a$class,'public')&&isTRUE(a$truth_bearing)&&
            identical(base$information_origins[[n]],t)&&
            identical(base$access[[n]]$status,'denied'),
            'ORACLE_SOURCE','direct public-requested truth-bearing source with no additional ancestry required')
        need(!n %in% names(records),'ORACLE_DUPLICATE','duplicate method-input grant')
        records[[n]]<-list(method=g$method,input=g$input,source=src,source_token=t,reason=g$reason)
        pair<-sl_i3_path(t,k)
        # I3D grants are source-consumer scoped. Multiple explicitly
        # enumerated ports may share a grant, but never widen it silently.
        if(!pair %in% names(allowed))allowed[[pair]]<-list(source=t,consumer=g$method,reason=g$reason,inputs=list(n))
        else{
            need(identical(allowed[[pair]]$reason,g$reason),'ORACLE_CONTRACT','same source-consumer grant requires one scientific reason')
            allowed[[pair]]$inputs<-c(allowed[[pair]]$inputs,list(n))
        }
    }
    records<-records[sort(names(records),method='radix')]
    allowed<-allowed[sort(names(allowed),method='radix')]
    for(a in allowed){
        k<-sl_key_token(a$consumer)
        m<-Filter(function(z)identical(sl_key_check(z$owner),sl_key_check(a$consumer)),ports$inventory)[[1L]]
        for(n in names(m$inputs)){
            key<-node_id(a$consumer,'input',n)
            if(a$source %in% base$information_origins[[key]])
                need(key %in% names(records)&&identical(records[[key]]$source_token,a$source),
                    'ORACLE_SCOPE','unlisted input would inherit oracle access; enumerate direct inputs or refuse')
        }
        p<-sl_d_grant(p,a$source,a$consumer,'oracle',a$reason)
    }
    access<-base$access
    for(n in names(access)){
        v<-graph$nodes[[n]]
        if(is.null(v$consumer)||is.null(access[[n]]$information))next
        if(!any(vapply(allowed,function(a)identical(sl_key_check(a$consumer),sl_key_check(v$consumer)),logical(1))))next
        z<-sl_d_access(p,v$consumer,access[[n]]$information)
        access[[n]]<-list(status=z$status,information=access[[n]]$information,access=z,realized_value=NULL)
    }
    for(n in names(records))need(identical(access[[n]]$status,'authorized')&&isTRUE(access[[n]]$access$oracle),
        'ORACLE_ACCESS','explicit input must receive positive oracle disposition')
    denied<-sort(as.character(names(Filter(function(z)z$status=='denied',access))),method='radix')
    method_tokens<-sort(unique(vapply(records,function(r)sl_key_token(r$method),character(1))),method='radix')
    regimes<-setNames(lapply(method_tokens,function(k){
        g<-Filter(function(r)identical(sl_key_token(r$method),k),records)
        identity<-list(schema='SimLang-C7-oracle-method-regime-v0.1',method=p$consumers[[k]]$key,
            source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),grants=g)
        list(identity=identity,regime_id=sl_w1e4_hash(identity),ordinary_method_equivalent=FALSE)
    }),method_tokens)
    identity<-list(schema='SimLang-C7-explicit-oracle-policy-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        software_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        study=p$study,ordinary_policy_sha256=sl_w1e4_hash(base$policy),grants=records,
        policy_sha256=sl_w1e4_hash(p),regimes=regimes,access_sha256=sl_w1e4_hash(access))
    list(identity=identity,capability_id=sl_w1e4_hash(identity),ordinary=base,policy=p,access=access,
        denied=as.list(denied),status=if(length(denied))'blocked_information_access'else'conditional_oracle_interface_authorized',
        scope='declared_direct_scalar_oracle_inputs_only',external_adapter_sandbox=FALSE,
        scientific_ir=FALSE,scientific_admission=FALSE,authorization_granted=FALSE,
        sharing_authorized=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_oracle_policy_check_local <- function(candidate,source,profile,namespace,revision,study,grants,max_rows=256L){
    sl_c12a_need(identical(candidate,sl_c7_oracle_policy_local(source,profile,namespace,revision,study,grants,max_rows)),
        'INFORMATION_REPLAY','exact source-bound oracle regime reconstruction required')
    invisible(TRUE)
}

# C7.6E2B: known-by-design is an explicit nontruth scientific premise.
# In the current source profile the original direct public scalar actual
# must already be authorized. Add a registered premise to provenance;
# never replace its original source or declassify a private ancestor.
sl_c7_known_policy_local <- function(source,profile,namespace,revision,study,grants,max_rows=256L){
    need<-sl_c12a_need
    base<-sl_c15b_resolve(source,profile,namespace,revision,study,max_rows)
    need(is.list(grants)&&is.null(names(grants))&&length(grants)>0L,
        'KNOWN_CONTRACT','explicit nonempty list of known parameter premises required')
    q<-base$dependency$elaboration;ports<-q$ports;reg<-ports$registry
    d<-ports$inputs$design;p0<-base$policy;graph<-base$dependency$analysis$graph
    node_id<-function(k,...)sl_i3_path(sl_key_token(k),...)
    records<-list();added<-list()
    for(g in grants){
        need(is.list(g)&&identical(names(g),c('method','input','source','reason')),
            'KNOWN_CONTRACT','exact method key, input, source node and scientific reason required')
        g$method<-sl_key_check(g$method);k<-sl_key_token(g$method)
        sl_i3_id(g$input);sl_i3_id(g$source);sl_i3_id(g$reason)
        need(k %in% names(p0$consumers)&&identical(sl_key_check(p0$consumers[[k]]$key),g$method)&&
            identical(p0$consumers[[k]]$role,'method'),'KNOWN_CONSUMER','exact method invocation required')
        m<-Filter(function(z)identical(sl_key_check(z$owner),g$method),ports$inventory)
        need(length(m)==1L,'KNOWN_CONSUMER','one registered method required')
        input<-m[[1L]]$inputs[[g$input]]
        need(!is.null(input)&&identical(input$actual$source$form,'context')&&
            sl_c12b_scalar(input$actual$type)&&sl_c12b_scalar(input$expected),
            'KNOWN_INPUT','direct scalar context actual required; target identity is not a value')
        n<-node_id(g$method,'input',g$input)
        src<-node_id(d$owner,'factor',input$actual$source$name)
        need(identical(src,g$source)&&src %in% names(base$source_nodes),
            'KNOWN_SOURCE','exact bound factor source required')
        t<-base$source_nodes[[src]];a<-p0$sources[[t]]
        need(identical(a$class,'public')&&!isTRUE(a$truth_bearing)&&
            identical(base$information_origins[[n]],t)&&identical(base$access[[n]]$status,'authorized'),
            'KNOWN_SOURCE','already authorized direct nontruth public source without private ancestry required')
        need(!n %in% names(records),'KNOWN_DUPLICATE','duplicate explicit known premise')
        # A port-specific premise supplements rather than replaces the
        # source token. Its identity binds the original factor and method.
        sid<-sl_i3_path(n,'known_by_design',src)
        premise<-sl_d_source(reg,p0$study,sid,'known_parameter',FALSE)
        pt<-sl_d_source_token(premise)
        need(!pt %in% c(names(p0$sources),names(added)),'KNOWN_IDENTITY','distinct premise identity required')
        added[[pt]]<-premise
        records[[n]]<-list(method=g$method,input=g$input,source=src,source_token=t,
            premise_token=pt,reason=g$reason)
    }
    records<-records[sort(names(records),method='radix')]
    p<-sl_d_policy(reg,p0$study,c(unname(p0$sources),unname(added)),unname(p0$consumers))
    for(g in p0$grants)p<-sl_d_grant(p,g$source,g$consumer,g$mode,g$reason)
    for(g in records)p<-sl_d_grant(p,g$premise_token,g$method,'known_by_design',g$reason)
    # Reuse the inherited dependency graph. Additional premise provenance
    # follows only value/type/stochastic reads in its own method interface.
    parents<-setNames(rep(list(character()),length(graph$nodes)),names(graph$nodes))
    for(e in graph$edges)if(e$relation %in% c('value','type','stochastic'))
        parents[[e$consumer]]<-union(parents[[e$consumer]],e$producer)
    extra<-list();access<-base$access;origins<-base$information_origins
    for(n in unlist(base$dependency$analysis$order,use.names=FALSE)){
        v<-graph$nodes[[n]]
        if(is.null(v$consumer)||!identical(p$consumers[[sl_key_token(v$consumer)]]$role,'method'))next
        a<-as.character(unlist(extra[parents[[n]]],use.names=FALSE))
        if(n %in% names(records))a<-c(a,records[[n]]$premise_token)
        a<-sort(unique(a),method='radix')
        extra[[n]]<-a
        if(!length(a))next
        src<-sort(unique(c(origins[[n]],a)),method='radix');origins[[n]]<-src
        info<-sl_d_derive(p,lapply(src,function(t)sl_d_information(p,t)))
        z<-sl_d_access(p,v$consumer,info)
        need(identical(z$status,base$access[[n]]$status)&&!isTRUE(z$oracle),
            'KNOWN_SCOPE','known premise cannot broaden original access or become oracle')
        access[[n]]<-list(status=z$status,information=info,access=z,realized_value=NULL)
    }
    for(n in names(records)){
        a<-access[[n]]$access
        need(identical(a$status,'authorized')&&!a$oracle&&
            any(vapply(a$requirements,function(r)identical(r$source,records[[n]]$premise_token)&&
                identical(r$mode,'known_by_design'),logical(1))),
            'KNOWN_ACCESS','explicit known premise must be independently authorized')
    }
    keys<-sort(unique(vapply(records,function(g)sl_key_token(g$method),character(1))),method='radix')
    regimes<-setNames(lapply(keys,function(k){
        z<-list(schema='SimLang-C7-known-method-regime-v0.1',method=p$consumers[[k]]$key,
            source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
            premises=Filter(function(g)identical(sl_key_token(g$method),k),records))
        list(identity=z,regime_id=sl_w1e4_hash(z),oracle=FALSE,ordinary_equivalence_established=FALSE)
    }),keys)
    identity<-list(schema='SimLang-C7-known-information-v0.1',study=p$study,
        source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        software_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        ordinary_policy_sha256=sl_w1e4_hash(p0),premises=records,regimes=regimes,
        policy_sha256=sl_w1e4_hash(p),access_sha256=sl_w1e4_hash(access))
    list(identity=identity,capability_id=sl_w1e4_hash(identity),ordinary=base,policy=p,
        information_origins=origins,access=access,denied=base$denied,
        status=if(length(base$denied))'blocked_information_access'else'conditional_known_interface_authorized',
        scope='declared_direct_nontruth_known_parameter_premises_only',external_adapter_sandbox=FALSE,
        scientific_ir=FALSE,scientific_admission=FALSE,authorization_granted=FALSE,
        sharing_authorized=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_known_policy_check_local <- function(candidate,source,profile,namespace,revision,study,grants,max_rows=256L){
    sl_c12a_need(identical(candidate,sl_c7_known_policy_local(source,profile,namespace,revision,study,grants,max_rows)),
        'INFORMATION_REPLAY','exact known-parameter regime reconstruction required')
    invisible(TRUE)
}

# C7.6E2C: composition of qualified direct-input capabilities over
# one exact ordinary policy. Reuse I3D grants and access checks; no
# new source class, release rule, numerical target read or dispatcher.
sl_c7_information_policy_local <- function(source,profile,namespace,revision,study,
        oracle_grants=list(),known_grants=list(),max_rows=256L,confidence_metadata=NULL){
    need<-sl_c12a_need
    need(is.list(oracle_grants)&&is.null(names(oracle_grants))&&
        is.list(known_grants)&&is.null(names(known_grants)),
        'INFORMATION_CONTRACT','explicit capability grant sequences required')
    need(is.null(confidence_metadata)||(!length(oracle_grants)&&!length(known_grants)),
        'INFORMATION_CONTRACT','confidence profile currently supports ordinary information only')
    o<-if(length(oracle_grants))sl_c7_oracle_policy_local(source,profile,namespace,revision,study,oracle_grants,max_rows)else NULL
    k<-if(length(known_grants))sl_c7_known_policy_local(source,profile,namespace,revision,study,known_grants,max_rows)else NULL
    base<-if(!is.null(o))o$ordinary else if(!is.null(k))k$ordinary else sl_c15b_resolve(source,profile,namespace,revision,study,max_rows,confidence_metadata)
    if(!is.null(k))need(identical(k$ordinary,base),'INFORMATION_SCOPE','identical reconstructed ordinary policy required')
    p<-if(is.null(k))base$policy else k$policy
    if(!is.null(o)){
        need(identical(o$policy$sources,base$policy$sources)&&identical(o$policy$consumers,base$policy$consumers)&&
            identical(o$policy$grants[names(base$policy$grants)],base$policy$grants),
            'INFORMATION_SCOPE','oracle delta cannot replace ordinary source, consumer or grant')
        delta<-o$policy$grants[setdiff(names(o$policy$grants),names(base$policy$grants))]
        for(g in delta){
            need(identical(g$mode,'oracle'),'INFORMATION_SCOPE','only verified oracle grants may extend policy')
            p<-sl_d_grant(p,g$source,g$consumer,g$mode,g$reason)
        }
    }
    origins<-if(is.null(k))base$information_origins else k$information_origins
    access<-if(is.null(k))base$access else k$access
    expected<-if(is.null(o))base$access else o$access
    graph<-base$dependency$analysis$graph
    for(n in names(access)){
        v<-graph$nodes[[n]]
        if(is.null(v$consumer)||is.null(access[[n]]$information))next
        if(!identical(p$consumers[[sl_key_token(v$consumer)]]$role,'method')){
            need(identical(access[[n]],base$access[[n]]),'INFORMATION_SCOPE','nonmethod boundary must remain unchanged')
            next
        }
        a<-sl_d_access(p,v$consumer,access[[n]]$information)
        need(identical(a$status,expected[[n]]$status)&&identical(a$oracle,expected[[n]]$access$oracle),
            'INFORMATION_SCOPE','composition cannot widen the verified oracle authorization profile')
        access[[n]]<-list(status=a$status,information=access[[n]]$information,access=a,realized_value=NULL)
    }
    denied<-sort(as.character(names(Filter(function(a)a$status=='denied',access))),method='radix')
    or<-if(is.null(o))list()else o$identity$regimes
    kn<-if(is.null(k))list()else k$identity$regimes
    keys<-sort(union(as.character(names(or)),as.character(names(kn))),method='radix')
    regimes<-setNames(lapply(keys,function(m){
        z<-list(schema='SimLang-C7-composed-method-information-v0.1',method=p$consumers[[m]]$key,
            oracle_regime=if(is.null(or[[m]]))NULL else or[[m]]$regime_id,
            known_regime=if(is.null(kn[[m]]))NULL else kn[[m]]$regime_id)
        list(identity=z,regime_id=sl_w1e4_hash(z),oracle=!is.null(or[[m]]),known=!is.null(kn[[m]]),
            ordinary_equivalence_established=FALSE)
    }),keys)
    identity<-list(schema='SimLang-C7-composed-information-v0.1',study=p$study,
        source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        software_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        ordinary_policy_sha256=sl_w1e4_hash(base$policy),
        oracle_capability=if(is.null(o))NULL else o$capability_id,
        known_capability=if(is.null(k))NULL else k$capability_id,
        regimes=regimes,policy_sha256=sl_w1e4_hash(p),access_sha256=sl_w1e4_hash(access))
    list(identity=identity,capability_id=sl_w1e4_hash(identity),ordinary=base,oracle=o,known=k,policy=p,
        information_origins=origins,access=access,denied=as.list(denied),
        status=if(length(denied))'blocked_information_access'else'conditional_information_interface_authorized',
        scope='composed_declared_direct_scalar_information_contracts',
        external_adapter_sandbox=FALSE,scientific_ir=FALSE,scientific_admission=FALSE,
        authorization_granted=FALSE,sharing_authorized=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_information_policy_check_local <- function(candidate,source,profile,namespace,revision,study,
        oracle_grants=list(),known_grants=list(),max_rows=256L){
    sl_c12a_need(identical(candidate,sl_c7_information_policy_local(source,profile,namespace,revision,study,
        oracle_grants,known_grants,max_rows)),
        'INFORMATION_REPLAY','exact composed source-bound capability reconstruction required')
    invisible(TRUE)
}
