# C1.4C: normalize scalar scenario target contracts and estimate ports using
# the existing I3D identities and roles. Source syntax inventory is custody,
# not a second scientific authority. No truth realization or admission.
sl_c14c_targets <- function(q,root,structured=FALSE) {
    need<-sl_c12a_need
    syntax<-q$structural$declaration$index$registry
    types<-q$design$types
    targets<-list()
    for(key in root$B$T){
        rec<-sl_reg_get(syntax,key,"target");x<-rec$payload
        if(isTRUE(structured)&&identical(sl_b_type(x$type,inventory=TRUE)$kind,'array')){
            p<-sl_c7_structured_target_contract_local(x,types)
            targets[[sl_key_token(key)]]<-list(key=key,contract=p,syntax=rec)
            next
        }
        t<-sl_b_type(x$type)
        need(sl_d_numeric_scalar(t),"TEMPLATE_TARGET_PROFILE","numeric scalar scenario estimand required")
        a<-sl_b_ungroup(x$expression)
        # Initial normalization is deliberately limited to literal or
        # direct factor rules; no inference of unit scope or reference truth.
        if(a$tag=="name"){
            n<-a$name
            need(n %in% names(types)&&sl_d_numeric_scalar(types[[n]]),
                "TEMPLATE_TARGET_SOURCE","direct scalar design factor required")
            need(sl_c_implies(types[[n]]$domain,t$domain),"TEMPLATE_TARGET_TYPE","target rule carrier not established")
            ctx<-types[n]
        }else{
            need(a$tag=="number"||(a$tag=="unary"&&a$operator %in% c("+","-")&&a$operand$tag=="number"),
                "TEMPLATE_TARGET_PROFILE","literal or direct scalar scenario factor target required")
            v<-sl_f_literal(a)
            need(sl_b_membership(t,v)$status=="satisfied","TEMPLATE_TARGET_TYPE","literal target violates declared domain")
            ctx<-list()
        }
        p<-sl_d_target_contract("estimand",t,sl_ast_payload(x$expression),ctx,"scenario","original","scalar")
        targets[[sl_key_token(key)]]<-list(key=key,contract=p,syntax=rec)
    }
    # Fresh semantic projection of the same source-bound registry keys:
    # never mutate or add a conflicting payload to the syntax snapshot.
    # Only selected target payloads are normalized here.
    reg<-sl_registry(syntax$lineage)
    for(rec in syntax$records){
        z<-targets[[sl_key_token(rec$key)]]
        if(!is.null(z))rec<-sl_record(rec$key,z$contract,rec$dependencies)
        reg<-sl_reg_add(reg,rec)
    }
    sl_reg_check(reg)
    list(registry=reg,targets=targets)
}
sl_c14c_method <- function(inv,inputs,reg,instances=NULL) {
    need<-sl_c12a_need
    d<-sl_reg_get(reg,inv$definition,"method")$payload
    formal_targets<-Filter(function(b)b$formal$tag=="target_slot",inv$bindings)
    targets<-list();env<-list();locals<-list();ports<-list();refs<-list()
    for(n in names(formal_targets)){
        b<-formal_targets[[n]];tk<-b$actual$key
        t<-sl_b_type(b$formal$type)
        p<-sl_d_target_get(reg,tk)
        need(sl_d_numeric_scalar(t)&&sl_b_type_same(t,p$carrier)$status=="satisfied",
            "TEMPLATE_TARGET_CARRIER","formal target carrier differs from actual target")
        targets[[n]]<-list(key=tk,carrier=t,identity=if(is.null(instances))NULL else instances[[sl_key_token(tk)]])
    }
    add<-function(n,t,origin){
        need(!n %in% c(names(env),names(targets)),"TEMPLATE_LOCAL_NAME","immutable or target name collision")
        env[[n]]<<-sl_c_binding(t,authorized=TRUE)
        refs[[length(refs)+1L]]<<-sl_e_binding(list(n),sl_i3_path(sl_key_token(inv$owner),origin,n))
    }
    for(n in names(inputs))add(n,inputs[[n]]$expected,"input")
    inspect<-function(a){
        need(!sl_c14a_has_target(a),"TEMPLATE_TARGET_VALUE","target identity is not a numerical operand")
        rr<-sl_e_refs(a,refs)
        need(!length(rr$issues),"TEMPLATE_BODY_REFERENCE","unbound or unsupported method value reference")
        st<-sl_c_infer(a,env)
        for(o in st$obligations)need(o$status!="violated"||length(o$guards)>0L,"TEMPLATE_BODY_DOMAIN",o$code)
        list(contract=st,references=rr)
    }
    for(x in d$body){
        if(x$tag %in% c("input_slot","target_slot"))next
        need(x$tag %in% c("binding","output"),"TEMPLATE_BODY_PROFILE","unsupported method body declaration")
        z<-inspect(x$expression);t<-z$contract$type
        need(sl_c12b_scalar(t),"TEMPLATE_BODY_PROFILE","scalar local or estimate expression required")
        if(x$tag=="binding"){
            ann<-sl_c12b_annotation(x,t)
            add(x$name,ann$type,"local")
            locals[[x$name]]<-list(syntax=x,expression=z,annotation=ann,value=NULL)
        }else{
            a<-sl_b_ungroup(x$type)
            need(a$tag=="call"&&a$callee$tag=="name"&&identical(a$callee$name,"Estimate")&&
                 length(a$arguments)==1L&&is.null(a$arguments[[1L]]$name),
                "TEMPLATE_PORT_PROFILE","Estimate(formal_target) only in this increment")
            b<-sl_b_ungroup(a$arguments[[1L]]$expression)
            need(b$tag=="name"&&b$name %in% names(targets),"TEMPLATE_PORT_TARGET","bound formal target required")
            need(sl_d_numeric_scalar(t),"TEMPLATE_PORT_CARRIER","numeric estimate expression required")
            need(!x$name %in% names(ports),"TEMPLATE_PORT_NAME","duplicate output port")
            tg<-targets[[b$name]]
            port<-sl_d_port(reg,inv$owner,x$name)
            role<-if(is.null(tg$identity))NULL else sl_d_role(reg,"Estimate",tg$identity,t,
                list(port=port,scale="original",coordinates="scalar"))
            ports[[x$name]]<-list(port=port,target=tg$key,expression=z,syntax=x,role=role,
                status="conditional_port_candidate",value=NULL,admitted=FALSE)
        }
    }
    list(owner=inv$owner,definition=inv$definition,inputs=inputs,targets=targets,locals=locals,ports=ports,
        authorization_granted=FALSE,runnable=FALSE,sharing_authorized=FALSE)
}
sl_c14c_resolve <- function(source,profile,namespace,revision,study,max_rows=256L) {
    q<-sl_c14b_resolve(source,profile,namespace,revision,study,max_rows)
    sk<-q$structural$study
    root<-Filter(function(r)identical(r$study,sk),q$structural$declaration$roots)[[1L]]
    tc<-sl_c14c_targets(q,root);reg<-tc$registry
    mi<-Filter(function(v)v$kind=="method",q$structural$invocations)
    sl_c12a_need(length(mi)==length(root$B$M),"TEMPLATE_METHOD_PROFILE","reusable method references required in this increment")
    methods<-function(r,instances=NULL)lapply(mi,function(v)
        sl_c14c_method(v,r$method_inputs[[sl_key_token(v$owner)]],reg,instances))
    inventory<-methods(q$inventory)
    scenarios<-list()
    for(id in names(q$scenarios)){
        row<-q$design$assignments[[id]]
        instances<-lapply(tc$targets,function(z){
            ctx<-names(z$contract$context_schema)
            sl_d_instance(reg,z$key,if(length(ctx))row[ctx]else list(),sl_d_scope(sk,id))
        })
        scenarios[[id]]<-list(instances=instances,methods=methods(q$scenarios[[id]],instances),
            reference_admitted=FALSE,realized_data=FALSE,authorization_granted=FALSE)
    }
    list(schema="SimLang-C1.4C-target-port-candidate-v0.1",inputs=q,registry=reg,target_contracts=tc$targets,
        inventory=inventory,scenarios=scenarios,scientific_ir=FALSE,scientific_admission=FALSE,
        authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c14c_check <- function(candidate,source,profile,namespace,revision,study,max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c14c_resolve(source,profile,namespace,revision,study,max_rows)),
        "TEMPLATE_REPLAY","target and port candidate differs from source reconstruction")
    invisible(TRUE)
}

# E3B: limited source-bound constructor rules; use existing literal,
# dimension and membership kernels. No general generator truth evaluator.
sl_c7_structured_target_contract_local <- function(x,types){
    need<-sl_c12a_need
    t<-sl_b_type(x$type,inventory=TRUE)
    a<-sl_b_ungroup(x$expression)
    need(a$tag=='call'&&identical(a$callee$tag,'name')&&
        a$callee$name %in% c('zero','vector','matrix')&&length(a$arguments)==1L&&
        is.null(a$arguments[[1L]]$name),'STRUCTURED_TARGET_RULE','qualified array constructor required')
    op<-a$callee$name;b<-sl_b_ungroup(a$arguments[[1L]]$expression)
    deps<-as.character(unlist(lapply(t$dimensions,function(d)d$dependencies),use.names=FALSE))
    if(op=='zero'){
        need(b$tag %in% c('name','number'),'STRUCTURED_TARGET_RULE','explicit scalar extent required')
        deps<-c(deps,sl_b_dim_names(b))
        need(identical(t$domain,'Real')&&length(t$dimensions)==1L,'STRUCTURED_TARGET_TYPE','zero vector Real target required')
    }else{
        need(b$tag=='sequence','STRUCTURED_TARGET_RULE','explicit literal array required')
        rr<-if(op=='matrix')b$items else list(b)
        need(length(rr)>0L&&all(vapply(rr,function(z)identical(sl_b_ungroup(z)$tag,'sequence'),logical(1))),
            'STRUCTURED_TARGET_RULE','explicit rectangular rows required')
        # The existing scalar literal parser rejects arbitrary expressions.
        invisible(lapply(rr,function(z)lapply(sl_b_ungroup(z)$items,sl_f_literal)))
    }
    deps<-sort(unique(as.character(deps)),method='radix')
    need(all(deps %in% names(types)),'STRUCTURED_TARGET_CONTEXT','unknown dimension factor')
    ctx<-types[deps]
    need(all(vapply(ctx,sl_d_numeric_scalar,logical(1))),'STRUCTURED_TARGET_CONTEXT','scalar numeric context required')
    if(!length(deps)){
        z<-sl_b_type(x$type)
        need(all(vapply(z$dimensions,function(d)d$status=='satisfied',logical(1))),'STRUCTURED_TARGET_DIMENSION','fixed dimensions unresolved')
        t<-sl_c_type(z$domain,lapply(z$dimensions,function(d)sl_c_dim(d$value)))
    }
    sl_d_target_contract('estimand',t,sl_ast_payload(x$expression),ctx,'scenario','original',
        if(length(t$dimensions)==1L)'vector_coordinates'else'matrix_coordinates')
}
sl_c7_structured_target_value_local <- function(contract,context,cell_budget=4096L){
    need<-sl_c12a_need
    t<-sl_d_target_array_type(contract$carrier,contract$context_schema,context)
    shape<-unlist(sl_d_array_shape(t),use.names=FALSE)
    need(prod(as.double(shape))<=cell_budget,'STRUCTURED_TARGET_RESOURCE','array construction exceeds cell budget')
    a<-sl_b_ungroup(contract$definition);op<-a$callee$name
    b<-sl_b_ungroup(a$arguments[[1L]]$expression)
    if(op=='zero'){
        env<-lapply(names(contract$context_schema),function(n)
            sl_b_dim_binding(contract$context_schema[[n]]$domain,context[[n]],TRUE))
        names(env)<-names(contract$context_schema)
        n<-sl_b_dimension(b,env)
        need(n$status=='satisfied'&&identical(shape,n$value),'STRUCTURED_TARGET_SHAPE','constructor extent differs from target')
        v<-sl_b_array(shape,rep(list(sl_b_scalar('0')),n$value))
    }else{
        rr<-if(op=='matrix')lapply(b$items,sl_b_ungroup)else list(b)
        sizes<-vapply(rr,function(z)length(z$items),integer(1))
        need(length(unique(sizes))==1L,'STRUCTURED_TARGET_SHAPE','rectangular literal matrix required')
        extent<-if(op=='matrix')c(as.integer(length(rr)),sizes[[1L]])else sizes[[1L]]
        need(identical(shape,extent),'STRUCTURED_TARGET_SHAPE','literal shape differs from target')
        v<-sl_b_array(shape,unlist(lapply(rr,function(z)lapply(z$items,sl_f_literal)),recursive=FALSE))
    }
    need(identical(sl_b_membership(t,v)$status,'satisfied'),'STRUCTURED_TARGET_MEMBERSHIP','exact source constructor membership required')
    list(carrier=t,value=v)
}
sl_c7_structured_targets_local <- function(source,profile,namespace,revision,study,max_rows=256L,cell_budget=4096L){
    need<-sl_c12a_need
    need(is.integer(cell_budget)&&length(cell_budget)==1L&&!is.na(cell_budget)&&cell_budget>0L,
        'STRUCTURED_TARGET_RESOURCE','positive explicit cell budget required')
    q<-sl_c14b_resolve(source,profile,namespace,revision,study,max_rows)
    sk<-q$structural$study
    root<-Filter(function(z)identical(z$study,sk),q$structural$declaration$roots)[[1L]]
    tc<-sl_c14c_targets(q,root,structured=TRUE);reg<-tc$registry
    selected<-Filter(function(z)identical(z$contract$carrier$kind,'array'),tc$targets)
    need(length(selected)>0L,'STRUCTURED_TARGET_PROFILE','at least one structured target required')
    scenarios<-lapply(names(q$design$assignments),function(id){
        row<-q$design$assignments[[id]]
        lapply(selected,function(z){
            context<-row[names(z$contract$context_schema)]
            i<-sl_d_instance(reg,z$key,context,sl_d_scope(sk,id))
            v<-sl_c7_structured_target_value_local(z$contract,context,cell_budget)
            role<-sl_d_role(reg,'Truth',i,v$carrier)
            ref<-sl_d_reference(reg,i,'Exact','source_array_constructor','source_bound_candidate')
            list(identity=i,carrier=v$carrier,truth=role,reference=ref,
                represented=sl_c7_structured_role_value_local(reg,role,v$value),
                reference_admitted=FALSE)
        })
    })
    names(scenarios)<-names(q$design$assignments)
    list(schema='SimLang-C7-structured-target-candidate-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        software_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        inputs=q,registry=reg,target_contracts=tc$targets,scenarios=scenarios,cell_budget=cell_budget,
        scientific_ir=FALSE,scientific_admission=FALSE,authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_structured_targets_check_local <- function(candidate,source,profile,namespace,revision,study,max_rows=256L,cell_budget=4096L){
    sl_c12a_need(identical(candidate,sl_c7_structured_targets_local(source,profile,namespace,revision,study,max_rows,cell_budget)),
        'TEMPLATE_REPLAY','exact source-bound structured target reconstruction required')
    invisible(TRUE)
}
