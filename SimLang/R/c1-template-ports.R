# C1.4C: normalize scalar scenario target contracts and estimate ports using
# the existing I3D identities and roles. Source syntax inventory is custody,
# not a second scientific authority. No truth realization or admission.
sl_c14c_targets <- function(q,root,structured=FALSE,m2=FALSE,rc1=FALSE,rc2=FALSE) {
    need<-sl_c12a_need
    syntax<-q$structural$declaration$index$registry
    types<-q$design$types
    targets<-list()
    for(key in root$B$T){
        rec<-sl_reg_get(syntax,key,"target");x<-rec$payload
        if(isTRUE(structured)&&identical(sl_b_type(x$type,inventory=TRUE)$kind,'array')){
            p<-sl_c7_structured_target_contract_local(x,types,rc1)
            if(m2){
                fixed <- all(vapply(p$carrier$dimensions,function(d)d$status=="satisfied",logical(1)))
                if(!rc1||(fixed&&identical(sl_c4_shape(p$carrier),2L))||
                    (fixed&&p$carrier$domain=="PSD"&&identical(sl_c4_shape(p$carrier),c(2L,2L)))){
                    p<-sl_m2_target_local(p)
                    if(rc1)p$m2_axes$law_slot<-NULL
                }
            }
            targets[[sl_key_token(key)]]<-list(key=key,contract=p,syntax=rec)
            next
        }
        t<-sl_b_type(x$type)
        if(rc2&&identical(t$domain,"Hypothesis")){
            targets[[sl_key_token(key)]]<-list(key=key,contract=sl_inf_target_local(x,types),syntax=rec)
            next
        }
        need(sl_d_numeric_scalar(t),"TEMPLATE_TARGET_PROFILE","numeric scalar scenario estimand required")
        a<-sl_b_ungroup(x$expression)
        if(rc1){
            p<-sl_rc1_scalar_target_local(x,t,types)
            targets[[sl_key_token(key)]]<-list(key=key,contract=p,syntax=rec)
            next
        }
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
sl_c14c_method <- function(inv,inputs,reg,instances=NULL,structured=FALSE,confidence=NULL,m1=FALSE,m2=FALSE,rc1=FALSE,rc2=FALSE) {
    need<-sl_c12a_need
    d<-sl_reg_get(reg,inv$definition,"method")$payload
    formal_targets<-Filter(function(b)b$formal$tag=="target_slot",inv$bindings)
    targets<-list();env<-list();locals<-list();ports<-list();refs<-list()
    denv<-list();fits<-list()
    adapters<-NULL
    inference<-rc2&&sl_inf_method_local(d)
    if(isTRUE(structured)){
        need(!is.null(instances),'TEMPLATE_TARGET_PROFILE','resolved structured target instances required')
        for(n in names(inputs)){
            b<-inputs[[n]]
            if(sl_c12b_scalar(b$expected))
                denv[[n]]<-sl_b_dim_binding(b$expected$domain,
                    if(b$status=='satisfied')b$actual$value else NULL,TRUE)
        }
    }
    for(n in names(formal_targets)){
        b<-formal_targets[[n]];tk<-b$actual$key
        t<-sl_b_type(b$formal$type,denv)
        p<-sl_d_target_get(reg,tk)
        if(isTRUE(structured)&&identical(p$carrier$kind,'array')){
            i<-instances[[sl_key_token(tk)]]
            need(!is.null(i),'TEMPLATE_TARGET_CARRIER','exact resolved target instance required')
            z<-sl_d_target_array_type(p$carrier,p$context_schema,sl_d_context_values(i))
            need(identical(t$kind,'array')&&sl_b_type_same(t,z)$status=='satisfied',
                'TEMPLATE_TARGET_CARRIER','formal structured carrier differs from resolved target')
            t<-sl_d_fixed_array_type(sl_c_type(t$domain,lapply(t$dimensions,function(d)sl_c_dim(d$value))))
        }else if(inference&&identical(p$class,"hypothesis")){
            need(identical(t$domain,"Hypothesis"),"TEMPLATE_TARGET_CARRIER","formal hypothesis required")
        }else need(sl_d_numeric_scalar(t)&&sl_b_type_same(t,p$carrier)$status=="satisfied",
            "TEMPLATE_TARGET_CARRIER","formal target carrier differs from actual target")
        targets[[n]]<-list(key=tk,carrier=t,identity=if(is.null(instances))NULL else instances[[sl_key_token(tk)]])
    }
    add<-function(n,t,origin){
        need(!n %in% c(names(env),names(targets)),"TEMPLATE_LOCAL_NAME","immutable or target name collision")
        env[[n]]<<-sl_c_binding(t,authorized=TRUE)
        refs[[length(refs)+1L]]<<-sl_e_binding(list(n),sl_i3_path(sl_key_token(inv$owner),origin,n))
    }
    for(n in names(inputs))add(n,inputs[[n]]$expected,"input")
    inspect<-function(a,catalog=sl_c_catalog()){
        need(!sl_c14a_has_target(a),"TEMPLATE_TARGET_VALUE","target identity is not a numerical operand")
        rr<-sl_e_refs(a,refs,catalog=catalog)
        need(!length(rr$issues),"TEMPLATE_BODY_REFERENCE","unbound or unsupported method value reference")
        st<-sl_c_infer(a,env,catalog=catalog,dimensions=if(rc2)denv else list())
        if(rc1)sl_rc1_expression_contract_local(st,rc2=rc2)
        for(o in st$obligations)need(o$status!="violated"||length(o$guards)>0L,"TEMPLATE_BODY_DOMAIN",o$code)
        list(contract=st,references=rr)
    }
    for(x in d$body){
        if(x$tag %in% c("input_slot","target_slot"))next
        need(x$tag %in% c("binding","output"),"TEMPLATE_BODY_PROFILE","unsupported method body declaration")
        # The confidence profile adds only its explicitly supported interval
        # constructor from the common exact registry. Use the SAME catalog
        # for dependency extraction and type inference; no implicit expansion
        # of the estimator-only or scalar local-expression profile.
        catalog<-if(rc2)sl_rc2_catalog_local()else if(m1)sl_w1c_catalog()else sl_c_catalog()
        if(!is.null(confidence)&&x$tag=='output'&&sl_f_call(sl_b_ungroup(x$type),'ConfidenceSet',1L)){
            sig<-sl_c2_stat_signature('interval')
            catalog[[sl_i3_path(sig$form,sig$id)]]<-sig
        }
        branch<-if(inference)sl_inf_branch_local(x$expression,inputs)else
            list(expression=sl_b_ungroup(x$expression),active=TRUE,guard=NULL)
        a<-branch$expression
        kind<-sl_inf_role_name_local(x)
        inferential_port<-inference&&kind%in%c("ConfidenceSet","PValue","TestDecision")
        if(inferential_port){
            b<-sl_b_ungroup(x$type)
            arg<-sl_inf_args_local(b,kind,1L)[[1L]]
            tg<-targets[[sl_inf_name_local(arg)]]
            need(!is.null(tg)&&!x$name%in%names(ports),"TEMPLATE_PORT_TARGET","exact target formal and unique port required")
            if(kind=="PValue"&&identical(a$tag,"name")&&identical(locals[[a$name]]$active,FALSE)){
                branch$active<-FALSE
                branch$guard<-locals[[a$name]]$guard
            }
            if(kind=="ConfidenceSet"){
                sig<-sl_c2_stat_signature("interval")
                catalog[[sl_i3_path(sig$form,sig$id)]]<-sig
            }
            rr<-sl_e_refs(a,refs,catalog=catalog)
            need(!length(rr$issues),"TEMPLATE_BODY_REFERENCE","authorized declared inferential operands required")
            st<-sl_c_infer(a,env,catalog=catalog,dimensions=denv)
            ports[[x$name]]<-list(port=sl_d_port(reg,inv$owner,x$name),target=tg$key,identity=tg$identity,
                expression=list(contract=st,references=rr),syntax=x,kind=kind,
                realize=a,active=branch$active,guard=branch$guard,admitted=FALSE,value=NULL)
            next
        }
        external<-rc2&&identical(a$tag,"call")&&identical(a$callee$tag,"qualified")
        if(external&&is.null(adapters))adapters<-sl_rc2_adapter_registry_local()
        adapter<-if(external&&identical(a$callee$namespace,"stats")&&identical(a$callee$name,"regression"))
            sl_regression_bind_local(a,inputs,inference)else if(external)sl_rc2_adapter_call_local(a,adapters)else NULL
        if(!is.null(adapter)){
            need(x$tag=="binding"&&is.null(x$type)&&!x$name%in%c(names(env),names(targets),names(fits)),
                "RC2_ADAPTER_BINDING","immutable inferred trusted fit binding required")
            for(a in adapter$columns){
                z<-env[[a$name]]$type
                need(!is.null(z)&&z$kind=="array"&&length(z$dimensions)==1L&&sl_c_numeric(z),
                    "RC2_ADAPTER_CARRIER","numeric vector input required")
            }
            fit_x<-env$x$type;fit_y<-env$y$type
            if(!is.null(instances))need(identical(sl_c4_shape(fit_x),sl_c4_shape(fit_y)),
                "RC2_ADAPTER_CARRIER","aligned numeric vector inputs required")
            z<-sl_rc2_static_adapter_expression_local(x$expression,adapter$columns,refs)
            refs[[length(refs)+1L]]<-sl_e_binding(list(x$name),sl_i3_path(sl_key_token(inv$owner),"local",x$name))
            if(inference)adapter$inference<-TRUE
            fits[[x$name]]<-adapter
            locals[[x$name]]<-list(syntax=x,expression=z,annotation=list(type=sl_c_type("Real")),
                adapter=adapter,value=NULL)
            if(inference){
                locals[[x$name]]$realize<-a
                locals[[x$name]]$active<-branch$active
                locals[[x$name]]$guard<-branch$guard
            }
            next
        }
        projection<-NULL
        fit_projection<-if(inference&&x$tag=="binding")sl_inf_projection_bind_local(a,fits,refs)else NULL
        if(!is.null(fit_projection)){
            projection<-fit_projection$projection
            z<-fit_projection$expression
        }else if(rc2&&a$tag=="call"&&a$callee$name %in% c("coefficients","model_standard_errors")){
            kind<-a$callee$name
            b<-sl_b_ungroup(a$arguments[[1L]]$expression)
            need(sl_f_call(a,kind,1L)&&is.null(a$arguments[[1L]]$name)&&
                identical(b$tag,"name")&&isTRUE(fits[[b$name]]$regression)&&x$tag=="output",
                "REGRESSION_PROJECTION","exact registered regression output binding required")
            estimated<-fits[[b$name]]$estimated
            type<-if(kind=="coefficients")sl_c_type("Real",list(sl_c_dim(2L)))else
                sl_c_type("NonnegativeReal",list(sl_c_dim(length(estimated))))
            projection<-list(fit=b$name,kind=kind,type=type,estimated=estimated)
            z<-sl_rc2_static_adapter_expression_local(x$expression,list(b),refs,type)
        }else{
            coefficient<-if(rc2)sl_rc2_coefficient_local(x$expression,fits)else NULL
            z<-if(is.null(coefficient))inspect(if(inference)a else x$expression,catalog)else
                sl_rc2_static_adapter_expression_local(x$expression,list(coefficient),refs)
        }
        coefficient<-if(is.null(projection))coefficient else NULL
        t<-z$contract$type
        array_output<-(structured||rc1)&&(x$tag=='output'||m2||rc1)&&identical(t$kind,'array')&&
            sl_c_numeric(t)&&all(vapply(t$dimensions,function(d)d$status=='satisfied',logical(1)))
        interval_output<-!is.null(confidence)&&x$tag=='output'&&identical(t,sl_d_set_type(sl_c_type('Real')))
        need(sl_c12b_scalar(t)||array_output||interval_output,"TEMPLATE_BODY_PROFILE","scalar local or resolved supported output expression required")
        if(x$tag=="binding"){
            ann<-sl_c12b_annotation(x,t)
            if(rc1)need(identical(t,ann$type),"RC1_LOCAL_CARRIER",
                "explicit local annotation must agree with the inferred mathematical carrier")
            need(!x$name%in%names(fits),"RC2_ADAPTER_BINDING","trusted fit binding cannot be shadowed")
            add(x$name,ann$type,"local")
            locals[[x$name]]<-list(syntax=x,expression=z,annotation=ann,value=NULL)
            if(!is.null(coefficient))locals[[x$name]]$coefficient<-coefficient$name
            if(inference){
                locals[[x$name]]$projection<-projection
                locals[[x$name]]$realize<-a
                locals[[x$name]]$active<-branch$active
                locals[[x$name]]$guard<-branch$guard
            }
        }else{
            a<-sl_b_ungroup(x$type)
            allowed<-if(rc1)c("Estimate",if(identical(projection$kind,"model_standard_errors"))"StandardError")else c('Estimate',if(!is.null(confidence))'ConfidenceSet',if(!isTRUE(structured)||m2)'StandardError')
            need(a$tag=="call"&&a$callee$tag=="name"&&a$callee$name %in% allowed&&
                 length(a$arguments)==1L&&is.null(a$arguments[[1L]]$name),
                "TEMPLATE_PORT_PROFILE","explicit supported scientific output role required")
            b<-sl_b_ungroup(a$arguments[[1L]]$expression)
            need(b$tag=="name"&&b$name %in% names(targets),"TEMPLATE_PORT_TARGET","bound formal target required")
            need(!x$name %in% names(ports),"TEMPLATE_PORT_NAME","duplicate output port")
            tg<-targets[[b$name]]
            p<-sl_d_target_get(reg,tg$key)
            if(a$callee$name=='ConfidenceSet'){
                port<-sl_d_port(reg,inv$owner,x$name)
                k<-sl_c3_procedure_port_token(port);e<-confidence[[k]]
                need(!is.null(e),'PROCEDURE_MISSING','confidence port requires exact nominal metadata')
                nominal<-sl_c7_confidence_metadata_entry_local(e,port,tg$key)
                need(interval_output&&identical(tg$carrier,sl_c_type('Real'))&&sl_f_call(sl_b_ungroup(x$expression),'interval',2L),
                    'PROCEDURE_REPRESENTATION','explicit scalar Real closed interval constructor required')
                role<-if(is.null(tg$identity))NULL else sl_d_role(reg,'ConfidenceSet',tg$identity,t,
                    list(port=port,procedure=port$producer,level=sl_d_level_literal(nominal$level),
                         representation=nominal$representation,scale=p$scale,coordinates=p$coordinates))
                ports[[x$name]]<-list(port=port,target=tg$key,expression=z,syntax=x,role=role,
                    status='conditional_port_candidate',value=NULL,admitted=FALSE,confidence=nominal)
                next
            }
            if(!is.null(projection))need(identical(a$callee$name,
                if(projection$kind=="coefficients")"Estimate"else"StandardError"),
                "REGRESSION_PROJECTION","projection must match scientific output role")
            if(a$callee$name=='StandardError'){
                # Initial source profile: exactly one Estimate for this formal
                # target, declared before its SE. No guessed pairing by name.
                prior<-Filter(function(o){
                    h<-sl_b_ungroup(o$syntax$type)
                    sl_f_call(h,'Estimate',1L)&&
                        identical(sl_b_ungroup(h$arguments[[1L]]$expression)$name,b$name)
                },ports)
                all_est<-Filter(function(o){
                    if(!identical(o$tag,'output'))return(FALSE)
                    h<-sl_b_ungroup(o$type)
                    sl_f_call(h,'Estimate',1L)&&
                        identical(sl_b_ungroup(h$arguments[[1L]]$expression)$name,b$name)
                },d$body)
                need(length(prior)==1L&&length(all_est)==1L,
                    'SE_DECLARATION','unique preceding estimate for same formal target required')
                se_type<-sl_c_type('NonnegativeReal')
                if(!is.null(projection)){
                    need(identical(prior[[1L]]$projection$fit,projection$fit),
                        "ESTIMATOR_ALIGNMENT","estimate and SE must share one fit")
                    se_type<-t
                }else if(m2){
                    se_type<-sl_m2_se_type_local(p)
                    need(array_output&&
                         identical(sl_d_array_shape(t),sl_d_array_shape(se_type)),
                         'SE_CARRIER','ordered numerical SE vector required')
                }else need(sl_d_numeric_scalar(t)&&sl_c_implies(t$domain,'NonnegativeReal')&&
                    !identical(tg$carrier$kind,'array'),'SE_CARRIER','statically nonnegative scalar expression required')
                port<-sl_d_port(reg,inv$owner,x$name);estimator<-prior[[1L]]$port
                q<-list(port=port,estimator=estimator,scale=p$scale,coordinates=p$coordinates)
                if(!is.null(projection))q$estimated<-projection$estimated
                role<-if(is.null(tg$identity))NULL else sl_d_role(reg,'StandardError',tg$identity,se_type,q)
                ports[[x$name]]<-list(port=port,target=tg$key,expression=z,syntax=x,role=role,
                    status='conditional_port_candidate',value=NULL,admitted=FALSE,standard_error=estimator)
                if(!is.null(projection))ports[[x$name]]$projection<-projection
                next
            }
            if(array_output){
                need(identical(tg$carrier$kind,'array'),'TEMPLATE_PORT_CARRIER','array output requires structured target')
                t<-sl_d_fixed_array_type(sl_c_type(t$domain,lapply(t$dimensions,function(d)sl_c_dim(d$value))))
                need(identical(sl_d_array_shape(t),sl_d_array_shape(tg$carrier)),
                    'TEMPLATE_PORT_CARRIER','structured estimate shape differs from target')
                if(m2)t<-tg$carrier
            }else need(sl_d_numeric_scalar(t)&&!identical(tg$carrier$kind,'array'),
                "TEMPLATE_PORT_CARRIER","numeric scalar estimate expression required for scalar target")
            port<-sl_d_port(reg,inv$owner,x$name)
            role<-if(is.null(tg$identity))NULL else sl_d_role(reg,"Estimate",tg$identity,t,
                list(port=port,scale=p$scale,coordinates=p$coordinates))
            ports[[x$name]]<-list(port=port,target=tg$key,expression=z,syntax=x,role=role,
                status="conditional_port_candidate",value=NULL,admitted=FALSE)
            if(!is.null(coefficient))ports[[x$name]]$coefficient<-coefficient$name
            if(!is.null(projection))ports[[x$name]]$projection<-projection
        }
    }
    result<-list(owner=inv$owner,definition=inv$definition,inputs=inputs,targets=targets,locals=locals,ports=ports,
        authorization_granted=FALSE,runnable=FALSE,sharing_authorized=FALSE)
    if(inference){
        p<-sl_inf_procedures_local(reg,inv$owner,locals,ports)
        result$ports<-p$ports
        result$inference<-p$procedures
    }
    result
}
sl_c14c_resolve <- function(source,profile,namespace,revision,study,max_rows=256L,confidence_metadata=NULL,m1=FALSE,m2=FALSE,rc1=FALSE,rc2=FALSE) {
    q<-sl_c14b_resolve(source,profile,namespace,revision,study,max_rows,m2=m2,rc1=rc1,rc2=rc2)
    sk<-q$structural$study
    root<-Filter(function(r)identical(r$study,sk),q$structural$declaration$roots)[[1L]]
    tc<-sl_c14c_targets(q,root,structured=m2,m2=m2,rc1=rc1,rc2=rc2);reg<-tc$registry
    mi<-Filter(function(v)v$kind=="method",q$structural$invocations)
    sl_c12a_need(length(mi)==length(root$B$M),"TEMPLATE_METHOD_PROFILE","reusable method references required in this increment")
    if(rc2)reg<-sl_inf_registry_local(reg,mi)
    registration<-if(rc1)NULL else if(m2)sl_m2_procedures_local(source,profile,q,tc)else if(m1)sl_m1_procedures_local(source,profile,q$structural)else NULL
    if(m1)confidence_metadata<-registration$confidence
    confidence<-NULL
    if(!is.null(confidence_metadata)){
        sl_c3_procedure_metadata(source,sk,confidence_metadata,'confidence')
        confidence<-list()
        for(e in confidence_metadata$entries){
            sl_i3_fields(e,c('port','target','level','representation','basis'))
            sl_i3_fields(e$port,c('producer','output'))
            port<-sl_d_port(reg,e$port$producer,e$port$output);k<-sl_c3_procedure_port_token(port)
            sl_c12a_need(!k %in% names(confidence),'PROCEDURE_PORT','duplicate confidence port')
            confidence[[k]]<-e
        }
    }
    methods<-function(r,instances=NULL)lapply(mi,function(v) {
        key<-sl_key_token(v$owner)
        result<-sl_c14c_method(v,r$method_inputs[[key]],reg,instances,structured=m2,confidence=confidence,m1=m1,m2=m2,rc1=rc1,rc2=rc2)
        if(rc1)result$procedure<-sl_rc1_estimate_contract_local(source,v,result)
        else if(m1)result$procedure<-registration$procedures[[key]]
        result
    })
    inventory<-if(m2||rc1)NULL else methods(q$inventory)
    if(!is.null(confidence)){
        expected<-unlist(lapply(inventory,function(m)lapply(Filter(function(o)!is.null(o$confidence),m$ports),
            function(o)sl_c3_procedure_port_token(o$port))),use.names=FALSE)
        sl_c12a_need(setequal(as.character(expected),names(confidence)),'PROCEDURE_PORT','unexpected confidence metadata port')
    }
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
    if(m2||rc1)inventory<-scenarios[[1L]]$methods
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
sl_c7_structured_target_contract_local <- function(x,types,rc1=FALSE){
    need<-sl_c12a_need
    t<-sl_b_type(x$type,inventory=TRUE)
    a<-sl_b_ungroup(x$expression)
    vector_context <- sl_f_call(a,"vector",1L)&&length(sl_b_dim_names(a))>0L
    if(rc1&&(a$tag=='binary'||vector_context)&&length(t$dimensions)==1L)
        return(sl_rc1_exact_vector_target_local(t,a,types))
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

# E3C: reuse the C1.4C method checker on resolved structured target
# instances. No observed data or output is evaluated here. An empty
# scenario roster cannot establish this resolved interface profile.
sl_c7_structured_methods_local <- function(source,profile,namespace,revision,study,max_rows=256L,cell_budget=4096L){
    need<-sl_c12a_need
    z<-sl_c7_structured_targets_local(source,profile,namespace,revision,study,max_rows,cell_budget)
    q<-z$inputs;sk<-q$structural$study;reg<-z$registry
    need(length(z$scenarios)>0L,'STRUCTURED_METHOD_PROFILE','nonempty resolved scenario roster required')
    root<-Filter(function(r)identical(r$study,sk),q$structural$declaration$roots)[[1L]]
    mi<-Filter(function(v)v$kind=='method',q$structural$invocations)
    need(length(mi)>0L&&length(mi)==length(root$B$M),'STRUCTURED_METHOD_PROFILE','selected reusable methods required')
    out<-lapply(names(z$scenarios),function(sid){
        row<-q$design$assignments[[sid]]
        instances<-lapply(z$target_contracts,function(a)
            sl_d_instance(reg,a$key,row[names(a$contract$context_schema)],sl_d_scope(sk,sid)))
        m<-lapply(mi,function(v)sl_c14c_method(v,q$scenarios[[sid]]$method_inputs[[sl_key_token(v$owner)]],
            reg,instances,structured=TRUE))
        names(m)<-vapply(mi,function(v)sl_key_token(v$owner),character(1))
        list(instances=instances,methods=m)
    })
    names(out)<-names(z$scenarios)
    need(any(vapply(out,function(s)any(vapply(s$methods,function(m)any(vapply(m$ports,function(p)
        !is.null(p$role)&&identical(p$role$carrier$kind,'array'),logical(1))),logical(1))),logical(1))),
        'STRUCTURED_METHOD_PROFILE','at least one resolved structured estimate port required')
    list(schema='SimLang-C7-structured-method-candidate-v0.1',targets=z,scenarios=out,
        scientific_ir=FALSE,scientific_admission=FALSE,authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_structured_source_error_local <- function(source,profile,namespace,revision,study,scenario,method,output,estimate,
        max_rows=256L,cell_budget=4096L){
    need<-sl_c12a_need
    z<-sl_c7_structured_methods_local(source,profile,namespace,revision,study,max_rows,cell_budget)
    sl_i3_id(scenario);sl_i3_id(output);k<-sl_key_token(method)
    need(scenario %in% names(z$scenarios)&&k %in% names(z$scenarios[[scenario]]$methods),
        'STRUCTURED_METHOD_PORT','exact scenario and method invocation required')
    m<-z$scenarios[[scenario]]$methods[[k]]
    need(identical(sl_key_check(m$owner),sl_key_check(method))&&output %in% names(m$ports),
        'STRUCTURED_METHOD_PORT','exact source output port required')
    a<-m$ports[[output]]$role
    need(!is.null(a)&&identical(a$carrier$kind,'array'),'STRUCTURED_METHOD_PORT','structured estimate output required')
    b<-z$targets$scenarios[[scenario]][[sl_key_token(a$identity$key)]]
    need(!is.null(b),'STRUCTURED_METHOD_PORT','exact source target candidate required')
    rel<-sl_d_relation(z$targets$registry,'error',a,b$truth,b$reference)
    ans<-sl_c7_structured_error_preview_local(z$targets$registry,rel,estimate,b$represented$value,profile)
    list(source_sha256=z$targets$source_sha256,scenario=scenario,method=sl_key_check(method),output=output,
        preview=ans,scope='supplied_estimate_source_target_conditional_preview',scientific_admission=FALSE,dispatch_authorized=FALSE)
}
