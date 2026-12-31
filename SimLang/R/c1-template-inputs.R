# C1.4B: source-bound, per-scenario conditional input types.
# No realized observations, scientific access grants or target instantiation.
sl_c14b_status <- function(actual,expected,value=NULL) {
    need<-sl_c12a_need
    need(actual$kind %in% c("scalar","array")&&expected$kind %in% c("scalar","array")&&
         actual$domain %in% sl_b_domains&&expected$domain %in% sl_b_domains,
         "TEMPLATE_TYPE_PROFILE","scalar or ordinary mathematical array required")
    need(identical(actual$kind,expected$kind)&&length(actual$dimensions)==length(expected$dimensions),
         "TEMPLATE_INPUT_SHAPE","input carrier or rank mismatch")
    need((actual$domain=="Boolean")== (expected$domain=="Boolean"),
         "TEMPLATE_INPUT_TYPE","Boolean/numeric carrier mismatch")
    status<-if(!is.null(value))sl_b_membership(expected,value)$status
        else if(sl_c_implies(actual$domain,expected$domain))"satisfied"else"unresolved"
    need(status!="violated","TEMPLATE_INPUT_TYPE","actual value violates formal domain")
    for(j in seq_along(actual$dimensions)){
        a<-actual$dimensions[[j]];b<-expected$dimensions[[j]]
        if(a$status=="satisfied"&&b$status=="satisfied")
            need(identical(a$value,b$value),"TEMPLATE_INPUT_SHAPE","dependent dimension mismatch")
        else status<-"unresolved"
    }
    status
}
sl_c14b_inputs <- function(inv,design,row,observed,inventory=FALSE,operations=list()) {
    need<-sl_c12a_need
    bindings<-Filter(function(b)b$formal$tag=="input_slot",inv$bindings)
    actuals<-list();denv<-list()
    for(n in names(bindings)){
        b<-bindings[[n]];a<-b$actual
        if(a$form=="literal"){
            x<-a$syntax
            v<-if(x$tag=="boolean")sl_b_scalar(x$value)else sl_f_literal(x)
            t<-sl_c_infer(x,list())$type
            actual<-list(type=t,value=v,source=list(form="literal",syntax=x))
        }else if(a$namespace=="context"){
            need(a$name %in% names(design$types),"TEMPLATE_SOURCE","unknown scenario factor")
            need(inv$kind=="generator"||a$name %in% unlist(design$public_requested,use.names=FALSE),
                "TEMPLATE_SOURCE_PRIVATE","method context input lacks public request")
            t<-design$types[[a$name]]
            need(sl_c12b_scalar(t),"TEMPLATE_TYPE_PROFILE","scalar scenario input required")
            actual<-list(type=t,value=if(inventory)NULL else row[[a$name]],
                source=list(form="context",owner=design$owner,name=a$name,
                    request=if(inv$kind=="generator")"generator_context_candidate"else"public_request_candidate"))
        }else if(identical(a$namespace,"operation")){
            p<-operations[[sl_key_token(a$owner)]]$ports[[a$name]]
            need(!is.null(p),"RC1_SHARED_PORT","declared shared producer and port required")
            actual<-list(type=p$type,value=NULL,
                source=list(form="operation",name=a$name,owner=a$owner))
        }else{
            need(a$name %in% names(observed),"TEMPLATE_SOURCE","unknown observed projection")
            actual<-list(type=observed[[a$name]]$type,value=NULL,
                source=list(form="observed",name=a$name,owner=observed[[a$name]]$owner))
        }
        actuals[[n]]<-actual
        if(sl_c12b_scalar(actual$type))
            denv[[n]]<-sl_b_dim_binding(actual$type$domain,actual$value,authorized=TRUE)
    }
    out<-list()
    for(n in names(bindings)){
        b<-bindings[[n]];a<-actuals[[n]]
        # All dimension names must be scalar input slots, not target slots,
        # ambient design factors or observations not explicitly bound.
        deps<-sl_b_dim_names(b$formal$type)
        need(all(deps %in% names(denv)),"TEMPLATE_DIMENSION_SOURCE","dimension requires explicit scalar input")
        t<-sl_b_type(b$formal$type,denv)
        status<-sl_c14b_status(a$type,t,a$value)
        # A verified shared array crosses one fixed-carrier boundary. Keep
        # the formal syntax and its extent premises in the binding record.
        if(identical(a$source$form,"operation")&&identical(status,"satisfied")&&t$kind=="array")
            t<-sl_d_fixed_array_type(sl_c_type(t$domain,lapply(sl_c4_shape(t),sl_c_dim)))
        out[[n]]<-list(formal=b$formal,expected=t,actual=a,status=status,
            source_authorization="pending",realized_observation=FALSE)
    }
    out
}
sl_c14b_observed <- function(g,inputs,row,design,owner,inventory=FALSE) {
    need<-sl_c12a_need
    # Direct scalar-law draw projection only. The C1.2C contract already
    # established reference/frontier structure; no generator evaluation.
    denv<-list()
    if(is.null(inputs)){
        for(n in names(g$inputs)){
            t<-g$inputs[[n]]$type
            need(n %in% names(design$types)&&identical(t,design$types[[n]]),
                "TEMPLATE_SOURCE","inline generator premise differs from selected design")
            denv[[n]]<-sl_b_dim_binding(t$domain,if(inventory)NULL else row[[n]],TRUE)
        }
    }else for(n in names(inputs)){
        b<-inputs[[n]]
        need(sl_c12b_scalar(b$expected),"TEMPLATE_TYPE_PROFILE","scalar generator formal required")
        denv[[n]]<-sl_b_dim_binding(b$expected$domain,
            if(b$status=="satisfied")b$actual$value else NULL,TRUE)
    }
    out<-list()
    for(n in names(g$observed)){
        d<-g$draws[[n]]
        fixed<-is.null(d)&&identical(g$entries[[n]]$form,"alias")&&
            !length(g$entries[[n]]$parents)&&
            sl_f_call(g$entries[[n]]$syntax$expression,"repeat_blocks",3L)&&
            all(vapply(g$entries[[n]]$expression$references$references,function(r)
                r$path[[1L]] %in% unlist(design$public_requested,use.names=FALSE),logical(1)))
        if(fixed)d<-g$entries[[n]]
        need(!is.null(d),"TEMPLATE_OBSERVATION_PROFILE","direct observed draw required")
        t<-d$type
        if(!is.null(d$dimension)){
            need(all(unlist(d$dimension$dependencies,use.names=FALSE) %in% names(denv)),
                "TEMPLATE_DIMENSION_SOURCE","observed count depends outside bound scalar premises")
            dim<-sl_b_dimension(d$dimension$expression,denv,positive=FALSE)
            t<-sl_c_type(t$domain,c(list(dim),t$dimensions[-1L]))
            t<-sl_c_resolve_extents_local(t,denv)
        }
        if(fixed||isTRUE(d$law$contract$type$law %in% c("PointMass",sl_row_law_names)))t<-sl_c_resolve_extents_local(t,denv)
        out[[n]]<-list(type=t,owner=owner,draw=d$id,status="conditional_unrealized_projection")
    }
    out
}
sl_c14b_resolve <- function(source,profile,namespace,revision,study,max_rows=256L,m2=FALSE,rc1=FALSE,rc2=FALSE) {
    need<-sl_c12a_need
    q<-sl_c14a_bind(source,profile,namespace,revision,study,rc1=rc1)
    design<-sl_c13f_resolve(source,profile,namespace,revision,study,"inline",max_rows)
    reg<-q$declaration$index$registry
    root<-Filter(function(r)identical(r$study,q$study),q$declaration$roots)[[1L]]
    gi<-Filter(function(v)v$kind=="generator",q$invocations)
    mi<-Filter(function(v)v$kind=="method",q$invocations)
    need(length(gi)<=1L,"TEMPLATE_GENERATOR","one selected generator required")
    ginv<-if(length(gi))gi[[1L]]else NULL
    if(is.null(ginv))g<-sl_c12c_resolve(source,profile,namespace,revision,study,"inline",m2=m2,rc2=rc2)
    else {
        gd<-sl_reg_get(reg,ginv$definition,"generator")
        g<-sl_c12c_resolve(source,profile,namespace,revision,gd$payload$name,"template",m2=rc2,rc2=rc2)
    }
    grow<-function(row,inventory=FALSE){
        # Source/type checks still run when the selected design is empty.
        gi0<-if(is.null(ginv))NULL else sl_c14b_inputs(ginv,design,row,list(),inventory)
        obs<-sl_c14b_observed(g,gi0,row,design,root$B$G[[1L]],inventory)
        ops<-if(rc1)sl_rc1_operations_local(reg,q$operations,obs,design,row,inventory,rc2)else list()
        methods<-lapply(mi,function(v)sl_c14b_inputs(v,design,row,obs,inventory,ops))
        result<-list(generator_inputs=gi0,observed=obs,method_inputs=methods,
             target_bindings="pending_carrier_and_instance",
             authorization_granted=FALSE,realized_data=FALSE)
        if(rc1)result$operations<-ops
        result
    }
    inventory<-grow(list(),TRUE)
    scenarios<-lapply(design$assignments,grow)
    list(schema="SimLang-C1.4B-template-input-candidate-v0.1",structural=q,design=design,
        generator_contract=g,inventory=inventory,scenarios=scenarios,
        scientific_ir=FALSE,scientific_admission=FALSE,authorization_granted=FALSE,
        runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c14b_check <- function(candidate,source,profile,namespace,revision,study,max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c14b_resolve(source,profile,namespace,revision,study,max_rows)),
        "TEMPLATE_REPLAY","input candidate differs from source reconstruction")
    invisible(TRUE)
}
