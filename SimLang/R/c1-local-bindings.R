# C1.2B: scoped static scalar lexical binding for a module method template.
# Formal inputs are conditional mathematical premises, NOT admitted data.
# Retain all domain obligations; never execute, instantiate or resolve a scientific port.
sl_c12b_scalar <- function(t) {
    identical(t$kind,"scalar") && identical(t$carrier,"scalar") &&
        t$domain %in% sl_b_domains && length(t$dimensions)==0L
}
sl_c12b_annotation <- function(x, inferred) {
    if(is.null(x$type)) return(list(type=inferred,status="inferred",basis="expression_contract"))
    t<-sl_b_type(x$type)
    sl_c12a_need(sl_c12b_scalar(t),"LOCAL_PROFILE","scalar mathematical annotation required")
    sl_c12a_need(sl_c_bool(t)==sl_c_bool(inferred),"LOCAL_TYPE","incompatible Boolean/numeric carriers")
    a<-sl_b_ungroup(x$expression)
    v<-if(a$tag=="boolean")sl_b_scalar(a$value)else if(a$tag=="number"||
        (a$tag=="unary"&&a$operator %in% c("+","-")&&a$operand$tag=="number"))sl_f_literal(a)else NULL
    if(!is.null(v)){
        m<-sl_b_membership(t,v)
        sl_c12a_need(m$status!="violated","LOCAL_DOMAIN","literal violates local annotation")
        return(list(type=t,status=m$status,basis=m$basis))
    }
    if(sl_c_implies(inferred$domain,t$domain))
        return(list(type=t,status="satisfied",basis="conditional_expression_type"))
    list(type=t,status="unresolved",basis="membership_obligation")
}
sl_c12b_resolve <- function(source,profile,namespace,revision,method) {
    candidate<-sl_c12a_collect(source,profile,namespace,revision)
    method<-sl_i3_id(method)
    key<-sl_key("method",sl_i3_path(namespace,"module",method),revision)
    rec<-sl_reg_get(candidate$index$registry,key,"method")
    sl_c12a_need(identical(rec$payload$tag,"method_declaration"),
                 "LOCAL_PROFILE","module method template required")
    # Use the source AST to preserve actual spans in inherited expression obligations.
    ds<-sl_parse(source,profile,"module")$tree$declarations
    hits<-Filter(function(d)identical(d$tag,"method_declaration")&&identical(d$name,method),ds)
    sl_c12a_need(length(hits)==1L&&identical(sl_i3_canonical(sl_ast_payload(hits[[1L]])),rec$payload),
                 "LOCAL_SOURCE","source and registry declaration mismatch",key)
    body<-hits[[1L]]$body
    env<-list();inputs<-list();locals<-list();ports<-list();targets<-list();obligations<-list()
    # Formal inputs are declarations, not sequential computations.
    for(i in seq_along(body)){
        x<-body[[i]]
        if(x$tag!="input_slot")next
        t<-sl_b_type(x$type)
        sl_c12a_need(sl_c12b_scalar(t),"LOCAL_PROFILE","scalar input premise required",key,as.integer(i))
        inputs[[x$name]]<-list(owner=key,position=as.integer(i),type=t,syntax=sl_ast_payload(x),
                               status="unbound_input_premise")
        env[[x$name]]<-sl_c_binding(t,authorized=TRUE)
    }
    for(i in seq_along(body)){
        x<-body[[i]]
        if(x$tag=="input_slot")next
        if(x$tag=="output"){ports[[x$name]]<-list(owner=key,position=as.integer(i),syntax=sl_ast_payload(x),status="unresolved_port");next}
        if(x$tag=="target_slot"){targets[[x$name]]<-list(owner=key,position=as.integer(i),syntax=sl_ast_payload(x),status="unbound_identity");next}
        sl_c12a_need(x$tag=="binding","LOCAL_PROFILE","local binding required",key,as.integer(i))
        sl_c12a_need(!x$name %in% names(env),"DUPLICATE_LOCAL","immutable binding already exists",key,as.integer(i))
        st<-sl_c_infer(x$expression,env)
        sl_c12a_need(sl_c12b_scalar(st$type),"LOCAL_PROFILE","scalar expression candidate required",key,as.integer(i))
        for(o in st$obligations)
            sl_c12a_need(o$status!="violated"||length(o$guards)>0L,"LOCAL_DOMAIN",o$code,key,as.integer(i))
        ann<-sl_c12b_annotation(x,st$type)
        obligations[[x$name]]<-list(expression=st$obligations,annotation=ann)
        # Conditional type premise only. Do not manufacture exact values or
        # erase earlier unresolved obligations when checking subsequent bindings.
        locals[[x$name]]<-list(owner=key,position=as.integer(i),syntax=sl_ast_payload(x),
            expression=st,annotation=ann,status="conditional_static_binding",value=NULL)
        env[[x$name]]<-sl_c_binding(ann$type,authorized=TRUE)
    }
    list(schema="SimLang-C1.2B-static-local-candidate-v0.1",source_sha256=candidate$source_sha256,
         declaration=candidate,owner=key,inputs=inputs,locals=locals,targets=targets,ports=ports,
         obligations=obligations,status="conditional_static_candidate",
         scientific_ir=FALSE,scientific_admission=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c12b_check <- function(candidate,source,profile,namespace,revision,method) {
    sl_c12a_need(identical(candidate,sl_c12b_resolve(source,profile,namespace,revision,method)),
        "LOCAL_REPLAY","static binding candidate differs from source-bound reconstruction")
    invisible(TRUE)
}
