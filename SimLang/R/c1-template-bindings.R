# C1.4A: structural, source-bound reusable generator/method slot matching.
# Exact definition and invocation keys are distinct. No actual-value or
# dependent-type proof, scientific target instance, information grant or run.
sl_c14a_has_target <- function(x) {
    if(!is.list(x))return(FALSE)
    if(identical(x$tag,"target_identity"))return(TRUE)
    any(vapply(x,sl_c14a_has_target,logical(1)))
}
sl_c14a_input <- function(a,kind,operations=list()) {
    need<-sl_c12a_need
    a<-sl_b_ungroup(a)
    need(!sl_c14a_has_target(a),"TEMPLATE_ROLE","target identity cannot be a mathematical input")
    # Scoped actual forms only. Do not reinterpret an unqualified name as
    # an ambient factor, observed value, or target truth.
    if(a$tag=="field"&&identical(a$object$tag,"name")){
        space<-a$object$name
        if(kind=="method" && space %in% names(operations))
            return(list(form="projection",namespace="operation",name=a$name,
                owner=operations[[space]],syntax=sl_ast_payload(a),status="pending_shared_port"))
        need(space %in% if(kind=="generator")"context"else c("context","observed"),
            "TEMPLATE_INPUT_PROFILE","explicit context or observed projection required")
        return(list(form="projection",namespace=space,name=a$name,syntax=sl_ast_payload(a),
            status="pending_source_type_and_authorization"))
    }
    if(a$tag %in% c("number","boolean")||
       (a$tag=="unary"&&a$operator %in% c("+","-")&&identical(a$operand$tag,"number")))
        return(list(form="literal",syntax=sl_ast_payload(a),status="pending_type_and_membership"))
    sl_c12a_fail("TEMPLATE_INPUT_PROFILE","direct projection or scalar literal actual required in this increment")
}
sl_c14a_bind <- function(source,profile,namespace,revision,study,rc1=FALSE) {
    need<-sl_c12a_need
    q<-sl_c12a_collect(source,profile,namespace,revision);reg<-q$index$registry
    study<-sl_i3_id(study)
    sk<-sl_key("study",sl_i3_path(namespace,"module",study),revision)
    root<-Filter(function(r)identical(r$study,sk),q$roots)
    need(length(root)==1L,"TEMPLATE_STUDY","one selected study required")
    root<-root[[1L]]
    module_scope<-sl_i3_path(namespace,"module")
    study_scope<-sl_i3_path(namespace,"study",study)
    operations<-if(rc1)setNames(root$auxiliary,vapply(root$auxiliary,function(k)
        sl_reg_get(reg,k,"operation")$payload$name,character(1)))else list()
    invocations<-list()
    for(key in c(root$B$G,root$B$M)){
        rec<-sl_reg_get(reg,key);x<-rec$payload
        if(!x$tag %in% c("generate_reference","method_reference"))next
        kind<-key$kind
        a<-sl_b_ungroup(x$expression)
        need(a$tag=="name"||(a$tag=="call"&&identical(a$callee$tag,"name")),
             "TEMPLATE_REFERENCE","direct reusable template reference required",key)
        name<-if(a$tag=="name")a$name else a$callee$name
        def<-sl_resolve(reg,q$index$authoring_aliases,module_scope,kind,name)
        d<-sl_reg_get(reg,def,kind)
        need(identical(d$payload$tag,if(kind=="generator")"generate_declaration"else"method_declaration"),
             "TEMPLATE_REFERENCE","matching module template definition required",key)
        # Verify the explicit I3A edge for direct references. Grouped
        # references are resolved here; never manufacture a syntax edge.
        if(x$expression$tag %in% c("name","call"))
            need(any(vapply(rec$dependencies,function(e)identical(e$relation,"template")&&identical(e$key,def),logical(1))),
                "TEMPLATE_REFERENCE","missing registered template dependency",key)
        slots<-Filter(function(z)z$tag %in% c("input_slot","target_slot"),d$payload$body)
        names(slots)<-vapply(slots,function(z)z$name,character(1))
        need(!anyDuplicated(names(slots)),"TEMPLATE_SLOT","ambiguous named formal interface",key)
        args<-if(a$tag=="call")a$arguments else list()
        if(a$tag=="name")
            need(!length(slots),"TEMPLATE_ARGUMENT","bare template has unbound requirements",key)
        need(all(vapply(args,function(z)!is.null(z$name),logical(1))),
            "TEMPLATE_ARGUMENT","all actual arguments must be explicitly named",key)
        an<-vapply(args,function(z)z$name,character(1))
        need(!anyDuplicated(an)&&setequal(an,names(slots)),
            "TEMPLATE_ARGUMENT","exactly one actual for each required formal",key)
        names(args)<-an
        bindings<-list()
        for(n in names(slots)){
            formal<-slots[[n]]
            actual<-sl_b_ungroup(args[[n]]$expression)
            if(formal$tag=="target_slot"){
                need(kind=="method"&&identical(actual$tag,"target_identity"),
                    "TEMPLATE_ROLE","formal target requires explicit target identity",key)
                tk<-sl_resolve(reg,q$index$authoring_aliases,study_scope,"target",actual$name)
                need(any(vapply(root$B$T,function(t)identical(t,tk),logical(1))),
                    "TEMPLATE_ROLE","target must belong to selected study",key)
                b<-list(form="target_identity",key=tk,syntax=sl_ast_payload(actual),
                        status="pending_carrier_context_and_scope")
            }else b<-sl_c14a_input(actual,kind,operations)
            bindings[[n]]<-list(formal=sl_ast_payload(formal),actual=b)
        }
        invocations[[sl_key_token(key)]]<-list(owner=key,definition=def,kind=kind,
            bindings=bindings,syntax=sl_ast_payload(x$expression),
            status="structurally_matched",typechecked=FALSE,authorization_granted=FALSE,
            target_instantiated=FALSE,sharing_authorized=FALSE)
    }
    ans<-list(schema="SimLang-C1.4A-template-binding-candidate-v0.1",declaration=q,study=sk,
         invocations=invocations,status="structural_template_candidate",
         scientific_ir=FALSE,scientific_admission=FALSE,authorization_granted=FALSE,
         runnable=FALSE,dispatch_authorized=FALSE)
    if(rc1)ans$operations<-operations
    ans
}
sl_c14a_check <- function(candidate,source,profile,namespace,revision,study) {
    sl_c12a_need(identical(candidate,sl_c14a_bind(source,profile,namespace,revision,study)),
        "TEMPLATE_REPLAY","template candidate differs from source reconstruction")
    invisible(TRUE)
}
