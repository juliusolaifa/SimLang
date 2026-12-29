# C1.2C: source-bound static generator bindings on the common declaration layer.
# The direct stochastic-parent frontier is structural, not a realized law,
# a randomization request, or an authorization grant.
sl_c12c_resolve <- function(source,profile,namespace,revision,name,kind="template") {
    q<-sl_c12a_collect(source,profile,namespace,revision)
    need<-sl_c12a_need
    name<-sl_i3_id(name)
    need(kind %in% c("template","inline"),"GENERATOR_PROFILE","explicit template or inline scope required")
    ds<-sl_parse(source,profile,"module")$tree$declarations
    hits<-Filter(function(d)identical(d$name,name)&&identical(d$tag,
         if(kind=="template")"generate_declaration"else"study_declaration"),ds)
    need(length(hits)==1L,"GENERATOR_PROFILE","one selected source declaration required")
    d<-hits[[1L]];premises<-list();root<-NULL
    if(kind=="template") {
        g<-d;key<-sl_key("generator",sl_i3_path(namespace,"module",name),revision)
        premises<-Filter(function(x)x$tag=="input_slot",g$body)
    } else {
        root_key<-sl_key("study",sl_i3_path(namespace,"module",name),revision)
        roots<-Filter(function(r)identical(r$study,root_key),q$roots)
        need(length(roots)==1L,"GENERATOR_PROFILE","selected study root required")
        root<-roots[[1L]]
        gs<-Filter(function(x)x$tag=="generate",d$body)
        designs<-Filter(function(x)x$tag=="design",d$body)
        need(length(gs)==1L&&length(designs)==1L,"GENERATOR_PROFILE","inline generator and design required; template instantiation separate")
        g<-gs[[1L]];key<-root$B$G[[1L]]
        premises<-Filter(function(x)x$tag=="binding",designs[[1L]]$body)
    }
    rec<-sl_reg_get(q$index$registry,key,"generator")
    need(identical(rec$payload,sl_i3_canonical(sl_ast_payload(g))),"GENERATOR_SOURCE","source and registry mismatch")
    env<-list();inputs<-list();entries<-list();draws<-list();refs<-list();frontier<-list();projection<-NULL
    sorted<-function(x)sort(unique(as.character(x)),method="radix")
    add<-function(n,t,id,parents){
        need(!n %in% names(env),"DUPLICATE_LOCAL","immutable generator binding already exists",key)
        env[[n]]<<-sl_c_binding(t,authorized=TRUE)
        refs[[length(refs)+1L]]<<-sl_e_binding(list(n),id)
        frontier[[n]]<<-parents
    }
    for(x in premises){
        need(!is.null(x$type),"GENERATOR_PROFILE","typed input or design premise required",key)
        t<-sl_b_type(x$type)
        need(sl_c12b_scalar(t),"GENERATOR_PROFILE","scalar input premise required",key)
        id<-sl_i3_path(sl_key_token(key),"premise",x$name)
        add(x$name,t,id,character())
        inputs[[x$name]]<-list(id=id,type=t,syntax=sl_ast_payload(x),status="conditional_unbound_premise")
    }
    # Reuse reference extraction and typing independently. An unresolved
    # reference or unguarded proven domain violation cannot be hidden by aliasing.
    inspect<-function(a,mode="value"){
        rr<-sl_e_refs(a,refs,mode=mode)
        need(!length(rr$issues),"GENERATOR_REFERENCE","unresolved or unsupported generator reference",key)
        st<-sl_c_infer(a,env)
        for(o in st$obligations)need(o$status!="violated"||length(o$guards)>0L,"LOCAL_DOMAIN",o$code,key)
        names_read<-vapply(rr$references,function(r)r$path[[1L]],character(1))
        list(contract=st,references=rr,parents=sorted(unlist(frontier[names_read],use.names=FALSE)))
    }
    for(i in seq_along(g$body)){
        x<-g$body[[i]]
        if(x$tag=="input_slot")next
        need(is.null(projection),"GENERATOR_OBSERVE","observe must be final",key,as.integer(i))
        if(x$tag=="observe"){
            nn<-unlist(x$names,use.names=FALSE)
            need(length(nn)>0L&&!anyDuplicated(nn)&&all(nn %in% names(env)),"GENERATOR_OBSERVE","unique declared observed names required",key)
            projection<-setNames(lapply(nn,function(n)list(type=env[[n]]$type,parents=frontier[[n]],status="declared_projection_only")),nn)
            next
        }
        need(x$tag %in% c("binding","draw"),"GENERATOR_PROFILE","unsupported generator statement",key)
        n<-x$name;id<-sl_i3_path(sl_key_token(key),"local",n)
        if(x$tag=="binding"){
            a<-inspect(x$expression);t<-a$contract$type
            need(t$kind %in% c("scalar","array","distribution"),"GENERATOR_PROFILE","registered scalar, array or descriptor alias required",key)
            ann<-if(is.null(x$type))list(type=t,status="inferred",basis="expression_contract")else {
                need(sl_c12b_scalar(t),"GENERATOR_PROFILE","typed aliases limited to scalar annotations in this increment",key)
                sl_c12b_annotation(x,t)
            }
            add(n,ann$type,id,a$parents)
            entries[[n]]<-list(id=id,owner=key,position=as.integer(i),form="alias",
                syntax=sl_ast_payload(x),type=ann$type,annotation=ann,expression=a,
                parents=a$parents,randomization_requested=FALSE,value=NULL)
        }else{
            law<-inspect(x$law,"stochastic");lt<-law$contract$type
            need(identical(lt$kind,"distribution")&&sl_c12b_scalar(lt$sample),"GENERATOR_PROFILE","registered scalar-carrier law descriptor required",key)
            count<-NULL;dim<-NULL;t<-lt$sample;parents<-law$parents
            if(!is.null(x$count)){
                count<-inspect(x$count,"stochastic")
                need(sl_c_scalar_numeric(count$contract$type),"GENERATOR_COUNT","scalar numeric count contract required",key)
                denv<-lapply(Filter(function(b)sl_c12b_scalar(b$type),env),function(b)
                    sl_b_dim_binding(b$type$domain,authorized=TRUE))
                dim<-sl_b_dimension(x$count,denv,positive=FALSE)
                t<-sl_c_type(lt$sample$domain,list(dim))
                parents<-sorted(c(parents,count$parents))
            }
            if(length(x$parents)){
                asserted<-unlist(x$parents,use.names=FALSE)
                need(!anyDuplicated(asserted)&&identical(sorted(asserted),parents),"GENERATOR_PARENTS","asserted direct stochastic parents differ from derived frontier",key)
            }
            # A draw is a new frontier node; its own upstream parents remain in
            # the draw record. Deterministic aliases do not create a draw node.
            add(n,t,id,n)
            draws[[n]]<-list(id=id,owner=key,position=as.integer(i),law=law,count=count,dimension=dim,
                parents=parents,type=t,status="unrealized_draw_contract")
            entries[[n]]<-list(id=id,owner=key,position=as.integer(i),form="draw",
                syntax=sl_ast_payload(x),type=t,parents=parents,randomization_requested=FALSE,value=NULL)
        }
    }
    need(!is.null(projection),"GENERATOR_OBSERVE","explicit observed projection required",key)
    list(schema="SimLang-C1.2C-static-generator-candidate-v0.1",declaration=q,owner=key,root=root,
         inputs=inputs,entries=entries,draws=draws,observed=projection,
         private_names=setdiff(names(env),names(projection)),pending=q$pending,
         status="conditional_static_candidate",scientific_ir=FALSE,scientific_admission=FALSE,
         authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c12c_check <- function(candidate,source,profile,namespace,revision,name,kind="template") {
    sl_c12a_need(identical(candidate,sl_c12c_resolve(source,profile,namespace,revision,name,kind)),
                 "GENERATOR_REPLAY","candidate differs from source-bound reconstruction")
    invisible(TRUE)
}
