# W1B1: non-runnable structural plan for inline methods and named evaluations.
# Deliberately separate from the frozen scientific IR and execution interfaces.
sl_w1b_need <- function(ok, code, message) {
    if (!isTRUE(ok)) stop(structure(list(message=message, call=NULL, code=code),
        class=c('simlang_w1b_error','error','condition')))
}
sl_w1b_structure <- function(source, profile, namespace, revision, profile_kind='estimation') {
    need <- sl_w1b_need
    need(identical(profile_kind,'estimation')||identical(profile_kind,'hypothesis'),'DECLARATION_PROFILE','explicit supported declaration profile required')
    testing <- identical(profile_kind,'hypothesis')
    namespace <- sl_i3_id(namespace); revision <- sl_i3_id(revision)
    ast <- sl_parse(source, profile, 'module'); ds <- ast$tree$declarations
    need(length(ds)==1L && ds[[1L]]$tag=='study_declaration','MODULE_SCOPE','one inline study required in W1B1')
    d <- ds[[1L]]; bs <- d$body; tags <- vapply(bs, function(x)x$tag, character(1))
    required <- c('aims','design','generate','targets','evaluate','replication')
    need(all(tags %in% c(required,'inline_method')) && all(vapply(required,function(t)sum(tags==t)==1L,logical(1))), 'COMPONENT_SCOPE','inline singleton components and inline methods required')
    block <- function(t) bs[[match(t,tags)]]$body
    key <- function(kind,id) sl_key(kind,sl_i3_path(namespace,d$name,id),revision)
    study <- key('study','study')
    reserved <- c('context','observed','targets')
    # This is a name-resolution layer, not a replacement for domain elaboration.
    des <- block('design'); fac <- Filter(function(x)x$tag=='binding',des)
    need(length(fac)>0L && all(vapply(des,function(x)x$tag %in% c('binding','public'),logical(1))), 'DESIGN_SCOPE','literal factor declarations and public directives only')
    fn <- vapply(fac,function(x)x$name,character(1)); need(!anyDuplicated(fn)&&!any(fn %in% reserved),'DESIGN_NAMES','duplicate or reserved factor')
    for(x in fac) {
        need(!is.null(x$type),'FACTOR_TYPE','typed factor required'); a<-sl_b_ungroup(x$expression)
        v<-lapply(if(a$tag=='sequence')a$items else list(a),sl_f_literal)
        need(length(v)>0L,'FACTOR_VALUES','nonempty literal factor required')
    }
    pub <- unlist(lapply(Filter(function(x)x$tag=='public',des),function(x)x$names),use.names=FALSE)
    need(!anyDuplicated(pub)&&all(pub %in% fn),'PUBLIC_NAMES','invalid public projection')
    gen <- block('generate')
    need(length(gen)==2L&&gen[[1L]]$tag=='draw'&&gen[[2L]]$tag=='observe','GENERATOR_SCOPE','one draw and one observe required')
    xname <- gen[[1L]]$name
    need(!xname %in% c(fn,reserved)&&identical(gen[[2L]]$names,list(xname))&&!length(gen[[1L]]$parents),'OBSERVATION_SCOPE','one distinct unconditioned observed draw required')
    ts <- block('targets'); need(length(ts)==1L&&ts[[1L]]$tag=='target','TARGET_SCOPE','one target required')
    tn <- ts[[1L]]$name; tx <- sl_b_ungroup(ts[[1L]]$expression)
    if(testing) {
        a <- sl_b_ungroup(tx$left); b <- sl_b_ungroup(tx$right)
        need(!tn %in% c(fn,xname,reserved)&&identical(sl_b_type(ts[[1L]]$type)$domain,'Hypothesis')&&
             identical(tx$tag,'binary')&&identical(tx$operator,'==')&&
             identical(a$tag,'name')&&a$name %in% fn&&!a$name %in% pub,
             'HYPOTHESIS_SCOPE','exact private-factor equality predicate required')
        need(!is.null(sl_f_literal(b)$exact),'HYPOTHESIS_LITERAL','exact decimal comparator required')
    } else {
        need(!tn %in% c(fn,xname,reserved)&&tx$tag=='name'&&tx$name %in% fn&&!tx$name %in% pub,'TARGET_SCOPE','distinct private factor target required')
    }
    target <- key('target',tn)
    catalog <- sl_c_catalog()
    deferred <- c(sd=1L,quantile=2L,interval=2L)
    # Inspect direct calls before reference resolution. New calls are syntax-only
    # placeholders, never inserted in the registered mathematical catalog.
    check_calls <- function(a) {
        if(!is.list(a)) return(invisible(NULL))
        if(identical(a$tag,'call')) {
            cal<-sl_b_ungroup(a$callee)
            if(identical(cal$tag,'name')&&cal$name %in% names(deferred))
                need(sl_f_call(a,cal$name,deferred[[cal$name]]),'CALL_SHAPE','invalid deferred call shape')
        }
        for(y in a) if(is.list(y)) check_calls(y)
        invisible(NULL)
    }
    refs <- function(a, bindings, allow_deferred=FALSE) {
        check_calls(a); r <- sl_e_refs(a,bindings,catalog=catalog)
        for(i in r$issues) {
            ok <- allow_deferred && identical(i$code,'UNRESOLVED_CALL_CONTRACT') && identical(i$syntax$tag,'name') && i$syntax$name %in% names(deferred)
            # A local name cannot impersonate an unresolved library callable.
            if(ok) ok <- !any(vapply(bindings,function(b)identical(b$path,list(i$syntax$name)),logical(1)))
            need(ok,'REFERENCE_REFUSAL',paste('unresolved or unsupported reference:',i$code))
        }
        r
    }
    fb <- function(n) sl_e_binding(list(n),sl_i3_path('factor',n))
    gb <- lapply(fn,fb); g <- gen[[1L]]
    need(sl_f_call(g$law,'Normal',2L)&&!is.null(g$count)&&g$count$tag=='name'&&g$count$name %in% fn,'DRAW_SCOPE','Normal draw with factor count required')
    gr <- list(law=refs(g$law,gb),count=refs(g$count,gb))
    mb <- c(lapply(pub,fb),lapply(pub,function(n)sl_e_binding(list('context',n),sl_i3_path('factor',n))),list(sl_e_binding(list(xname),sl_i3_path('observation',xname)),sl_e_binding(list('observed',xname),sl_i3_path('observation',xname))))
    methods <- list(); ports <- list()
    for(m in bs[tags=='inline_method']) {
        need(!m$name %in% c(fn,xname,tn,reserved),'METHOD_NAME','method collides with interface name')
        mk<-key('method',m$name); env<-mb; locals<-list(); outs<-list(); seen<-character()
        for(s in m$body) {
            need(s$tag %in% c('binding','output')&&!s$name %in% c(seen,fn,xname,tn,reserved),'METHOD_SCOPE','duplicate, reserved or unsupported method declaration')
            seen<-c(seen,s$name); node<-sl_i3_path('method',m$name,s$name)
            r<-refs(s$expression,env,TRUE)
            if(s$tag=='binding') {
                need(is.null(s$type),'LOCAL_SCOPE','untyped sequential local required')
                locals[[s$name]]<-list(node=node,syntax=sl_ast_payload(s),references=r)
                env<-c(env,list(sl_e_binding(list(s$name),node)))
            } else {
                role<-if(testing) {if(sl_f_call(s$type,'TestDecision',1L))'TestDecision'else NULL} else if(sl_f_call(s$type,'Estimate',1L))'Estimate' else if(sl_f_call(s$type,'ConfidenceSet',1L))'ConfidenceSet' else NULL
                need(!is.null(role),'ROLE_SCOPE','role outside selected declaration profile')
                a<-sl_b_ungroup(s$type)$arguments[[1L]]$expression
                need(a$tag %in% c('name','target_identity')&&identical(a$name,tn),'TARGET_ALIGNMENT','declared target identity required')
                port<-list(producer=mk,output=s$name)
                record<-list(port=port,node=node,role=role,target=target,syntax=sl_ast_payload(s),references=r,admission='not_established')
                outs[[s$name]]<-record;ports[[sl_i3_path(m$name,s$name)]]<-record
            }
        }
        need(length(outs)>0L,'OUTPUT_SCOPE','method needs an output')
        methods[[m$name]]<-list(key=mk,locals=locals,outputs=outs,sequence=as.list(seen))
    }
    # Named evaluations resolve by identity, not source order. Only a bounded
    # evaluation vocabulary is structurally recognized; no metric is evaluated.
    es<-block('evaluate'); need(length(es)>0L&&all(vapply(es,function(e)e$tag=='evaluation'&&!is.null(e$name),logical(1))),'EVALUATION_SCOPE','named evaluations required')
    en<-vapply(es,function(e)e$name,character(1));need(!anyDuplicated(en),'EVALUATION_NAMES','duplicate evaluation')
    ev<-list()
    for(e in es) {
        a<-sl_b_ungroup(e$expression); op<-if(a$tag=='call'&&a$callee$tag=='name')a$callee$name else ''
        arity<-if(testing)c(rejection_rate=1L,size=1L,power=1L,paired_difference=2L)else c(bias=1L,rmse=1L,coverage=1L,paired_difference=2L,mcse=1L)
        need(op %in% names(arity)&&sl_f_call(a,op,arity[[op]]),'EVALUATION_CALL','unsupported evaluation form')
        args<-lapply(a$arguments,function(q)sl_b_ungroup(q$expression)); operands<-list(); deps<-character()
        if(op %in% c('bias','rmse','coverage','rejection_rate','size','power')) {
            f<-args[[1L]]; need(f$tag=='field'&&f$object$tag=='name','PORT_REFERENCE','qualified method output required')
            p<-ports[[sl_i3_path(f$object$name,f$name)]]
            need(!is.null(p)&&p$role==(if(testing)'TestDecision'else if(op=='coverage')'ConfidenceSet' else 'Estimate'),'PORT_ROLE','unresolved or incompatible port role')
            operands<-list(p$port)
        } else {
            need(all(vapply(args,function(q)q$tag=='name'&&q$name %in% en,logical(1))),'EVALUATION_REFERENCE','named evaluation operand required')
            deps<-vapply(args,function(q)q$name,character(1)); operands<-lapply(deps,function(n)key('evaluation',n))
        }
        ev[[e$name]]<-list(key=key('evaluation',e$name),operation=op,operands=operands,dependencies=as.list(deps),status='unqualified')
    }
    order<-character(); pending<-en
    while(length(pending)) {
        ready<-pending[vapply(pending,function(n)all(unlist(ev[[n]]$dependencies,use.names=FALSE) %in% order),logical(1))]
        need(length(ready)>0L,'EVALUATION_CYCLE','cyclic evaluation dependencies')
        order<-c(order,ready);pending<-setdiff(pending,ready)
    }
    # Deliberately no scientific applicability/type/admission or execution claim.
    list(schema=if(testing)'SimLang-W2B1-structure-v0.1'else'SimLang-W1B1-structure-v0.1',status='structural_candidate',runnable=FALSE,dispatch_authorized=FALSE,
         study=study,source=source,ast=ast,public=as.list(pub),observed=xname,target=target,generator_references=gr,
         methods=methods,evaluations=ev,evaluation_order=as.list(order),
         limitations=c('no_general_scientific_IR','no_domain_or_replication_validation','no_new_operation_contracts','no_admission','no_execution'))
}
