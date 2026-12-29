# W1D2: source-driven realization of supplied observations, not generator custody.
sl_w1d2_realize <- function(source,profile,namespace,revision,metadata,scenario,replicate,sample) {
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    sl_w1d2_realize_validated(p,source,profile,scenario,replicate,sample)
}
# Internal only: p must be constructed in the current trusted call.
sl_w1d2_realize_validated <- function(p,source,profile,scenario,replicate,sample,selected_methods=NULL) {
    need <- sl_w1b_need
    testing <- identical(p$schema,'SimLang-W2B1-hypothesis-contracts-v0.1')
    profile_kind <- if(testing)'hypothesis'else'estimation'
    sem <- p$static$semantic; structure <- sem$structure
    ix <- which(vapply(sem$scenarios,function(s)identical(s$id,scenario),logical(1)))
    need(length(ix)==1L,'METHOD_SCENARIO','registered scenario required')
    replicate <- sl_5a_int(replicate,1L,sem$replication$replicates)
    sc <- sem$scenarios[[ix]]; roles <- p$scenarios[[ix]]$roles
    need(identical(p$scenarios[[ix]]$id,scenario),'METHOD_SCENARIO','role alignment')
    need(is.double(sample)&&is.null(attributes(sample))&&length(sample)==sc$draw$count&&all(is.finite(sample)), 'METHOD_SAMPLE','finite plain binary64 sample of registered extent required')
    env <- list(); inputs <- list()
    for(n in unlist(structure$public,use.names=FALSE)) {
        t <- sem$factors[[n]]$type
        o <- sl_a4_realize(t,list(sc$design[[n]]$literal),'literal',paste0('factor:',n))
        need(o$status=='Available'&&identical(o$payload$items[[1L]]$relation,'exact'),'METHOD_FACTOR','exact public factor required')
        env[[n]] <- sl_c_binding(t,authorized=TRUE);inputs[[n]] <- o
    }
    n <- structure$observed;t <- sc$draw$type
    env[[n]] <- sl_c_binding(t,authorized=TRUE)
    inputs[[n]] <- sl_a4_realize(t,as.list(sample),'native',n,as.integer(length(sample)))
    base <- sl_e4_start(env,inputs,profile)
    need(identical(base$schema,'SimLang-I4E-session-v0.1'),'METHOD_SESSION','invalid base session')
    unit <- list(study=p$study,scenario=scenario,replicate=replicate)
    obs <- list(unit=unit,draw=n,bits=as.list(vapply(sample,sl_a4_hex,character(1),USE.NAMES=FALSE)),custody='caller_supplied_not_generator_verified')
    methods <- list()
    source_text <- rawToChar(source); Encoding(source_text) <- "UTF-8"
    ds <- structure$ast$tree$declarations[[1L]]$body
    declarations <- Filter(function(x)x$tag=='inline_method',ds)
    if(!is.null(selected_methods)){
        inventory <- vapply(declarations,function(m)m$name,character(1))
        need(!testing&&is.character(selected_methods)&&is.null(attributes(selected_methods))&&
             length(selected_methods)>=1L&&!anyNA(selected_methods)&&!anyDuplicated(selected_methods)&&
             all(selected_methods %in% inventory),'METHOD_SELECTION','explicit distinct estimation methods required')
        declarations <- Filter(function(m)m$name %in% selected_methods,declarations)
    }
    for(m in declarations) {
        s <- sl_w1c4_start(base,profile); outputs <- list(); failure <- NULL
        for(stmt in m$body) {
            if(stmt$tag=='binding'&&!is.null(failure))next
            text <- sl_5d_text(source_text,stmt$expression)
            if(stmt$tag=='binding') {
                a <- if(testing)sl_w1c4_bind(s,stmt$name,text,profile,profile_kind)else sl_w1c4_bind(s,stmt$name,text,profile)
                if(identical(a$status,'Committed'))s <- a$session else failure <- a
            } else {
                role <- roles[[m$name]][[stmt$name]]
                sl_d_role_check(p$static$ir$rho,role)
                r <- if(is.null(failure)) {
                    if(testing)sl_w2b2_decide_local(s,text,profile,paste0('output:',stmt$name))else
                        sl_w1c4_evaluate(s,text,profile,id=paste0('output:',stmt$name))
                } else NULL
                disposition <- if(is.null(r))'Blocked'else r$status
                if(identical(disposition,'Available')) {
                    ok <- if(testing)identical(role$role,'TestDecision')&&identical(r$schema,'SimLang-W2B2-decision-preview-v0.1')&&is.logical(r$decision)&&length(r$decision)==1L&&!is.na(r$decision) else if(role$role=='Estimate')sl_c_scalar_numeric(r$outcome$type) else identical(r$outcome$schema,'SimLang-W1C4-interval-preview-v0.1')
                    need(ok,'METHOD_OUTPUT','mathematical result incompatible with declared role')
                }
                outputs[[stmt$name]] <- list(unit=unit,port=role$qualifiers$port,role=role,source=text,status=disposition,result=r,blocked_by=failure,admission='not_established')
            }
        }
        methods[[m$name]] <- list(key=structure$methods[[m$name]]$key,session=s,outputs=outputs)
    }
    list(schema=if(!is.null(selected_methods))'SimLang-W5D1-selected-method-candidate-v0.1'else if(testing)'SimLang-W2B2-method-candidate-v0.1'else'SimLang-W1D2-method-candidate-v0.1',unit=unit,source_sha256=p$source_sha256,observation=obs,methods=methods,admission='not_established',runnable=FALSE,dispatch_authorized=FALSE)
}
sl_w1d2_check <- function(candidate,source,profile,namespace,revision,metadata,scenario,replicate,sample) {
    sl_w1b_need(identical(candidate,sl_w1d2_realize(source,profile,namespace,revision,metadata,scenario,replicate,sample)),'METHOD_REPLAY','method candidate differs from reconstruction')
    invisible(TRUE)
}
