# W1B2: scenario-bound semantic candidate, deliberately not executable.
# Reuse the inherited exact factor and expression contracts. No assumed result
# type for a deferred operation or any expression depending on one.
sl_w1b_semantics <- function(source, profile, namespace, revision, profile_kind='estimation') {
    need <- sl_w1b_need
    p <- sl_w1b_structure(source,profile,namespace,revision,profile_kind)
    testing <- identical(profile_kind,'hypothesis')
    d <- p$ast$tree$declarations[[1L]]; bs <- d$body
    tags <- vapply(bs,function(x)x$tag,character(1))
    block <- function(t) bs[[match(t,tags)]]$body
    mn <- vapply(bs[tags=='inline_method'],function(m)m$name,character(1))
    need(length(mn)>0L&&!anyDuplicated(mn),'METHOD_NAMES','unique methods required')
    factors <- list()
    for (x in Filter(function(x)x$tag=='binding',block('design'))) {
        t <- sl_b_type(x$type); need(sl_d_numeric_scalar(t),'FACTOR_TYPE','numeric scalar factor required')
        a <- sl_b_ungroup(x$expression)
        v <- lapply(if(a$tag=='sequence')a$items else list(a),sl_f_literal)
        need(all(vapply(v,function(z)sl_b_membership(t,z)$status=='satisfied',logical(1))),'FACTOR_DOMAIN','factor membership not established')
        need(!anyDuplicated(lapply(v,function(z)z$exact)),'FACTOR_DUPLICATE','duplicate exact factor values')
        factors[[x$name]] <- list(type=t,values=v)
    }
    draw <- block('generate')[[1L]]; nn <- draw$count$name
    need(identical(factors[[nn]]$type$domain,'PositiveInteger'),'COUNT_TYPE','positive integer count declaration required')
    target <- block('targets')[[1L]]; tx <- sl_b_ungroup(target$expression)
    if(testing) {
        truthname <- sl_b_ungroup(tx$left)$name; tt <- sl_c_type('Boolean')
        tc <- sl_d_target_contract('hypothesis',tt,sl_ast_payload(target$expression),
                setNames(list(factors[[truthname]]$type),truthname),'scenario','original','scalar')
    } else {
        truthname <- tx$name; tt <- sl_b_type(target$type)
        need(sl_d_numeric_scalar(tt)&&sl_c_implies(factors[[truthname]]$type$domain,tt$domain),'TARGET_TYPE','target carrier incompatible')
        tc <- sl_d_target_contract('estimand',tt,sl_ast_payload(target$expression),setNames(list(factors[[truthname]]$type),truthname),'scenario','original','scalar')
    }
    rep <- block('replication'); rn <- vapply(rep,function(x)if(is.null(x$name))''else x$name,character(1))
    need(length(rep)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rep,function(x)x$tag=='binding'&&is.null(x$type),logical(1))),'REPLICATION_PROFILE','fixed seed and replicate count required')
    seed <- sl_f_integer(sl_f_literal(rep[[match('seed',rn)]]$expression),2147483647L,FALSE)
    reps <- sl_f_integer(sl_f_literal(rep[[match('replicates',rn)]]$expression))
    combos <- list(list())
    for(n in names(factors)) {
        need(length(combos)*length(factors[[n]]$values)<=256L,'SCENARIO_BUDGET','inherited static expansion budget')
        nexts <- list(); for(cv in combos)for(v in factors[[n]]$values){cc<-cv;cc[[n]]<-v;nexts[[length(nexts)+1L]]<-cc}; combos<-nexts
    }
    catalog <- sl_c_catalog()
    known <- function(a,e) {
        z <- sl_c_infer(a,e,catalog)
        for(o in z$obligations) need(o$status!='violated'||length(o$guards)>0L,'DOMAIN_VIOLATION',o$code)
        list(status='static_contract_candidate',type=z$type,contract=z,pending=list())
    }
    # A deliberately narrow expression traversal. Validate all independent known
    # subtrees, but never invent types or operation contracts for blocked parents.
    infer <- function(a,e,blocked) {
        a<-sl_b_ungroup(a); tag<-a$tag
        if(tag=='name'&&a$name %in% names(blocked)) return(list(status='unresolved',type=NULL,contract=NULL,pending=blocked[[a$name]]))
        deferred <- tag=='call'&&a$callee$tag=='name'&&a$callee$name %in% c('sd','quantile','interval')
        children <- switch(tag,call=lapply(a$arguments,function(x)x$expression),binary=list(a$left,a$right),unary=list(a$operand),superscript_power=list(a$base),number=list(),boolean=list(),name=list(),NULL)
        need(!is.null(children),'EXPRESSION_PROFILE','expression outside W1B2 semantic traversal')
        parts<-lapply(children,infer,e=e,blocked=blocked)
        pending<-unlist(lapply(parts,function(x)x$pending),recursive=FALSE,use.names=FALSE)
        if(deferred) pending<-c(pending,list(list(code='OPERATION_CONTRACT_PENDING',operation=a$callee$name,syntax=sl_ast_payload(a))))
        if(length(pending)) return(list(status='unresolved',type=NULL,contract=NULL,pending=pending,children=parts))
        known(a,e)
    }
    scenarios <- list()
    for(cv in combos) {
        parts <- list('scenario'); for(n in sort(names(cv),method='radix')) {z<-cv[[n]]$exact;parts<-c(parts,list(n,factors[[n]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        sid <- do.call(sl_i3_path,parts)
        ge <- lapply(names(factors),function(n)sl_c_binding(factors[[n]]$type,cv[[n]],TRUE));names(ge)<-names(factors)
        law <- known(draw$law,ge); count <- known(draw$count,ge)
        if(testing)need(identical(known(target$expression,ge)$type,tt),'HYPOTHESIS_TYPE','Boolean predicate required')
        N <- sl_f_integer(cv[[nn]])
        extent <- sl_b_dimension(draw$count,setNames(list(sl_b_dim_binding(factors[[nn]]$type$domain,cv[[nn]],TRUE)),nn),positive=TRUE)
        need(extent$status=='satisfied'&&extent$value==N,'COUNT_TYPE','extent unresolved')
        xt <- sl_c_type('Real',list(extent)); methods <- list()
        for(m in bs[tags=='inline_method']) {
            e <- ge[unlist(p$public,use.names=FALSE)]; e[[draw$name]]<-sl_c_binding(xt,authorized=TRUE)
            blocked<-list(); locals<-list(); outputs<-list()
            for(s in m$body) {
                z<-infer(s$expression,e,blocked)
                if(s$tag=='binding') {
                    locals[[s$name]]<-z
                    if(z$status=='unresolved') blocked[[s$name]]<-z$pending else e[[s$name]]<-sl_c_binding(z$type,authorized=TRUE)
                } else {
                    port<-p$methods[[m$name]]$outputs[[s$name]]
                    if(port$role=='Estimate'&&!is.null(z$type)) need(sl_d_numeric_scalar(z$type),'ESTIMATE_TYPE','numeric scalar estimate required')
                    if(port$role=='ConfidenceSet'&&!is.null(z$type)) need(FALSE,'CONFIDENCE_TYPE','known mathematical carrier is not an interval contract in this profile')
                    # Confidence-set admission and procedure/level contracts are not inferred here.
                    outputs[[s$name]]<-list(port=port$port,target=port$target,role=port$role,expression=z,admission='not_established',procedure_contract='pending')
                }
            }
            methods[[m$name]]<-list(key=p$methods[[m$name]]$key,locals=locals,outputs=outputs)
        }
        scenarios[[length(scenarios)+1L]]<-list(id=sid,design=cv,draw=list(count=N,type=xt,law=law,count_contract=count),target=list(key=p$target,type=tt,definition=tc),methods=methods)
    }
    # Scoped evaluation contracts, not computed metrics. In this profile pairing
    # is admitted structurally only for two coverage requests; population and
    # actual paired outcomes still require scientific validation.
    ev<-list()
    for(n in unlist(p$evaluation_order,use.names=FALSE)) {
        x<-p$evaluations[[n]]; dep<-unlist(x$dependencies,use.names=FALSE); op<-x$operation
        if(op=='paired_difference')need(length(dep)==2L&&all(vapply(dep,function(k)ev[[k]]$operation==(if(testing)'rejection_rate'else'coverage'),logical(1))),'EVALUATION_TYPE','paired profile requires two compatible marginal requests')
        if(op=='mcse')need(length(dep)==1L&&ev[[dep[1L]]]$operation=='paired_difference','EVALUATION_TYPE','MCSE profile requires paired difference')
        ev[[n]]<-c(x,list(result_type=sl_c_type(switch(op,coverage='Probability',rejection_rate='Probability',size='Probability',power='Probability',rmse='NonnegativeReal',mcse='NonnegativeReal','Real')),population=switch(op,size='null',power='alternative','eligible'),applicability='unresolved',realization='not_established'))
    }
    list(schema=if(testing)'SimLang-W2B1-semantic-v0.1'else'SimLang-W1B2-semantic-v0.1',status='semantic_candidate',runnable=FALSE,dispatch_authorized=FALSE,structure=p,factors=factors,target_contract=tc,scenarios=scenarios,replication=list(seed=seed,replicates=reps,scope='per_scenario',policy='fixed'),evaluations=ev,limitations=c('not_general_IR','no_deferred_operation_types','no_confidence_procedure_contract','no_admission','no_execution'))
}
