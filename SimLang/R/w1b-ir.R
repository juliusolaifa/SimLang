# W1B3: revision-bound static declaration registry and execution blockers.
# No new mathematical operations, evidence admission or dispatch.
sl_w1b_ir <- function(source, profile, namespace, revision, profile_kind='estimation') {
    need <- sl_w1b_need
    s <- sl_w1b_semantics(source,profile,namespace,revision,profile_kind)
    testing <- identical(profile_kind,'hypothesis')
    z <- s$structure; sk <- z$study; scope <- sl_key_token(sk)
    d <- z$ast$tree$declarations[[1L]]; bs <- d$body
    tags <- vapply(bs,function(x)x$tag,character(1))
    block <- function(t) bs[[match(t,tags)]]
    key <- function(kind,id) sl_key(kind,sl_i3_path(namespace,d$name,id),revision)
    ak <- key('aim','aims'); dk <- key('design','design'); gk <- key('generator','generate'); rk <- key('replication','replication')
    reg <- sl_registry(namespace)
    put <- function(k,p,edges=list()) {reg <<- sl_reg_add(reg,sl_record(k,p,edges)); invisible(k)}
    for(rec in sl_c_registry()$records) reg <- sl_reg_add(reg,rec)
    put(ak,sl_ast_payload(block('aims')))
    put(dk,list(syntax=sl_ast_payload(block('design')),public=z$public))
    put(gk,list(syntax=sl_ast_payload(block('generate')),observation=z$observed),list(sl_edge('data',dk)))
    put(z$target,s$target_contract,list(sl_edge('data',dk)))
    for(m in bs[tags=='inline_method']) {
        sm <- z$methods[[m$name]]
        put(sm$key,list(syntax=sl_ast_payload(m),outputs=lapply(sm$outputs,function(o)list(port=o$port,role=o$role,target=o$target))),list(sl_edge('data',gk),sl_edge('descriptive',z$target)))
    }
    for(n in unlist(z$evaluation_order,use.names=FALSE)) {
        e <- z$evaluations[[n]]
        keys <- if(length(e$dependencies)) e$operands else list(e$operands[[1L]]$producer,z$target)
        tokens <- vapply(keys,sl_key_token,character(1)); keys <- keys[!duplicated(tokens)]
        put(e$key,list(operation=e$operation,operands=e$operands,population=s$evaluations[[n]]$population),lapply(keys,function(k)sl_edge('data',k)))
    }
    put(rk,s$replication)
    B <- list(A=list(ak),D=list(dk),G=list(gk),T=list(z$target),M=unname(lapply(z$methods,function(m)m$key)),E=unname(lapply(z$evaluations,function(e)e$key)),R=list(rk))
    put(sk,list(name=d$name,responsibilities=B,source=sl_ast_payload(d)),lapply(unlist(B,recursive=FALSE,use.names=FALSE),function(k)sl_edge('descriptive',k)))
    sl_reg_check(reg)
    req <- list(); candidates <- list(); scenarios <- list()
    add <- function(id,k,code,stage,detail=list()) {
        req[[length(req)+1L]] <<- sl_e_requirement(id,scope,k,list(code=code,detail=detail),'execution_capability',stage,list('execution'),bases=list('qualified_capability'))
    }
    import <- function(x,k,id,stage) {
        if(!is.null(x$contract)) {
            b <- sl_e_import_expression(x$contract,scope,k,id,stage,list('execution'),list('mechanical','analytical','declared_assumption'))
            req <<- c(req,b$requirements); candidates <<- c(candidates,b$reported_candidates)
            for(o in x$contract$operations) sl_reg_get(reg,sl_key('operation',sl_i3_path(o$form,o$id),o$revision))
        }
        for(j in seq_along(x$pending)) {
            o <- x$pending[[j]]
            add(sl_i3_path(id,'pending',as.character(j)),k,o$code,'preflight',list(operation=o$operation,syntax=o$syntax))
        }
        # Independent checked subexpressions under a blocked parent retain their contracts.
        for(j in seq_along(x$children)) {
            child <- x$children[[j]]
            # Pending occurrences are recorded at the owning expression above.
            child$pending <- list()
            import(child,k,sl_i3_path(id,'child',as.character(j)),stage)
        }
    }
    for(sc in s$scenarios) {
        sid <- sc$id
        identity <- sl_d_instance(reg,z$target,sc$design[names(s$target_contract$context_schema)],sl_d_scope(sk,sid))
        import(sc$draw$law,gk,sl_i3_path(sid,'law'),'scenario')
        import(sc$draw$count_contract,gk,sl_i3_path(sid,'count'),'scenario')
        methods <- list()
        for(n in names(sc$methods)) {
            m <- sc$methods[[n]]; sm <- z$methods[[n]]
            need(identical(m$key,sm$key)&&identical(names(m$outputs),names(sm$outputs))&&identical(names(m$locals),names(sm$locals)),'IR_ALIGNMENT','method alignment failed')
            for(l in names(m$locals)) import(m$locals[[l]],m$key,sl_i3_path(sid,n,'local',l),'post_realization')
            outputs <- list()
            for(l in names(m$outputs)) {
                o <- m$outputs[[l]]; so <- sm$outputs[[l]]
                need(identical(o$port,so$port)&&identical(o$target,z$target)&&identical(o$role,so$role),'IR_ALIGNMENT','port alignment failed')
                port <- sl_d_port(reg,m$key,l); id <- sl_i3_path(sid,n,'output',l)
                import(o$expression,m$key,id,'post_realization')
                add(sl_i3_path(id,'admission'),m$key,'OUTCOME_ADMISSION_PENDING','evaluation')
                if(o$role=='ConfidenceSet') add(sl_i3_path(id,'procedure'),m$key,'CONFIDENCE_PROCEDURE_PENDING','preflight')
                if(o$role=='TestDecision') add(sl_i3_path(id,'procedure'),m$key,'TEST_PROCEDURE_PENDING','preflight')
                outputs[[l]] <- list(port=port,target_instance=identity,role=o$role,admission='not_established')
            }
            methods[[n]] <- outputs
        }
        for(n in names(s$evaluations)) add(sl_i3_path(sid,'evaluation',n),s$evaluations[[n]]$key,'EVALUATION_APPLICABILITY_PENDING','evaluation')
        scenarios[[length(scenarios)+1L]] <- list(id=sid,target=identity,ports=methods)
    }
    add(sl_i3_path(scope,'backend'),gk,'GENERAL_EXECUTION_PENDING','preflight')
    gate <- sl_e_gate(scope,'execution','preflight',req)
    need(identical(gate$status,'blocked'),'IR_GATE','unqualified candidate must be blocked')
    list(schema=if(testing)'SimLang-W2B1-static-v0.1'else'SimLang-W1B3-static-v0.1',status='integrated_static_candidate',runnable=FALSE,dispatch_authorized=FALSE,
         ir=list(v=if(testing)'W2B1-static-v0.1'else'W1B3-static-v0.1',s=sk,rho=reg,B=B),semantic=s,scenarios=scenarios,requirements=req,reported_candidates=candidates,gate=gate)
}
# Replay from separately provided source and revision; not authentication.
sl_w1b_ir_check <- function(candidate,source,profile,namespace,revision) {
    expected <- sl_w1b_ir(source,profile,namespace,revision)
    sl_w1b_need(identical(candidate,expected),'IR_REPLAY','static IR differs from reconstruction')
    invisible(TRUE)
}
