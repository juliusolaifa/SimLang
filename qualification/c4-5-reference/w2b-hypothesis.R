# W2B1: source-bound static hypothesis, decision and population contracts.
# Exact private factor equality, fixed Normal observed data, explicit nominal
# metadata and strict two-sided threshold syntax. No calibration or execution.
sl_w2b1_contracts <- function(source,profile,namespace,revision,metadata) {
    need <- sl_w1b_need
    z <- sl_w1b_ir(source,profile,namespace,revision,'hypothesis')
    s <- z$semantic; p <- s$structure; reg <- z$ir$rho
    sha <- digest::digest(source,algo='sha256',serialize=FALSE)
    sl_c3_procedure_metadata(source,p$study,metadata,'hypothesis')
    d <- p$ast$tree$declarations[[1L]]; bs <- d$body
    tags <- vapply(bs,function(x)x$tag,character(1))
    target <- bs[[match('targets',tags)]]$body[[1L]]
    # Truth is reconstructed from the exact registered target definition per scenario.
    factor <- sl_b_ungroup(sl_b_ungroup(target$expression)$left)$name
    methods <- bs[tags=='inline_method']; nominal <- list()
    # Nominal levels are supplied premises, not a calibration claim. This
    # first profile only qualifies explicit 0.05, strict abs(stat)>q(.975).
    token <- sl_c3_procedure_port_token
    expected <- unlist(lapply(p$methods,function(m)unname(lapply(m$outputs,function(o)o$port))),
                       recursive=FALSE,use.names=FALSE)
    for(e in metadata$entries) {
        sl_i3_fields(e,c('port','target','level','rule','boundary'))
        port <- sl_d_port(reg,e$port$producer,e$port$output);k <- token(port)
        need(sum(vapply(expected,function(x)identical(x,port),logical(1)))==1L&&is.null(nominal[[k]])&&
             identical(sl_key_check(e$target),p$target)&&
             identical(sl_d_level(e$level),sl_d_level('0.05'))&&
             identical(e$rule,'abs_stat_gt_quantile')&&identical(e$boundary,'retain_on_equality'),
             'TEST_METADATA','aligned test port, declared 0.05 and strict tie convention required')
        nominal[[k]] <- list(port=port,target=p$target,level=sl_d_level(e$level),rule=e$rule,boundary=e$boundary)
    }
    need(length(nominal)==length(expected),'TEST_METADATA','every decision port requires metadata')
    nominal <- setNames(lapply(expected,function(x)nominal[[token(x)]]),vapply(expected,token,character(1)))
    scenarios <- list()
    for(i in seq_along(s$scenarios)) {
        sc <- s$scenarios[[i]]; id <- z$scenarios[[i]]$target; sid <- sc$id
        truth_record <- sl_c3_hypothesis_truth(reg,id,target$expression,sc$design[[factor]],sc$target$type)
        truth <- truth_record$value
        role_records <- list(); method_contracts <- list()
        for(m in methods) {
            # Only public factors and observed X enter the static value environment.
            env <- lapply(unlist(p$public,use.names=FALSE),function(n)
                sl_c_binding(s$factors[[n]]$type,sc$design[[n]],TRUE))
            names(env) <- unlist(p$public,use.names=FALSE)
            env[[p$observed]] <- sl_c_binding(sc$draw$type,authorized=TRUE)
            typed <- list(); roles <- list()
            for(a in m$body) {
                c0 <- sl_w1c_infer(a$expression,env)
                need(all(vapply(c0$obligations,function(o)o$status!='violated'||length(o$guards)>0L,logical(1))),
                     'TEST_DOMAIN','static domain violation')
                typed[[a$name]] <- c0
                if(a$tag=='binding') {
                    env[[a$name]] <- sl_c_binding(c0$type,authorized=TRUE)
                } else {
                    q <- sl_b_ungroup(a$expression)
                    need(identical(c0$type,sl_c_type('Boolean'))&&identical(q$tag,'binary')&&
                         identical(q$operator,'>')&&sl_f_call(q$left,'abs',1L)&&sl_f_call(q$right,'quantile',2L),
                         'TEST_DECISION_FORM','Boolean strict absolute-statistic threshold required')
                    rhs <- sl_b_ungroup(q$right)
                    need(identical(sl_f_literal(rhs$arguments[[2L]]$expression)$exact,sl_b_scalar('0.975')$exact),
                         'TEST_NOMINAL_THRESHOLD','registered two-sided 0.975 quantile required')
                    op <- z$scenarios[[i]]$ports[[m$name]][[a$name]]
                    n <- nominal[[token(op$port)]]
                    roles[[a$name]] <- sl_d_role(reg,'TestDecision',id,sl_c_type('Boolean'),
                         list(port=op$port,test=op$port$producer,level=sl_d_level_literal(n$level),
                              rule=n$rule,boundary=n$boundary))
                    sl_d_role_check(reg,roles[[a$name]])
                }
            }
            method_contracts[[m$name]] <- typed;role_records[[m$name]] <- roles
        }
        evs <- list()
        for(n in unlist(p$evaluation_order,use.names=FALSE)) {
            e <- s$evaluations[[n]]
            eligible <- switch(e$population,null=truth,alternative=!truth,eligible=TRUE)
            ports <- list(); roles <- list()
            if(identical(e$operation,'paired_difference')) {
                ds <- lapply(unlist(e$dependencies,use.names=FALSE),function(k)evs[[k]])
                need(length(ds)==2L&&all(vapply(ds,function(x)identical(x$population,'eligible')&&
                     identical(x$target,id),logical(1))),'TEST_PAIR','aligned eligible rejection operands required')
                ports <- c(ds[[1L]]$ports,ds[[2L]]$ports);roles <- c(ds[[1L]]$roles,ds[[2L]]$roles)
            } else {
                # Structural port maps and canonical role maps have the same
                # identity but may differ in named-field order.
                ports <- lapply(e$operands,sl_i3_canonical)
                for(m in role_records)for(a in m)if(identical(sl_i3_canonical(a$qualifiers$port),ports[[1L]]))roles[[length(roles)+1L]] <- a
                need(length(roles)==1L,'TEST_PORT','unique declared test decision required')
            }
            evs[[n]] <- list(key=e$key,operation=e$operation,dependencies=e$operands,
                 target=id,ports=ports,roles=roles,population=e$population,eligible=eligible,
                 declared_eligible=if(eligible)s$replication$replicates else 0L,
                 status=if(eligible)'PendingAdmission'else'EmptyEligibleCohort',
                 value=NULL,denominator=NULL)
        }
        scenarios[[sid]] <- list(id=sid,target=id,
            hypothesis_truth=truth_record,
            method_contracts=method_contracts,roles=role_records,evaluations=evs)
    }
    list(schema='SimLang-W2B1-hypothesis-contracts-v0.1',source_sha256=sha,study=p$study,
         static=z,nominal=nominal,scenarios=scenarios,
         calibration='not_established',decision_admission=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_w2b1_check <- function(candidate,source,profile,namespace,revision,metadata) {
    sl_w1b_need(identical(candidate,sl_w2b1_contracts(source,profile,namespace,revision,metadata)),
                'TEST_CONTRACT_REPLAY','hypothesis contracts differ from source reconstruction')
    invisible(TRUE)
}

# C3.3: reconstruct truth from the existing canonical target identity and
# exact registered predicate, not from a supplied Boolean or a test decision.
# Internal only: source/design custody is owned by the current trusted
# source replay. This record does not grant access to method code.
sl_c3_hypothesis_truth <- function(reg,identity,predicate,design_value,target_type){
    need<-sl_w1b_need
    tc<-sl_d_instance_check(reg,identity)
    need(identical(tc$class,'hypothesis')&&identical(tc$carrier,sl_c_type('Boolean'))&&
         identical(target_type,tc$carrier)&&identical(tc$scope_kind,'scenario')&&
         identical(tc$definition,sl_i3_canonical(sl_ast_payload(predicate))),
         'HYPOTHESIS_IDENTITY','exact registered scenario predicate required')
    tx<-sl_b_ungroup(predicate)
    need(identical(tx$tag,'binary')&&identical(tx$operator,'==')&&
         identical(sl_b_ungroup(tx$left)$tag,'name'),
         'HYPOTHESIS_SCOPE','exact private-factor equality predicate required')
    factor<-sl_b_ungroup(tx$left)$name
    need(identical(names(tc$context_schema),factor)&&
         identical(names(identity$context),factor),
         'HYPOTHESIS_IDENTITY','exact single factor context required')
    # Validate the source scalar with its own literal, not a caller supplied
    # exact-digits assertion. The source elaborator already validates type.
    v<-sl_b_scalar(design_value$literal)
    need(!is.null(v$exact)&&identical(v$exact,design_value$exact)&&
         identical(identity$context[[factor]],sl_i3_canonical(list(kind='decimal',exact=v$exact))),
         'HYPOTHESIS_IDENTITY','exact private hypothesis context required')
    threshold<-sl_f_literal(tx$right)$exact
    need(!is.null(threshold),'HYPOTHESIS_LITERAL','exact decimal comparator required')
    list(value=identical(v$exact,threshold),scope='scenario',
         basis='exact_source_decimal_equality',authorized_for='scientific_evaluation_only')
}
