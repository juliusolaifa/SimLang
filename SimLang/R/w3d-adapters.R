# W3D3: scoped external adapter registry and supplied-observation realization.
# No arbitrary R evaluation, formula injection, hidden RNG, reference access
# or scientific admission. Runtime dependency identity is retained for replay.
sl_w3d3_registry <- function(){
    need<-sl_w1b_need
    need(requireNamespace('MASS',quietly=TRUE),'REG_DEPENDENCY','MASS dependency unavailable')
    fingerprint<-function(f)sl_w1e4_hash(list(formals=paste(deparse(formals(f)),collapse='\n'),body=paste(deparse(body(f)),collapse='\n')))
    entries<-list(
        list(id=sl_c2_algorithm_profile('ols')$id,package='stats',version=as.character(utils::packageVersion('stats')),
            implementation=list(lm=fingerprint(stats::lm),lm.fit=fingerprint(stats::lm.fit)),
            formula='y ~ x',columns=list('x','y'),coefficient='x',options=list(method='qr',singular.ok=FALSE,na.action='na.fail'),
            acceptance=sl_c2_algorithm_profile('ols')$evidence),
        list(id=sl_c2_algorithm_profile('robust')$id,package='MASS',version=as.character(utils::packageVersion('MASS')),
            implementation=list(rlm=fingerprint(MASS::rlm),formula=fingerprint(get('rlm.formula',asNamespace('MASS'))),
                default=fingerprint(get('rlm.default',asNamespace('MASS'))),psi=fingerprint(MASS::psi.huber)),
            formula='y ~ x',columns=list('x','y'),coefficient='x',
            options=list(method='M',psi='psi.huber',k=1.345,scale.est='MAD',init='ls',wt.method='inv.var',maxit=20L,acc=1e-4,test.vec='resid',na.action='na.fail'),
            acceptance=sl_c2_algorithm_profile('robust')$evidence))
    h<-list(schema='SimLang-W3D3-adapter-registry-v0.1',environment=list(R=R.version.string,platform=R.version$platform,arch=R.version$arch),
        entries=entries,target_scope='centered_independent_symmetric_error_population_location',dispatch_authorized=FALSE)
    list(identity=h,registry_id=sl_w1e4_hash(h))
}
# Classify a captured summary. Dependency/unknown errors and warnings are
# unresolved, not automatically terminal scientific failures.
sl_w3d3_disposition <- function(adapter,rank,converged,scale,coefficients,warnings,error){
    result<-function(status,reason)list(status=status,reason=reason)
    if(!is.null(error))return(result('Unresolved','external_adapter_error'))
    if(!is.numeric(rank)||length(rank)!=1L||is.na(rank))return(result('Unresolved','missing_rank_evidence'))
    if(rank!=2L)return(result('TerminalScientificFailure','rank_deficient_design'))
    if(adapter=='MASS::rlm'){
        if(identical(converged,FALSE))return(result('TerminalScientificFailure','robust_iteration_nonconvergence'))
        if(!identical(converged,TRUE))return(result('Unresolved','missing_convergence_evidence'))
        if(!is.numeric(scale)||length(scale)!=1L||!is.finite(scale)||scale<=0)return(result('Unresolved','nonpositive_or_unavailable_robust_scale'))
    }
    if(adapter=='stats::glm'){
        if(length(warnings))return(result('Unresolved','external_adapter_warning'))
        if(!identical(converged,TRUE))return(result('Unresolved','glm_iteration_nonconvergence'))
        if(is.double(coefficients)&&any(abs(coefficients)>30))
            return(result('Unresolved','glm_boundary_or_coefficient_scope'))
    }
    if(length(warnings))return(result('Unresolved','external_adapter_warning'))
    if(!is.double(coefficients)||!identical(names(coefficients),c('(Intercept)','x'))||any(!is.finite(coefficients)))
        return(result('TerminalScientificFailure','invalid_required_coefficients'))
    result('Available',NULL)
}
sl_w3d3_fit_local <- function(entry,x,y){
    need<-sl_w1b_need
    need(is.double(x)&&is.null(attributes(x))&&length(x)>=3L&&length(x)<=50000L&&all(is.finite(x))&&
        is.double(y)&&is.null(attributes(y))&&length(y)==length(x)&&all(is.finite(y)),
        'REG_OBSERVED','aligned finite plain observed vectors required')
    need(entry$id %in% c('stats::lm','MASS::rlm','stats::glm'),'REG_ADAPTER','registered adapter required')
    if(entry$id=='stats::glm'){
        registry<-sl_rc2_adapter_registry_local()
        key<-sl_rc2_glm_registration_local(registry,entry$family,entry$link)
        need(identical(entry,registry[[key]]),'RC2_ADAPTER_REGISTRY',
            'closed verified GLM registration required')
        valid<-if(entry$family=='binomial')all(y %in% c(0,1))else all(y==floor(y)&y>=0&y<=4096)
        if(!valid)return(list(adapter=entry$id,entry_sha256=sl_w1e4_hash(entry),status='Unresolved',
            reason='glm_response_domain',diagnostics=list(),scientific_admission=FALSE,dispatch_authorized=FALSE))
    }
    # No arbitrary formula strings or environments. Only literal x/y data.
    data<-data.frame(x=x,y=y);formula<-stats::as.formula('y ~ x',env=baseenv())
    rank<-NA_integer_;conv<-NULL;scale<-NULL;co<-NULL;warn<-list();error<-NULL;iterations<-NULL;last_change<-NULL
    pre<-tryCatch(qr(cbind(1,x),tol=1e-7)$rank,error=function(e)NA_integer_)
    if(is.na(pre))disp<-list(status='Unresolved',reason='design_rank_diagnostic_unavailable') else if(pre!=2L){
        rank<-pre;disp<-list(status='TerminalScientificFailure',reason='rank_deficient_design')
    }else{
        fit<-tryCatch(withCallingHandlers(
            if(entry$id=='stats::lm')stats::lm(formula,data=data,method='qr',singular.ok=FALSE,na.action=stats::na.fail)
            else if(entry$id=='stats::glm')sl_rc2_glm_call_local(entry,formula,data)
            else MASS::rlm(formula,data=data,method='M',psi=MASS::psi.huber,k=1.345,scale.est='MAD',init='ls',wt.method='inv.var',
                maxit=20L,acc=1e-4,test.vec='resid',na.action=stats::na.fail),
            warning=function(w){warn[[length(warn)+1L]]<<-conditionMessage(w);invokeRestart('muffleWarning')}),
            error=function(e){error<<-conditionMessage(e);NULL})
        if(!is.null(fit)){
            rank<-fit$rank;co<-stats::coef(fit)
            if(entry$id=='stats::glm'){conv<-fit$converged;iterations<-as.integer(fit$iter)}
            if(entry$id=='MASS::rlm'){conv<-fit$converged;scale<-fit$s;iterations<-as.integer(length(fit$conv))
                if(length(fit$conv))last_change<-tail(fit$conv,1L)}
        }
        disp<-sl_w3d3_disposition(entry$id,rank,conv,scale,co,warn,error)
    }
    bits<-function(v)if(is.double(v)&&length(v)==1L&&is.finite(v))sl_a4_hex(if(v==0)0.0 else v)else NULL
    out<-list(adapter=entry$id,entry_sha256=sl_w1e4_hash(entry),status=disp$status,reason=disp$reason,
        diagnostics=list(preflight_rank=pre,fit_rank=rank,converged=conv,scale_bits=bits(scale),iterations=iterations,
            last_change_bits=bits(last_change),warnings=warn,error=error),
        coefficient_bits=if(disp$status=='Available')setNames(lapply(as.list(co),bits),names(co))else NULL,
        estimate_bits=if(disp$status=='Available')bits(unname(co[['x']]))else NULL,
        scientific_admission=FALSE,dispatch_authorized=FALSE)
    out
}
sl_w3d3_realize_local <- function(p,registry,scenario,replicate,x,y){
    need<-sl_w1b_need
    need(identical(registry,sl_w3d3_registry()),'REG_ADAPTER_REGISTRY','exact runtime adapter registry required')
    ix<-which(vapply(p$scenarios,function(s)identical(s$id,scenario),logical(1)))
    need(length(ix)==1L,'REG_SCENARIO','registered scenario required')
    s<-p$scenarios[[ix]];replicate<-sl_5a_int(replicate,1L,p$replication$replicates)
    need(is.double(x)&&is.null(attributes(x))&&length(x)==s$count&&all(is.finite(x))&&
        is.double(y)&&is.null(attributes(y))&&length(y)==s$count&&all(is.finite(y)),'REG_OBSERVED','aligned finite observed vectors of registered extent required')
    u<-list(study=p$study,scenario=scenario,replicate=replicate)
    obs<-list(components=p$observed,shape=list(s$count),x_bits=as.list(vapply(x,sl_a4_hex,character(1),USE.NAMES=FALSE)),
        y_bits=as.list(vapply(y,sl_a4_hex,character(1),USE.NAMES=FALSE)),custody='caller_supplied_not_generator_verified')
    info<-sl_d_derive(p$policy,lapply(p$observed_tokens,function(t)sl_d_information(p$policy,t)))
    results<-lapply(seq_along(p$methods),function(i){
        spec<-p$method_specs[[i]];entry<-registry$identity$entries[[i]]
        ac<-sl_c3_external_binding(p,registry,s,i,info)
        f<-sl_w3d3_fit_local(entry,x,y)
        list(unit=u,role=s$roles[[i]],port=s$roles[[i]]$qualifiers$port,access=ac,observation_sha256=sl_w1e4_hash(obs),
            registry_id=registry$registry_id,fit=f,fit_sha256=sl_w1e4_hash(f))
    })
    out<-list(schema='SimLang-W3D3-adapter-realization-v0.1',source_sha256=p$source_sha256,unit=u,observation=obs,
        observation_sha256=sl_w1e4_hash(obs),registry_id=registry$registry_id,methods=results,
        status=if(all(vapply(results,function(a)a$fit$status=='Available',logical(1))))'PairAvailable'else'PairIncomplete',
        target_basis=list(ols='conditional_centered_error_slope',robust='unique_fixed_positive_scale_population_huber_location_under_independent_symmetric_positive_density_errors',
            finite_sample_unbiasedness=FALSE,moment_qualification=FALSE),
        scientific_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
    list(record=out,sha256=sl_w1e4_hash(out))
}
sl_w3d3_realize <- function(source,profile,namespace,revision,registry,scenario,replicate,x,y){
    p<-sl_w3d1_contracts(source,profile,namespace,revision)
    sl_w3d3_realize_local(p,registry,scenario,replicate,x,y)
}
sl_w3d3_check <- function(candidate,source,profile,namespace,revision,registry,scenario,replicate,x,y){
    sl_w1b_need(identical(candidate,sl_w3d3_realize(source,profile,namespace,revision,registry,scenario,replicate,x,y)),
        'REG_ADAPTER_REPLAY','adapter evidence differs from exact local replay')
    invisible(TRUE)
}

# C3.7: one registered external interface validation, using canonical roles,
# C2 algorithm identity, exact runtime registry and existing authorization.
# Internal only: registry has been reconstructed and matched in current call.
# No dynamic package loading, formula evaluation or user-defined callbacks.
sl_c3_external_binding <- function(p,registry,s,i,info){
    need<-sl_w1b_need
    spec<-p$method_specs[[i]];entry<-registry$identity$entries[[i]]
    need(identical(spec$adapter,entry$id)&&identical(spec$formula,entry$formula)&&identical(spec$columns,entry$columns)&&
        identical(spec$coefficient,entry$coefficient),'REG_ADAPTER_CONTRACT','source matches exact adapter interface')
    ac<-sl_d_access(p$policy,p$methods[[i]],info)
    deny<-lapply(p$private_tokens,function(t)sl_d_access(p$policy,p$methods[[i]],sl_d_information(p$policy,t)))
    need(ac$status=='authorized'&&!ac$oracle&&all(vapply(deny,function(a)a$status=='denied',logical(1))),
        'REG_ADAPTER_ACCESS','observed-only adapter input required')
    role<-s$roles[[i]]
    port<-sl_i3_canonical(sl_d_port(p$registry,p$methods[[i]],spec$output))
    sl_c3_output_port_check(p$registry,role,role,port,'REG_ADAPTER_CONTRACT','source matches exact adapter interface')
    need(identical(role$role,'Estimate')&&identical(role$identity,s$truth$identity),
        'REG_ADAPTER_CONTRACT','aligned slope estimate target required')
    ac
}
# Read-only capability discovery over an exact, locally reconstructed registry.
sl_c3_external_profiles <- function(registry=sl_w3d3_registry()){
    sl_w1b_need(identical(registry,sl_w3d3_registry()),'REG_ADAPTER_REGISTRY','exact runtime adapter registry required')
    lapply(registry$identity$entries,function(entry)
        list(entry=entry,registry_id=registry$registry_id,
             dependency_fingerprint=sl_w1e4_hash(entry),
             input_scope='source_authorized_observed_vectors_only',
             output_role='Estimate',scientific_admission=FALSE,
             arbitrary_host_evaluation=FALSE,dispatch_authorized=FALSE))
}
