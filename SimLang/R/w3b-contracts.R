# W3B1: static scoped quadratic minimizer and singleton-selection contract.
# No numerical minimization, sample generation, admission or reduction here.
sl_w3b1_contracts <- function(source,profile,namespace,revision){
    need<-sl_w1b_need
    need(is.raw(source),'QUAD_SOURCE','raw source required')
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    ds<-sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'QUAD_MODULE','one study required')
    d<-ds[[1L]];bs<-d$body;tags<-vapply(bs,function(a)a$tag,character(1))
    required<-c('aims','design','generate','targets','inline_method','evaluate','replication')
    need(length(tags)==7L&&setequal(tags,required),'QUAD_COMPONENTS','singleton inline components required')
    block<-function(t)bs[[match(t,tags)]]$body
    name_is<-function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    args<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)sl_b_ungroup(q$expression))
    front<-sl_fixed_normal_design_local(block)
    factors<-front$factors;fn<-front$factor_names;x<-front$draw;n<-front$count
    mu<-front$mean;sd<-front$sd;tt<-front$target
    m<-bs[[match('inline_method',tags)]];st<-m$body
    need(length(st)==2L&&identical(st[[1L]]$tag,'binding')&&is.null(st[[1L]]$type)&&identical(st[[2L]]$tag,'output'),'QUAD_METHOD','one minimizer binding and one estimate output required')
    a<-st[[1L]];o<-st[[2L]];q<-sl_b_ungroup(a$expression)
    need(identical(q$tag,'call')&&sl_b_ungroup(q$callee)$tag %in% c('name','math_callable')&&identical(sl_b_ungroup(q$callee)$name,'argmin')&&length(q$arguments)==3L&&identical(lapply(q$arguments,function(z)z$name),list(NULL,'over','domain')),'QUAD_BINDER','explicit argmin objective, binder and domain required')
    qa<-args(q);t<-qa[[2L]]$name
    need(identical(qa[[2L]]$tag,'name')&&length(t)==1L&&identical(qa[[3L]]$tag,'domain')&&identical(qa[[3L]]$value,'Real'),'QUAD_DOMAIN','fresh real-valued bound variable required')
    need(sl_f_call(qa[[1L]],'sum_squared_error',2L)&&name_is(args(qa[[1L]])[[1L]],x$name)&&name_is(args(qa[[1L]])[[2L]],t),'QUAD_OBJECTIVE','sum of squared deviations of observed vector about bound scalar required')
    need(sl_f_call(o$type,'Estimate',1L)&&name_is(args(o$type)[[1L]],tt$name)&&sl_f_call(o$expression,'select_unique',1L)&&name_is(args(o$expression)[[1L]],a$name),'QUAD_SELECTION','select_unique of declared minimizer set and aligned estimate role required')
    es<-block('evaluate')
    need(length(es)==1L&&identical(es[[1L]]$tag,'evaluation')&&!is.null(es[[1L]]$name),'QUAD_EVALUATION','one named RMSE evaluation required')
    e<-es[[1L]];need(sl_f_call(e$expression,'rmse',1L),'QUAD_EVALUATION','RMSE required')
    f<-args(e$expression)[[1L]]
    need(identical(f$tag,'field')&&name_is(f$object,m$name)&&identical(f$name,o$name),'QUAD_PORT','exact estimate port required')
    need(!anyDuplicated(c(fn,x$name,tt$name,m$name,a$name,t,o$name,e$name))&&!any(c(fn,x$name,tt$name,m$name,a$name,t,o$name,e$name) %in% c('context','observed','targets','argmin','sum_squared_error','select_unique','rmse')),'QUAD_NAMES','distinct nonreserved identifiers required')
    rp<-block('replication');rn<-vapply(rp,function(a)a$name,character(1))
    need(length(rp)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rp,function(a)a$tag=='binding'&&is.null(a$type),logical(1))),'QUAD_REPLICATION','fixed replication required')
    seed<-sl_f_integer(sl_f_literal(rp[[match('seed',rn)]]$expression),2147483647L,FALSE);B<-sl_f_integer(sl_f_literal(rp[[match('replicates',rn)]]$expression))
    key<-function(k,id)sl_key(k,sl_i3_path(namespace,d$name,id),revision)
    sk<-key('study','study');gk<-key('generator','generate');tk<-key('target',tt$name);mk<-key('method',m$name);ek<-key('evaluation',e$name)
    tc<-sl_d_target_contract('estimand',sl_c_type('Real'),sl_ast_payload(tt$expression),setNames(list(factors[[mu]]$type),mu),'scenario','original','scalar')
    objective<-list(operation='sum_squared_error',syntax=sl_ast_payload(qa[[1L]]),observed=x$name,binder=t,binder_type=sl_c_type('Real'),result_type=sl_c_type('NonnegativeReal'),scope='nonempty_real_vector')
    minimizer<-list(operation='argmin',syntax=sl_ast_payload(q),domain=sl_c_type('Real'),carrier=sl_d_set_type(sl_c_type('Real')),local=a$name,
        theorem=sl_c2_algorithm_profile('quadratic')$id,mathematical_cardinality=1L,numerical_realization='pending',numerical_singleton_evidence='pending')
    selection<-list(operation='select_unique',syntax=sl_ast_payload(o$expression),input_local=a$name,input_type=minimizer$carrier,result_type=sl_c_type('Real'),requires='validated_singleton_minimizer_evidence',status='ContractCandidate')
    reg<-sl_registry(namespace);put<-function(k,p,edges=list())reg<<-sl_reg_add(reg,sl_record(k,p,edges))
    put(gk,list(observed=x$name,law=sl_ast_payload(x$law)));put(tk,tc,list(sl_edge('data',gk)))
    put(mk,list(output=o$name,syntax=sl_ast_payload(m),objective=objective,minimizer=minimizer,selection=selection),list(sl_edge('data',gk),sl_edge('descriptive',tk)))
    put(ek,list(operation='rmse',syntax=sl_ast_payload(e)),list(sl_edge('data',mk),sl_edge('data',tk)))
    put(sk,list(name=d$name),lapply(list(gk,tk,mk,ek),function(k)sl_edge('descriptive',k)));sl_reg_check(reg)
    sources<-list(sl_d_source(reg,sk,x$name,'observed'),sl_d_source(reg,sk,n,'public'),sl_d_source(reg,sk,mu,'generator_private',TRUE),sl_d_source(reg,sk,sd,'generator_private'))
    policy<-sl_d_policy(reg,sk,sources,list(sl_d_consumer(reg,sk,mk,'method')))
    policy<-sl_d_grant(policy,sl_d_source_token(sources[[1L]]),mk,'observed','source_observe_directive')
    combos<-list(list())
    for(k in names(factors)){
        need(length(combos)*length(factors[[k]]$values)<=24L,'QUAD_SCENARIOS','bounded scenario roster')
        nexts<-list();for(cv in combos)for(v in factors[[k]]$values){cc<-cv;cc[[k]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts
    }
    need(length(combos)*as.double(B)<=12000,'QUAD_BUDGET','bounded prospective units')
    scenarios<-lapply(combos,function(cv){
        parts<-list('scenario');for(k in sort(names(cv),method='radix')){z<-cv[[k]]$exact;parts<-c(parts,list(k,factors[[k]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        sid<-do.call(sl_i3_path,parts);N<-sl_f_integer(cv[[n]])
        ge<-lapply(names(factors),function(k)sl_c_binding(factors[[k]]$type,cv[[k]],TRUE));names(ge)<-names(factors)
        law<-sl_w1c_infer(x$law,ge)
        need(all(vapply(law$obligations,function(a)a$status!='violated',logical(1))),'QUAD_LAW_DOMAIN','law domain violation')
        id<-sl_d_instance(reg,tk,cv[mu],sl_d_scope(sk,sid))
        role<-sl_d_role(reg,'Estimate',id,selection$result_type,list(port=sl_d_port(reg,mk,o$name),scale='original',coordinates='scalar'))
        truth<-sl_d_role(reg,'Truth',id,sl_c_type('Real'));ref<-sl_d_reference(reg,id,'Exact','source_factor','source_design')
        relation<-sl_d_relation(reg,'error',role,truth,ref)
        list(id=sid,design=cv,count=N,law=law,observed_type=sl_c_type('Real',list(sl_c_dim(N))),role=role,truth=truth,reference=ref,relation=relation,reference_factor=mu,
            objective_obligation=list(positive_extent=N,mathematical_singleton=TRUE,proof='quadratic_decomposition',represented_minimizer=NULL,status='NumericalRealizationPending'),
            evaluation=list(key=ek,operation='rmse',target=id,port=role$qualifiers$port,declared=B,population='eligible',denominator_policy='complete_declared_eligible_cohort',status='ContractCandidate',value=NULL))
    })
    list(schema='SimLang-W3B1-quadratic-contracts-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),registry=reg,study=sk,target=tk,method=mk,evaluation=ek,
        objective=objective,minimizer=minimizer,selection=selection,observed=x$name,output=o$name,policy=policy,observed_token=sl_d_source_token(sources[[1L]]),truth_token=sl_d_source_token(sources[[3L]]),scenarios=scenarios,replication=list(seed=seed,replicates=B),
        runnable=FALSE,scientific_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w3b1_check <- function(candidate,source,profile,namespace,revision){
    sl_w1b_need(identical(candidate,sl_w3b1_contracts(source,profile,namespace,revision)),'QUAD_REPLAY','quadratic contract differs from source replay')
    invisible(TRUE)
}

# Shared static observed Normal design/target front end; no numerical realization.
sl_fixed_normal_design_local <- function(block,prefix='QUAD'){
    need<-function(ok,code,message)sl_w1b_need(ok,sub('^QUAD',prefix,code),message)
    name_is<-function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    args<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)sl_b_ungroup(q$expression))
    de<-block('design');fs<-Filter(function(a)a$tag=='binding',de);pub<-Filter(function(a)a$tag=='public',de)
    need(length(fs)==3L&&length(pub)==1L&&length(de)==4L,'QUAD_DESIGN','three factors and one public directive required')
    fn<-vapply(fs,function(a)a$name,character(1));need(!anyDuplicated(fn),'QUAD_NAMES','distinct factors required')
    factors<-setNames(lapply(fs,function(a){
        t<-sl_b_type(a$type);z<-sl_b_ungroup(a$expression)
        v<-lapply(if(z$tag=='sequence')z$items else list(z),sl_f_literal)
        need(length(v)>0L&&all(vapply(v,function(x)sl_b_membership(t,x)$status=='satisfied',logical(1)))&&!anyDuplicated(lapply(v,function(x)x$exact)),'QUAD_FACTOR','exact distinct typed factors required')
        list(type=t,values=v)
    }),fn)
    g<-block('generate')
    need(length(g)==2L&&identical(vapply(g,function(a)a$tag,character(1)),c('draw','observe')),'QUAD_GENERATOR','one observed draw required')
    x<-g[[1L]];n<-x$count$name
    need(identical(x$count$tag,'name')&&length(n)==1L&&n %in% fn&&identical(factors[[n]]$type$domain,'PositiveInteger')&&identical(pub[[1L]]$names,list(n))&&identical(g[[2L]]$names,list(x$name))&&!length(x$parents),'QUAD_OBSERVATION','one unconditioned observed vector and public positive count required')
    need(sl_f_call(x$law,'Normal',2L),'QUAD_LAW','Normal law required')
    aa<-args(x$law);mu<-aa[[1L]]$name;sd<-aa[[2L]]$base$name
    need(identical(aa[[1L]]$tag,'name')&&identical(aa[[2L]]$tag,'superscript_power')&&identical(aa[[2L]]$exponent,'2')&&length(mu)==1L&&length(sd)==1L&&setequal(c(n,mu,sd),fn)&&identical(factors[[mu]]$type$domain,'Real')&&identical(factors[[sd]]$type$domain,'PositiveReal'),'QUAD_LAW','private mean and squared positive scale required')
    tt<-block('targets')
    need(length(tt)==1L&&identical(tt[[1L]]$tag,'target'),'QUAD_TARGET','one target required');tt<-tt[[1L]]
    need(identical(sl_b_type(tt$type),sl_c_type('Real'))&&name_is(tt$expression,mu),'QUAD_TARGET','private generating mean target required')
    list(factors=factors,factor_names=fn,draw=x,count=n,mean=mu,sd=sd,target=tt)
}

# C2.7: exact named algorithm profiles; discovery does not authorize dispatch.
# Mathematical optimality, numerical projection and adapter acceptance are
# distinct evidence categories. No generic integration or optimization.
sl_c2_algorithm_registry <- function(){
    entry<-function(id,route,operation,scope,evidence,globality){
        list(id=id,revision='r1',route=route,operation=operation,scope=scope,
            evidence=evidence,globality=globality,dispatch_authorized=FALSE,scientific_admission=FALSE)
    }
    list(quadratic=entry('quadratic_decomposition_positive_n_unique_mean','W3B2','argmin',
        'positive_extent_real_quadratic_observed_sample','exact_dyadic_rational_singleton_and_binary64_projection','mathematical_singleton_only'),
        ols=entry('stats::lm','W3D3','external_fit','fixed_y_on_x_intercept_full_rank',
        'full_rank_finite_coefficients_no_warnings','not_certified_by_adapter'),
        robust=entry('MASS::rlm','W3D3','external_fit','fixed_y_on_x_intercept_huber_M',
        'full_rank_finite_coefficients_positive_scale_reported_convergence_no_warnings','not_certified_by_adapter'))
}
sl_c2_algorithm_profile <- function(id,revision='r1'){
    r<-sl_c2_algorithm_registry()
    sl_w1b_need(is.character(id)&&length(id)==1L&&!is.na(id)&&id %in% names(r)&&identical(revision,'r1'),
        'ALGORITHM_PROFILE','exact registered numerical algorithm profile and revision required')
    r[[id]]
}
# Common evidence gate only; never converts iterative convergence into an
# optimality proof, and never expands supported inputs.
sl_c2_algorithm_evidence <- function(id,revision='r1'){
    p<-sl_c2_algorithm_profile(id,revision)
    list(profile=p$id,evidence=p$evidence,globality=p$globality,
        dispatch_authorized=FALSE,scientific_admission=FALSE)
}
