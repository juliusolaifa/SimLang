# W3D1: source-bound external slope comparison contracts, not executable R.
# Distribution factors are descriptors, not ordinary numeric factor values.
# Default eligible paired contrast is a contrast of transformed joint risks.
sl_w3d1_contracts <- function(source,profile,namespace,revision){
    need<-sl_w1b_need
    need(is.raw(source),'REG_SOURCE','raw source required')
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    ds<-sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'REG_MODULE','one study required')
    d<-ds[[1L]];bs<-d$body;tags<-vapply(bs,function(a)a$tag,character(1))
    required<-c('aims','design','generate','targets','evaluate','replication')
    need(length(tags)==8L&&sum(tags=='inline_method')==2L&&all(vapply(required,function(t)sum(tags==t)==1L,logical(1))),'REG_COMPONENTS','six singleton components and two methods required')
    block<-function(t)bs[[match(t,tags)]]$body
    name_is<-function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    args<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)sl_b_ungroup(q$expression))
    norm<-function(a){walk<-function(v){if(!is.list(v))return(if(is.character(v)&&identical(v,'\u00d7'))'*'else v);lapply(v,walk)};walk(sl_ast_payload(a))}
    matches<-function(a,t)identical(norm(a),norm(sl_parse(charToRaw(enc2utf8(t)),profile,'expression')$tree))
    field_is<-function(a,m,o){a<-sl_b_ungroup(a);identical(a$tag,'field')&&name_is(a$object,m)&&identical(a$name,o)}
    fs<-block('design')
    need(length(fs)==3L&&all(vapply(fs,function(a)a$tag=='binding',logical(1))),'REG_DESIGN','three private factors required')
    fn<-vapply(fs,function(a)a$name,character(1));need(!anyDuplicated(fn),'REG_NAMES','distinct factors required')
    ty<-lapply(fs,function(a)sl_b_type(a$type))
    domains<-vapply(ty,function(t)t$domain,character(1))
    need(setequal(domains,c('PositiveInteger','Real','Distribution')),'REG_FACTOR_TYPE','one count, one slope and one law factor required')
    n<-fn[match('PositiveInteger',domains)];beta<-fn[match('Real',domains)];D<-fn[match('Distribution',domains)]
    factors<-setNames(lapply(seq_along(fs),function(i){
        a<-fs[[i]];z<-sl_b_ungroup(a$expression);items<-if(z$tag=='sequence')z$items else list(z)
        need(length(items)>0L,'REG_FACTOR','nonempty factor required')
        if(domains[i]=='Distribution'){
            values<-lapply(items,function(q){
                kind<-if(matches(q,'Normal(0, 1)'))'Normal'else if(matches(q,'StudentT(3)'))'StudentT3'else NULL
                need(!is.null(kind),'REG_LAW','only centered unit Normal and StudentT(3) admitted')
                list(kind=kind,syntax=sl_ast_payload(q),mean=0L,variance=if(kind=='Normal')1L else 3L,
                    fourth_moment=if(kind=='Normal')'finite'else'infinite',realization='pending')
            })
            need(!anyDuplicated(vapply(values,function(v)v$kind,character(1))),'REG_FACTOR','distinct law descriptors required')
        }else{
            values<-lapply(items,sl_f_literal)
            need(all(vapply(values,function(v)sl_b_membership(ty[[i]],v)$status=='satisfied',logical(1)))&&!anyDuplicated(lapply(values,function(v)v$exact)),'REG_FACTOR','exact distinct typed values required')
        }
        list(type=ty[[i]],values=values)
    }),fn)
    g<-block('generate')
    need(identical(vapply(g,function(a)a$tag,character(1)),c('draw','draw','binding','observe')),'REG_GENERATOR','two independent draws, response and observation required')
    x<-g[[1L]];eps<-g[[2L]];y<-g[[3L]]
    need(name_is(x$count,n)&&name_is(eps$count,n)&&!length(x$parents)&&!length(eps$parents)&&matches(x$law,'Normal(0, 1)')&&name_is(eps$law,D),'REG_GENERATOR','standard Normal design and independent scenario error law required')
    # R formula/data interface is deliberately restricted to the two literal
    # column names x and y. No expression evaluation, formula interpolation,
    # environment lookup or arbitrary external calls.
    need(identical(x$name,'x')&&identical(y$name,'y')&&is.null(y$type)&&
        matches(y$expression,paste0(beta,' * x + ',eps$name))&&identical(g[[4L]]$names,list('x','y')),
        'REG_OBSERVATION','literal x/y data interface and source linear response required')
    tt<-block('targets');need(length(tt)==1L&&identical(tt[[1L]]$tag,'target'),'REG_TARGET','one target required');tt<-tt[[1L]]
    need(identical(sl_b_type(tt$type),sl_c_type('Real'))&&name_is(tt$expression,beta),'REG_TARGET','source generating slope required')
    ms<-bs[tags=='inline_method'];mn<-vapply(ms,function(m)m$name,character(1))
    methods<-lapply(ms,function(m){
        st<-m$body;need(length(st)==2L&&identical(st[[1L]]$tag,'binding')&&is.null(st[[1L]]$type)&&identical(st[[2L]]$tag,'output'),'REG_METHOD','one external fit and one estimate required')
        f<-st[[1L]];o<-st[[2L]]
        adapter<-if(matches(f$expression,'stats::lm(RFormula("y ~ x"), data = data(x, y))'))'stats::lm' else if(matches(f$expression,'MASS::rlm(RFormula("y ~ x"), data = data(x, y))'))'MASS::rlm'else NULL
        need(!is.null(adapter),'REG_ADAPTER','registered literal formula and observed data call required')
        need(sl_f_call(o$type,'Estimate',1L)&&name_is(args(o$type)[[1L]],tt$name)&&
            matches(o$expression,paste0('coef(',f$name,')["x"]')),'REG_EXTRACTION','aligned slope estimate from exact local fit required')
        need(!anyDuplicated(c(fn,x$name,eps$name,y$name,tt$name,mn,f$name,o$name)),'REG_NAMES','distinct scoped fit and output names required')
        list(name=m$name,adapter=adapter,fit=f$name,output=o$name,formula='y ~ x',columns=list('x','y'),coefficient='x',
            fit_syntax=sl_ast_payload(f$expression),extract_syntax=sl_ast_payload(o$expression),
            dependency=if(adapter=='stats::lm')'stats'else'MASS',runtime_version=NULL,
            runtime_status='AdapterQualificationPending',convergence='pending_explicit_adapter_contract',
            target_justification=if(adapter=='stats::lm')'conditional_centered_error_slope_identity'else'robust_population_target_justification_pending')
    })
    ad<-vapply(methods,function(m)m$adapter,character(1));need(setequal(ad,c('stats::lm','MASS::rlm')),'REG_METHOD_PAIR','one OLS and one robust adapter required')
    left<-methods[[match('stats::lm',ad)]];right<-methods[[match('MASS::rlm',ad)]]
    methods<-list(left,right)
    es<-block('evaluate');need(length(es)==5L&&all(vapply(es,function(a)a$tag=='evaluation'&&!is.null(a$name),logical(1))),'REG_EVALUATIONS','five named evaluations required')
    en<-vapply(es,function(a)a$name,character(1));ex<-lapply(es,function(a)sl_b_ungroup(a$expression))
    need(!anyDuplicated(c(fn,x$name,eps$name,y$name,tt$name,mn,en)),'REG_NAMES','distinct study interfaces required')
    for(i in 1:2)need(sl_f_call(ex[[i]],'rmse',1L)&&field_is(args(ex[[i]])[[1L]],methods[[i]]$name,methods[[i]]$output),'REG_RMSE','ordered OLS and robust slope RMSE required')
    need(sl_f_call(ex[[3L]],'paired_difference',2L)&&name_is(args(ex[[3L]])[[1L]],en[[1L]])&&name_is(args(ex[[3L]])[[2L]],en[[2L]]),'REG_PAIR','ordered eligible paired transformed-risk contrast required')
    need(sl_f_call(ex[[4L]],'mcse',1L)&&name_is(args(ex[[4L]])[[1L]],en[[3L]]),'REG_MCSE','uncertainty of exact paired evaluation required')
    need(sl_f_call(ex[[5L]],'failure_rate',1L)&&field_is(args(ex[[5L]])[[1L]],right$name,right$output),'REG_FAILURE','robust required-port failure rate required')
    rp<-block('replication');rn<-vapply(rp,function(a)a$name,character(1))
    need(length(rp)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rp,function(a)a$tag=='binding'&&is.null(a$type),logical(1))),'REG_REPLICATION','fixed replication required')
    seed<-sl_f_integer(sl_f_literal(rp[[match('seed',rn)]]$expression),2147483647L,FALSE);B<-sl_f_integer(sl_f_literal(rp[[match('replicates',rn)]]$expression))
    key<-function(k,id)sl_key(k,sl_i3_path(namespace,d$name,id),revision)
    sk<-key('study','study');gk<-key('generator','generate');tk<-key('target',tt$name)
    mk<-lapply(methods,function(m)key('method',m$name));ek<-setNames(lapply(en,function(a)key('evaluation',a)),en)
    tc<-sl_d_target_contract('estimand',sl_c_type('Real'),sl_ast_payload(tt$expression),setNames(list(factors[[beta]]$type),beta),'scenario','original','scalar')
    reg<-sl_registry(namespace);put<-function(k,p,edges=list())reg<<-sl_reg_add(reg,sl_record(k,p,edges))
    put(gk,list(observed=list('x','y'),design_law=sl_ast_payload(x$law),error_factor=D,response=sl_ast_payload(y$expression)))
    put(tk,tc,list(sl_edge('data',gk)))
    for(i in 1:2)put(mk[[i]],methods[[i]],list(sl_edge('data',gk),sl_edge('descriptive',tk)))
    ops<-c('rmse','rmse','paired_difference','mcse','failure_rate')
    dependencies<-list(list(mk[[1L]],tk),list(mk[[2L]],tk),list(ek[[1L]],ek[[2L]]),list(ek[[3L]]),list(mk[[2L]]))
    for(i in seq_along(ek))put(ek[[i]],list(operation=ops[i],syntax=sl_ast_payload(es[[i]])),lapply(dependencies[[i]],function(k)sl_edge('data',k)))
    put(sk,list(name=d$name),lapply(c(list(gk,tk),mk,unname(ek)),function(k)sl_edge('descriptive',k)));sl_reg_check(reg)
    sources<-list(sl_d_source(reg,sk,'x','observed'),sl_d_source(reg,sk,'y','observed'),sl_d_source(reg,sk,beta,'generator_private',TRUE),sl_d_source(reg,sk,eps$name,'generator_private'),sl_d_source(reg,sk,n,'generator_private'),sl_d_source(reg,sk,D,'generator_private'))
    tokens<-lapply(sources,sl_d_source_token)
    policy<-sl_d_policy(reg,sk,sources,c(lapply(mk,function(k)sl_d_consumer(reg,sk,k,'method')),lapply(unname(ek),function(k)sl_d_consumer(reg,sk,k,'evaluation'))))
    for(k in c(mk,unname(ek)))for(j in 1:2)policy<-sl_d_grant(policy,tokens[[j]],k,'observed','source_observe_directive')
    for(i in 1:4)policy<-sl_d_grant(policy,tokens[[3L]],ek[[i]],'reference','aligned_slope_reference')
    combos<-list(list())
    for(f0 in fn){
        need(length(combos)*length(factors[[f0]]$values)<=24L,'REG_SCENARIOS','bounded scenario roster')
        nexts<-list();for(cv in combos)for(v in factors[[f0]]$values){cc<-cv;cc[[f0]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts
    }
    need(length(combos)*as.double(B)<=24000,'REG_BUDGET','bounded prospective units')
    scenarios<-lapply(combos,function(cv){
        parts<-list('scenario')
        for(f0 in sort(names(cv),method='radix')){
            if(f0==D)parts<-c(parts,list(f0,'Distribution',cv[[f0]]$kind))
            else{z<-cv[[f0]]$exact;parts<-c(parts,list(f0,factors[[f0]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        }
        sid<-do.call(sl_i3_path,parts);N<-sl_f_integer(cv[[n]])
        need(N>=3L&&N<=50000L,'REG_COUNT','intercept and slope with positive residual degrees of freedom required')
        id<-sl_d_instance(reg,tk,cv[beta],sl_d_scope(sk,sid))
        roles<-lapply(seq_along(mk),function(i)sl_d_role(reg,'Estimate',id,sl_c_type('Real'),list(port=sl_d_port(reg,mk[[i]],methods[[i]]$output),scale='original',coordinates='scalar')))
        truth<-sl_d_role(reg,'Truth',id,sl_c_type('Real'));ref<-sl_d_reference(reg,id,'Exact','source_slope_factor','source_design')
        relations<-lapply(roles,function(a)sl_d_relation(reg,'error',a,truth,ref))
        ports<-lapply(roles,function(a)a$qualifiers$port)
        evals<-lapply(seq_along(ek),function(i)list(key=ek[[i]],operation=ops[i],target=id,
            ports=if(i %in% 1:2)ports[i]else if(i==5L)ports[2L]else ports,
            dependencies=dependencies[[i]],population='eligible',declared=B,denominator_policy='complete_declared_eligible_cohort',
            status='ContractCandidate',value=NULL))
        evals[[3L]]$functional<-'sqrt(mean(left_squared_error))-sqrt(mean(right_squared_error))'
        evals[[3L]]$pairing<-'same_unit_same_observed_dataset'
        evals[[4L]]$obligations<-list('aligned_joint_contributions','finite_joint_second_moments_of_squared_errors','positive_component_risks','applicable_joint_delta_method')
        evals[[4L]]$applicability<-if(cv[[D]]$kind=='StudentT3')'WithholdUnlessEstimatorSpecificMomentEvidence'else'PendingEstimatorSpecificQualification'
        evals[[5L]]$failure_event<-'terminal_scientific_failure_of_required_robust_port'
        evals[[5L]]$not_failure<-list('pending','interruption','reference_unavailable','unresolved')
        list(id=sid,design=cv,count=N,error_law=cv[[D]],observed_type=sl_c_type('Real',list(sl_c_dim(N))),
            roles=roles,truth=truth,reference=ref,reference_factor=beta,relations=relations,evaluations=evals,
            pairing=list(shared_observed_data=TRUE,independent_design_and_error=TRUE,realized=FALSE))
    })
    list(schema='SimLang-W3D1-regression-contracts-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        registry=reg,study=sk,target=tk,methods=mk,method_specs=methods,evaluations=ek,policy=policy,
        observed=list('x','y'),observed_tokens=tokens[1:2],truth_token=tokens[[3L]],private_tokens=tokens[3:6],
        error_draw=eps$name,design_factor=n,slope_factor=beta,law_factor=D,scenarios=scenarios,replication=list(seed=seed,replicates=B),
        runnable=FALSE,scientific_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w3d1_check <- function(candidate,source,profile,namespace,revision){
    sl_w1b_need(identical(candidate,sl_w3d1_contracts(source,profile,namespace,revision)),'REG_REPLAY','regression contracts differ from source reconstruction')
    invisible(TRUE)
}
