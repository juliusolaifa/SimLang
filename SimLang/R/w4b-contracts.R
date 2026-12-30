# W4B1: finite percentile bootstrap scientific contract, not execution.
# The inverse empirical CDF convention is explicit: no interpolation.
# One dedicated resampling stream per outer unit, with fixed child offsets.
sl_w4b1_grid_local <- function(grid,n){
    sl_w1b_need(is.double(grid)&&length(grid)==1L&&is.finite(grid)&&grid==floor(grid)&&grid>=2&&grid<=2^32&&
        is.integer(n)&&length(n)==1L&&!is.na(n)&&n>=2L&&n<=100L&&n<=grid,
        'BOOT_GRID','bounded exact integer grid and index extent required')
    q<-floor(grid/as.double(n));cut<-q*n
    list(grid=grid,count=n,equal_preimages=q,accept_through=cut,rejected_numerators=grid-cut,
        mapping='accept_1_to_cut_then_1_plus_remainder_of_numerator_minus_one')
}
sl_w4b1_procedure <- function(n){
    n<-sl_5a_int(n,2L,100L);B<-999L;tries<-4L
    grid<-sl_w4b1_grid_local(sl_5b_m[[1L]],n)
    # Exact rational probabilities 1/40 and 39/40; ceil(B*p).
    ranks<-c(as.integer((B+39L)%/%40L),as.integer((39L*B+39L)%/%40L))
    list(schema='SimLang-W4B1-finite-bootstrap-v0.1',estimator='mean',variant='nonparametric_percentile',
        count=n,inner_replicates=B,level='0.95',probabilities=list(list(numerator=1L,denominator=40L),list(numerator=39L,denominator=40L)),
        quantile='inverse_empirical_cdf_type1',ranks=as.list(ranks),interval='closed',inner_law='iid_with_replacement_from_observed_empirical_measure',
        conditional_moments=list(mean='sample_mean',variance='sum_centered_squares_divided_by_n_squared',scope='ideal_conditional_empirical_law'),
        randomization=list(role='resampling',grid=grid,attempts_per_index=tries,steps_per_resample=as.integer(n*tries),
            budget=as.integer(B*n*tries),allocation='dedicated_outer_method_stream_fixed_disjoint_child_index_blocks_r1',
            index_rule='first_accepted_numerator_in_reserved_block',exhaustion='unresolved_no_interval_no_substitution',
            ideal_uniform_grid_assumption=TRUE,backend_exact_iid_established=FALSE),
        completion='all_999_inner_means_required',outer_contributions_per_unit=1L,
        finite_procedure_not_ideal_conditional_interval=TRUE,numerical_realization='pending',scientific_admission=FALSE)
}
# Prospective logical child offsets; no RNG calls or allocation of states.
sl_w4b1_child_local <- function(contract,inner,index){
    sl_w1b_need(identical(contract,sl_w4b1_procedure(contract$count)),'BOOT_PROCEDURE','exact registered procedure required')
    j<-sl_5a_int(inner,1L,contract$inner_replicates);k<-sl_5a_int(index,1L,contract$count)
    a<-contract$randomization$attempts_per_index
    span<-sl_c5_reserved_child(contract$inner_replicates,contract$count,a,contract$randomization$budget,j,k)
    c(list(inner=j,index=k,logical_path=list('inner',as.character(j),'index',as.character(k))),span)
}
sl_w4b1_contracts <- function(source,profile,namespace,revision){
    need<-sl_w1b_need;need(is.raw(source),'BOOT_SOURCE','raw source required')
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    ds<-sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'BOOT_MODULE','one study required')
    d<-ds[[1L]];bs<-d$body;tags<-vapply(bs,function(a)a$tag,character(1))
    required<-c('aims','design','generate','targets','inline_method','evaluate','replication')
    need(length(tags)==7L&&setequal(tags,required),'BOOT_COMPONENTS','singleton inline components required')
    block<-function(t)bs[[match(t,tags)]]$body
    front<-sl_fixed_normal_design_local(block,'BOOT')
    factors<-front$factors;fn<-front$factor_names;x<-front$draw;n<-front$count;mu<-front$mean;sd<-front$sd;tt<-front$target
    name_is<-function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    args<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)sl_b_ungroup(q$expression))
    argnames<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)q$name)
    call_is<-function(a,n,k){a<-sl_b_ungroup(a);identical(a$tag,'call')&&name_is(a$callee,n)&&length(a$arguments)==k}
    m<-bs[[match('inline_method',tags)]];st<-m$body
    need(length(st)==1L&&identical(st[[1L]]$tag,'output'),'BOOT_METHOD','one bootstrap confidence output required')
    o<-st[[1L]];q<-sl_b_ungroup(o$expression)
    need(sl_f_call(o$type,'ConfidenceSet',1L)&&name_is(args(o$type)[[1L]],tt$name)&&
        call_is(q,'bootstrap_interval',4L)&&identical(argnames(q),list(NULL,'estimator','replicates','level')),
        'BOOT_METHOD','literal finite percentile bootstrap contract required')
    aa<-args(q)
    need(name_is(aa[[1L]],x$name)&&name_is(aa[[2L]],'mean')&&
        identical(sl_f_integer(sl_f_literal(aa[[3L]])),999L)&&
        identical(sl_f_literal(aa[[4L]])$exact,sl_b_scalar('0.95')$exact),
        'BOOT_PROCEDURE','observed sample, mean, exactly 999 resamples and level 0.95 required')
    es<-block('evaluate')
    need(length(es)==3L&&all(vapply(es,function(a)a$tag=='evaluation'&&!is.null(a$name),logical(1))),
        'BOOT_EVALUATION','coverage, failure and MCSE required')
    en<-vapply(es,function(a)a$name,character(1));ops<-c('coverage','failure_rate','mcse')
    for(i in 1:3)need(sl_f_call(es[[i]]$expression,ops[[i]],1L),'BOOT_EVALUATION','exact evaluation operations required')
    for(i in 1:2){
        v<-args(es[[i]]$expression)[[1L]]
        need(identical(v$tag,'field')&&name_is(v$object,m$name)&&identical(v$name,o$name),'BOOT_PORT','aligned confidence port required')
    }
    need(name_is(args(es[[3L]]$expression)[[1L]],en[[1L]]),'BOOT_MCSE','MCSE must reference coverage')
    names0<-c(fn,x$name,tt$name,m$name,o$name,en)
    need(!anyDuplicated(names0)&&!any(names0 %in% c('context','observed','targets','bootstrap_interval','mean','coverage','failure_rate','mcse')),
        'BOOT_NAMES','distinct nonreserved interfaces required')
    rp<-block('replication');rn<-vapply(rp,function(a)a$name,character(1))
    need(length(rp)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rp,function(a)a$tag=='binding'&&is.null(a$type),logical(1))),
        'BOOT_REPLICATION','fixed outer replication required')
    seed<-sl_f_integer(sl_f_literal(rp[[match('seed',rn)]]$expression),2147483647L,FALSE)
    B<-sl_f_integer(sl_f_literal(rp[[match('replicates',rn)]]$expression))
    key<-function(k,id)sl_key(k,sl_i3_path(namespace,d$name,id),revision)
    sk<-key('study','study');gk<-key('generator','generate');tk<-key('target',tt$name);mk<-key('method',m$name)
    ek<-setNames(lapply(en,function(a)key('evaluation',a)),en)
    tc<-sl_d_target_contract('estimand',sl_c_type('Real'),sl_ast_payload(tt$expression),setNames(list(factors[[mu]]$type),mu),'scenario','original','scalar')
    reg<-sl_registry(namespace);put<-function(k,p,edges=list())reg<<-sl_reg_add(reg,sl_record(k,p,edges))
    put(gk,list(observed=x$name,law=sl_ast_payload(x$law)));put(tk,tc,list(sl_edge('data',gk)))
    put(mk,list(output=o$name,syntax=sl_ast_payload(m),procedure='finite_percentile_mean_999_type1_r1'),list(sl_edge('data',gk),sl_edge('descriptive',tk)))
    deps<-list(list(mk,tk),list(mk),list(ek[[1L]]))
    for(i in 1:3)put(ek[[i]],list(operation=ops[[i]],syntax=sl_ast_payload(es[[i]])),lapply(deps[[i]],function(k)sl_edge('data',k)))
    put(sk,list(name=d$name),lapply(c(list(gk,tk,mk),unname(ek)),function(k)sl_edge('descriptive',k)));sl_reg_check(reg)
    sources<-list(sl_d_source(reg,sk,x$name,'observed'),sl_d_source(reg,sk,n,'public'),sl_d_source(reg,sk,mu,'generator_private',TRUE),sl_d_source(reg,sk,sd,'generator_private'))
    tokens<-lapply(sources,sl_d_source_token)
    policy<-sl_d_policy(reg,sk,sources,c(list(sl_d_consumer(reg,sk,mk,'method')),lapply(unname(ek),function(k)sl_d_consumer(reg,sk,k,'evaluation'))))
    for(k in c(list(mk),unname(ek)))policy<-sl_d_grant(policy,tokens[[1L]],k,'observed','source_observe_directive')
    policy<-sl_d_grant(policy,tokens[[2L]],mk,'public','source_public_directive')
    for(i in c(1L,3L))policy<-sl_d_grant(policy,tokens[[3L]],ek[[i]],'reference','aligned_truth_reference')
    combos<-list(list())
    for(k in names(factors)){
        need(length(combos)*length(factors[[k]]$values)<=24L,'BOOT_SCENARIOS','bounded scenario roster')
        nexts<-list();for(cv in combos)for(v in factors[[k]]$values){cc<-cv;cc[[k]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts
    }
    need(length(combos)*as.double(B)<=12000,'BOOT_OUTER_BUDGET','bounded prospective outer units')
    scenarios<-lapply(combos,function(cv){
        parts<-list('scenario');for(k in sort(names(cv),method='radix')){z<-cv[[k]]$exact;parts<-c(parts,list(k,factors[[k]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        sid<-do.call(sl_i3_path,parts);N<-sl_f_integer(cv[[n]]);proc<-sl_w4b1_procedure(N)
        ge<-lapply(names(factors),function(k)sl_c_binding(factors[[k]]$type,cv[[k]],TRUE));names(ge)<-names(factors)
        law<-sl_w1c_infer(x$law,ge);need(all(vapply(law$obligations,function(a)a$status!='violated',logical(1))),'BOOT_LAW','Normal law domain required')
        id<-sl_d_instance(reg,tk,cv[mu],sl_d_scope(sk,sid))
        role<-sl_d_role(reg,'ConfidenceSet',id,sl_d_set_type(sl_c_type('Real')),list(port=sl_d_port(reg,mk,o$name),procedure=mk,level='0.95',representation='closed_interval',scale='original',coordinates='scalar'))
        truth<-sl_d_role(reg,'Truth',id,sl_c_type('Real'));ref<-sl_d_reference(reg,id,'Exact','source_factor','source_design')
        relation<-sl_d_relation(reg,'covers',role,truth,ref)
        evs<-lapply(1:3,function(i)list(key=ek[[i]],operation=ops[[i]],population='eligible',target=id,port=role$qualifiers$port,
            operand=if(i==3L)ek[[1L]]else NULL,declared=B,
            denominator_policy=c('complete_eligible_resolved_membership','complete_eligible_terminal_port_status','complete_eligible_outer_binary_moments')[i],
            status='ContractCandidate',value=NULL))
        names(evs)<-en
        list(id=sid,design=cv,count=N,law=law,observed_type=sl_c_type('Real',list(sl_c_dim(N))),role=role,truth=truth,reference=ref,
            reference_factor=mu,relation=relation,procedure=proc,evaluations=evs)
    })
    list(schema='SimLang-W4B1-bootstrap-contracts-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        study=sk,registry=reg,target=tk,method=mk,output=o$name,evaluations=ek,observed=x$name,public_count=n,policy=policy,
        observed_token=tokens[[1L]],public_token=tokens[[2L]],truth_token=tokens[[3L]],scale_token=tokens[[4L]],
        scenarios=scenarios,replication=list(seed=seed,replicates=B,inner_replicates=999L,
            declared_outer=as.integer(length(scenarios)*B),declared_inner=as.integer(length(scenarios)*B*999L)),
        failure_contract=list(pending_is_failure=FALSE,missing_reference_is_failure=FALSE,inner_exhaustion='unresolved',
            incomplete_inner_means='withhold_interval',outer_mcse_requires='complete_outer_membership_and_iid_model_applicability'),
        runnable=FALSE,scientific_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w4b1_check <- function(candidate,source,profile,namespace,revision){
    sl_w1b_need(identical(candidate,sl_w4b1_contracts(source,profile,namespace,revision)),'BOOT_REPLAY','bootstrap contract differs from source replay')
    invisible(TRUE)
}
