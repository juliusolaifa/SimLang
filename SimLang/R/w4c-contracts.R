# W4C1: scientific contract for per-scenario precision monitoring.
# No confidence sequence chosen, no stochastic execution or stopping decision.
sl_w4c1_contracts <- function(source,profile,namespace,revision){
    need<-sl_w1b_need;need(is.raw(source),'PREC_SOURCE','raw source required')
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    ds<-sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'PREC_MODULE','one study required')
    d<-ds[[1L]];bs<-d$body;tags<-vapply(bs,function(a)a$tag,character(1))
    required<-c('aims','design','generate','targets','inline_method','evaluate','replication')
    need(length(tags)==length(required)&&setequal(tags,required),'PREC_COMPONENTS','singleton study components required')
    block<-function(t)bs[[match(t,tags)]]$body
    front<-sl_fixed_normal_design_local(block,'PREC')
    factors<-front$factors;fn<-front$factor_names;x<-front$draw;n<-front$count;mu<-front$mean;sd<-front$sd;tt<-front$target
    name_is<-function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    args<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)sl_b_ungroup(q$expression))
    argnames<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)q$name)
    m<-bs[[match('inline_method',tags)]];st<-m$body
    need(!anyDuplicated(c(fn,x$name,tt$name,m$name)),'PREC_NAMES','distinct method and design interfaces required')
    spec<-sl_fixed_student_specs_local(list(m),profile,fn,x,n,tt,m$name)[[1L]]
    need(is.null(spec$guard)&&!is.null(spec$estimate),'PREC_STUDENT','ordinary Student mean and confidence outputs required')
    es<-block('evaluate')
    need(length(es)==2L&&all(vapply(es,function(a)a$tag=='evaluation'&&!is.null(a$name),logical(1))),'PREC_EVALUATIONS','coverage and its MCSE required')
    en<-vapply(es,function(a)a$name,character(1))
    need(!anyDuplicated(c(fn,x$name,tt$name,m$name,en))&&sl_f_call(es[[1L]]$expression,'coverage',1L)&&
        sl_f_call(es[[2L]]$expression,'mcse',1L),'PREC_EVALUATIONS','distinct exact evaluation requests required')
    v<-args(es[[1L]]$expression)[[1L]]
    need(identical(v$tag,'field')&&name_is(v$object,m$name)&&identical(v$name,spec$output)&&
        name_is(args(es[[2L]]$expression)[[1L]],en[[1L]]),'PREC_OPERAND','coverage of confidence port and MCSE of coverage required')
    rp<-block('replication')
    need(length(rp)==6L&&all(vapply(rp[1:5],function(a)a$tag=='binding'&&is.null(a$type),logical(1)))&&
        identical(vapply(rp[1:5],function(a)a$name,character(1)),c('seed','minimum','maximum','monitor','scope'))&&rp[[6L]]$tag=='until',
        'PREC_REPLICATION','exact ordered sequential contract required')
    int<-function(a)sl_f_integer(sl_f_literal(a))
    seed<-sl_f_integer(sl_f_literal(rp[[1L]]$expression),2147483647L,FALSE)
    minimum<-int(rp[[2L]]$expression);maximum<-int(rp[[3L]]$expression);mon<-rp[[4L]]$expression
    need(identical(sl_b_ungroup(mon)$tag,'call')&&name_is(sl_b_ungroup(mon)$callee,'every')&&
        identical(argnames(mon),list(NULL,'unit'))&&name_is(args(mon)[[2L]],'replicates')&&
        name_is(rp[[5L]]$expression,'per_scenario'),'PREC_MONITOR','per-scenario replication looks required')
    step<-int(args(mon)[[1L]])
    need(minimum==1000L&&maximum==100000L&&step==1000L,'PREC_LOOKS','registered original 100-look schedule required')
    until<-sl_b_ungroup(rp[[6L]]$expression)
    # Compare exact source expression against a structurally derived template.
    template<-paste0('width(confidence_sequence(',en[[1L]],', level = 0.95)) \u2264 0.01')
    expected<-sl_parse(charToRaw(enc2utf8(template)),profile,'expression')$tree
    need(identical(sl_ast_payload(until),sl_ast_payload(expected)),'PREC_STOP','registered confidence-sequence width goal required')
    looks<-as.list(seq.int(minimum,maximum,by=step))
    key<-function(k,id)sl_key(k,sl_i3_path(namespace,d$name,id),revision)
    sk<-key('study','study');gk<-key('generator','generate');tk<-key('target',tt$name);mk<-key('method',m$name)
    ek<-setNames(lapply(en,function(a)key('evaluation',a)),en)
    tc<-sl_d_target_contract('estimand',sl_c_type('Real'),sl_ast_payload(tt$expression),setNames(list(factors[[mu]]$type),mu),'scenario','original','scalar')
    reg<-sl_registry(namespace);put<-function(k,p,edges=list())reg<<-sl_reg_add(reg,sl_record(k,p,edges))
    put(gk,list(observed=x$name,law=sl_ast_payload(x$law)));put(tk,tc,list(sl_edge('data',gk)))
    put(mk,spec,list(sl_edge('data',gk),sl_edge('descriptive',tk)))
    put(ek[[1L]],list(operation='coverage',syntax=sl_ast_payload(es[[1L]])),list(sl_edge('data',mk),sl_edge('data',tk)))
    put(ek[[2L]],list(operation='mcse',syntax=sl_ast_payload(es[[2L]])),list(sl_edge('data',ek[[1L]])))
    put(sk,list(name=d$name,stopping_syntax=sl_ast_payload(until)),lapply(c(list(gk,tk,mk),unname(ek)),function(k)sl_edge('descriptive',k)));sl_reg_check(reg)
    sources<-list(sl_d_source(reg,sk,x$name,'observed'),sl_d_source(reg,sk,n,'public'),sl_d_source(reg,sk,mu,'generator_private',TRUE),sl_d_source(reg,sk,sd,'generator_private'))
    tokens<-lapply(sources,sl_d_source_token)
    policy<-sl_d_policy(reg,sk,sources,c(list(sl_d_consumer(reg,sk,mk,'method')),lapply(unname(ek),function(k)sl_d_consumer(reg,sk,k,'evaluation'))))
    for(k in c(list(mk),unname(ek))){
        policy<-sl_d_grant(policy,tokens[[1L]],k,'observed','source_observe_directive')
        policy<-sl_d_grant(policy,tokens[[2L]],k,'public','source_public_directive')
    }
    for(k in unname(ek))policy<-sl_d_grant(policy,tokens[[3L]],k,'reference','aligned_truth_reference')
    combos<-list(list())
    for(k in names(factors)){
        need(length(combos)*length(factors[[k]]$values)<=10L,'PREC_SCENARIOS','bounded prospective scenario roster')
        nexts<-list();for(cv in combos)for(v in factors[[k]]$values){cc<-cv;cc[[k]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts
    }
    scenarios<-lapply(combos,function(cv){
        parts<-list('scenario');for(k in sort(names(cv),method='radix')){z<-cv[[k]]$exact;parts<-c(parts,list(k,factors[[k]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        sid<-do.call(sl_i3_path,parts);N<-sl_f_integer(cv[[n]])
        need(N>=2L&&N<=100L,'PREC_COUNT','bounded Student sample size required')
        ge<-lapply(names(factors),function(k)sl_c_binding(factors[[k]]$type,cv[[k]],TRUE));names(ge)<-names(factors)
        law<-sl_w1c_infer(x$law,ge);need(all(vapply(law$obligations,function(a)a$status!='violated',logical(1))),'PREC_LAW','Normal law domain required')
        env<-ge[n];env[[x$name]]<-sl_c_binding(sl_c_type('Real',list(sl_c_dim(N))),authorized=TRUE)
        typed<-list()
        for(a in st[1:3]){
            z<-sl_w1c_infer(a$expression,env);need(all(vapply(z$obligations,function(b)b$status!='violated',logical(1))),'PREC_LOCAL_TYPE','local domain violation')
            typed[[a$name]]<-z;env[[a$name]]<-sl_c_binding(z$type,authorized=TRUE)
        }
        est<-sl_w1c_infer(st[[4L]]$expression,env);ci<-sl_w1c_infer(st[[5L]]$expression,env)
        need(identical(est$type,sl_c_type('Real'))&&identical(ci$type,sl_d_set_type(sl_c_type('Real')))&&
            all(vapply(c(est$obligations,ci$obligations),function(b)b$status!='violated',logical(1))),'PREC_OUTPUT_TYPE','aligned scalar estimate and closed interval required')
        id<-sl_d_instance(reg,tk,cv[mu],sl_d_scope(sk,sid))
        role<-sl_d_role(reg,'ConfidenceSet',id,ci$type,list(port=sl_d_port(reg,mk,spec$output),procedure=mk,level='0.95',representation='closed_interval',scale='original',coordinates='scalar'))
        estimate<-sl_d_role(reg,'Estimate',id,est$type,list(port=sl_d_port(reg,mk,spec$estimate),scale='original',coordinates='scalar'))
        truth<-sl_d_role(reg,'Truth',id,sl_c_type('Real'));ref<-sl_d_reference(reg,id,'Exact','source_factor','source_design')
        evals<-setNames(lapply(1:2,function(i)list(key=ek[[i]],operation=c('coverage','mcse')[[i]],population='eligible_complete_ordered_prefix',
            target=id,port=role$qualifiers$port,operand=if(i==2L)ek[[1L]]else NULL,
            contribution='one_resolved_outer_binary_membership',denominator_policy='realized_eligible_prefix_not_maximum_or_available_subset',
            status='ContractCandidate',value=NULL)),en)
        precision<-list(scenario=sid,point_evaluation=ek[[1L]],target=id,port=role$qualifiers$port,
            scope='per_scenario',looks=looks,level=sl_b_scalar('0.95')$exact,width_goal=sl_b_scalar('0.01')$exact,
            width_comparison='less_than_or_equal',stopping_rule='first_qualified_attainment_or_cap',
            prefix='complete_ordered_resolved_outer_memberships',unresolved_monitor='no_qualified_decision',
            cap_is_attainment=FALSE,confidence_sequence_method=NULL,confidence_sequence_admitted=FALSE,
            fixed_time_mcse_is_confidence_sequence=FALSE,simultaneous_across_scenarios=FALSE,status='ConfidenceSequenceQualificationPending')
        list(id=sid,design=cv,count=N,law=law,observed_type=sl_c_type('Real',list(sl_c_dim(N))),typed=typed,role=role,estimate=estimate,
            truth=truth,reference=ref,reference_factor=mu,relation=sl_d_relation(reg,'covers',role,truth,ref),evaluations=evals,precision=precision)
    })
    list(schema='SimLang-W4C1-precision-contracts-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        registry=reg,study=sk,target=tk,method=mk,method_spec=spec,output=spec$output,observed=x$name,public_count=n,
        evaluations=ek,policy=policy,observed_token=tokens[[1L]],public_token=tokens[[2L]],truth_token=tokens[[3L]],scale_token=tokens[[4L]],
        scenarios=scenarios,replication=list(seed=seed,minimum=minimum,maximum=maximum,monitor_every=step,scope='per_scenario',looks=looks,
            declared_minimum=as.integer(length(scenarios)*minimum),declared_maximum=as.integer(length(scenarios)*maximum)),
        runnable=FALSE,scientific_admission=FALSE,confidence_sequence_authorized=FALSE,stopping_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w4c1_check <- function(candidate,source,profile,namespace,revision){
    sl_w1b_need(identical(candidate,sl_w4c1_contracts(source,profile,namespace,revision)),'PREC_REPLAY','precision contract differs from source replay')
    invisible(TRUE)
}
