# W2E1: scoped source-bound metric template and exact-target binding.
# Only the registered squared-error/root-expectation form is admitted here.
sl_w2e1_contracts <- function(source,profile,namespace,revision){
    need <- sl_w1b_need
    ds <- sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==2L&&setequal(vapply(ds,function(a)a$tag,character(1)),c('metric_declaration','study_declaration')),'METRIC_MODULE','one metric and one study required')
    mt <- Filter(function(a)a$tag=='metric_declaration',ds)[[1L]]
    d <- Filter(function(a)a$tag=='study_declaration',ds)[[1L]]
    b <- mt$body
    need(length(b)==5L&&identical(vapply(b,function(a)a$tag,character(1)),c('target_slot','input_slot','input_slot','binding','binding')),'METRIC_TEMPLATE','target, two inputs and two staged bindings required')
    tn <- b[[1L]]$name;en <- b[[2L]]$name;tr <- b[[3L]]$name;cn <- b[[4L]]$name;vn <- b[[5L]]$name
    need(!anyDuplicated(c(tn,en,tr,cn,vn))&&identical(sl_b_type(b[[1L]]$type),sl_c_type('Real'))&&is.null(b[[4L]]$type)&&is.null(b[[5L]]$type),'METRIC_TYPES','distinct slots and scalar Real target required')
    name_is <- function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    for(i in 2:3)need(sl_f_call(b[[i]]$type,c('Estimate','Truth')[[i-1L]],1L)&&name_is(sl_b_ungroup(b[[i]]$type)$arguments[[1L]]$expression,tn),'METRIC_ROLE','inputs must share template target')
    co <- sl_b_ungroup(b[[4L]]$expression)
    need(identical(co$tag,'superscript_power')&&identical(co$exponent,'2')&&sl_f_call(co$base,'error',2L),'METRIC_CONTRIBUTION','squared scientific error required')
    ea <- sl_b_ungroup(co$base)$arguments
    need(name_is(ea[[1L]]$expression,en)&&name_is(ea[[2L]]$expression,tr),'METRIC_ERROR','ordered aligned estimate and truth required')
    va <- sl_b_ungroup(b[[5L]]$expression)
    need(sl_f_call(va,'sqrt',1L),'METRIC_FUNCTIONAL','root expectation required')
    ex <- sl_b_ungroup(va$arguments[[1L]]$expression)
    need(identical(ex$tag,'call')&&identical(ex$callee$tag,'math_callable')&&identical(ex$callee$name,'expectation')&&length(ex$arguments)==1L&&is.null(ex$arguments[[1L]]$name)&&name_is(ex$arguments[[1L]]$expression,cn),'METRIC_STAGE','expectation must bind declared contribution')
    bs <- d$body;tags <- vapply(bs,function(a)a$tag,character(1))
    required <- c('aims','design','generate','targets','inline_method','evaluate','replication')
    need(length(tags)==7L&&setequal(tags,required),'METRIC_STUDY','singleton inline components required')
    block <- function(t)bs[[match(t,tags)]]$body
    de <- block('design');fs <- Filter(function(a)a$tag=='binding',de);pub <- Filter(function(a)a$tag=='public',de)
    need(length(fs)==3L&&length(pub)==1L&&length(de)==4L,'METRIC_DESIGN','three factors and one public directive required')
    fn <- vapply(fs,function(a)a$name,character(1));need(!anyDuplicated(fn),'METRIC_NAMES','distinct factors required')
    factors <- setNames(lapply(fs,function(a){
        t <- sl_b_type(a$type);z <- sl_b_ungroup(a$expression)
        v <- lapply(if(z$tag=='sequence')z$items else list(z),sl_f_literal)
        need(length(v)>0L&&all(vapply(v,function(x)sl_b_membership(t,x)$status=='satisfied',logical(1)))&&!anyDuplicated(lapply(v,function(x)x$exact)),'METRIC_FACTOR','exact distinct typed factors required')
        list(type=t,values=v)
    }),fn)
    g <- block('generate')
    need(length(g)==2L&&identical(vapply(g,function(a)a$tag,character(1)),c('draw','observe')),'METRIC_GENERATOR','one observed draw required')
    x <- g[[1L]];n <- x$count$name
    need(identical(x$count$tag,'name')&&n %in% fn&&identical(factors[[n]]$type$domain,'PositiveInteger')&&identical(pub[[1L]]$names,list(n))&&identical(g[[2L]]$names,list(x$name))&&!length(x$parents)&&!x$name %in% fn,'METRIC_OBSERVATION','observed vector and public count required')
    need(sl_f_call(x$law,'Normal',2L),'METRIC_LAW','Normal law required')
    aa <- lapply(sl_b_ungroup(x$law)$arguments,function(a)sl_b_ungroup(a$expression));mu<-aa[[1L]]$name;sd<-aa[[2L]]$base$name
    need(identical(aa[[1L]]$tag,'name')&&identical(aa[[2L]]$tag,'superscript_power')&&identical(aa[[2L]]$exponent,'2')&&length(mu)==1L&&length(sd)==1L&&setequal(c(n,mu,sd),fn)&&identical(factors[[mu]]$type$domain,'Real')&&identical(factors[[sd]]$type$domain,'PositiveReal'),'METRIC_LAW','private mean and squared positive scale required')
    tt <- block('targets');need(length(tt)==1L&&identical(tt[[1L]]$tag,'target'),'METRIC_TARGET','one target required');tt<-tt[[1L]]
    need(identical(sl_b_type(tt$type),sl_c_type('Real'))&&name_is(tt$expression,mu),'METRIC_TARGET','source mean estimand required')
    m <- bs[[match('inline_method',tags)]];o<-m$body
    need(length(o)==1L&&identical(o[[1L]]$tag,'output'),'METRIC_METHOD','one output required');o<-o[[1L]]
    need(sl_f_call(o$type,'Estimate',1L)&&name_is(sl_b_ungroup(o$type)$arguments[[1L]]$expression,tt$name)&&sl_f_call(o$expression,'mean',1L)&&name_is(sl_b_ungroup(o$expression)$arguments[[1L]]$expression,x$name),'METRIC_METHOD','aligned observed mean estimate required')
    es <- block('evaluate');need(length(es)==2L&&all(vapply(es,function(a)identical(a$tag,'evaluation')&&!is.null(a$name),logical(1))),'METRIC_EVALUATION','metric then uncertainty request required')
    e <- es[[1L]];u <- es[[2L]];call<-sl_b_ungroup(e$expression)
    need(identical(call$tag,'call')&&name_is(call$callee,mt$name)&&length(call$arguments)==3L&&all(vapply(call$arguments,function(a)!is.null(a$name),logical(1))),'METRIC_CALL','named template binding required')
    an <- vapply(call$arguments,function(a)a$name,character(1))
    need(setequal(an,c(tn,en,tr))&&!anyDuplicated(an),'METRIC_ARGUMENTS','exact template slots required')
    args<-setNames(lapply(call$arguments,function(a)sl_b_ungroup(a$expression)),an)
    need(identical(args[[tn]]$tag,'target_identity')&&identical(args[[tn]]$name,tt$name),'METRIC_TARGET_BINDING','explicit target identity required')
    a<-args[[en]]
    need(identical(a$tag,'field')&&name_is(a$object,m$name)&&identical(a$name,o$name),'METRIC_PORT','exact estimate port required')
    a<-args[[tr]]
    need(sl_f_call(a,'reference',1L),'METRIC_REFERENCE','explicit reference request required')
    a<-sl_b_ungroup(a$arguments[[1L]]$expression)
    need(identical(a$tag,'target_identity')&&identical(a$name,tt$name),'METRIC_REFERENCE','reference must match bound target')
    need(sl_f_call(u$expression,'mcse',1L)&&name_is(sl_b_ungroup(u$expression)$arguments[[1L]]$expression,e$name),'METRIC_MCSE','uncertainty of exact evaluation required')
    need(!anyDuplicated(c(fn,x$name,tt$name,m$name,o$name,e$name,u$name,mt$name)),'METRIC_NAMES','distinct study and metric interface names required')
    rp<-block('replication');rn<-vapply(rp,function(a)a$name,character(1))
    need(length(rp)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rp,function(a)a$tag=='binding'&&is.null(a$type),logical(1))),'METRIC_REPLICATION','fixed replication required')
    seed<-sl_f_integer(sl_f_literal(rp[[match('seed',rn)]]$expression),2147483647L,FALSE);B<-sl_f_integer(sl_f_literal(rp[[match('replicates',rn)]]$expression))
    key<-function(k,id)sl_key(k,sl_i3_path(namespace,d$name,id),revision)
    sk<-key('study','study');gk<-key('generator','generate');tk<-key('target',tt$name);mk<-key('method',m$name);ek<-key('evaluation',e$name);uk<-key('evaluation',u$name);mk0<-sl_key('metric',sl_i3_path(namespace,mt$name),revision)
    tc<-sl_d_target_contract('estimand',sl_c_type('Real'),sl_ast_payload(tt$expression),setNames(list(factors[[mu]]$type),mu),'scenario','original','scalar')
    template<-list(target_slot=tn,estimate_slot=en,truth_slot=tr,contribution_slot=cn,value_slot=vn,syntax=sl_ast_payload(mt),contribution_type=sl_c_type('NonnegativeReal'),value_type=sl_c_type('NonnegativeReal'),contribution_stage='replicate',functional_stage='population',contribution='squared_error',functional='sqrt_expectation')
    reg<-sl_registry(namespace);put<-function(k,p,edges=list())reg<<-sl_reg_add(reg,sl_record(k,p,edges))
    put(mk0,template);put(gk,list(observed=x$name,law=sl_ast_payload(x$law)));put(tk,tc,list(sl_edge('data',gk)))
    put(mk,list(output=o$name,syntax=sl_ast_payload(m)),list(sl_edge('data',gk),sl_edge('descriptive',tk)))
    put(ek,list(template=mk0,syntax=sl_ast_payload(e)),list(sl_edge('template',mk0),sl_edge('data',mk),sl_edge('data',tk)))
    put(uk,list(operation='mcse',syntax=sl_ast_payload(u)),list(sl_edge('data',ek)))
    put(sk,list(name=d$name),lapply(list(gk,tk,mk,ek,uk,mk0),function(k)sl_edge('descriptive',k)));sl_reg_check(reg)
    sources<-list(sl_d_source(reg,sk,x$name,'observed'),sl_d_source(reg,sk,n,'public'),sl_d_source(reg,sk,mu,'generator_private',TRUE),sl_d_source(reg,sk,sd,'generator_private'))
    policy<-sl_d_policy(reg,sk,sources,list(sl_d_consumer(reg,sk,mk,'method')))
    policy<-sl_d_grant(policy,sl_d_source_token(sources[[1L]]),mk,'observed','source_observe_directive')
    combos<-list(list())
    for(k in names(factors)){
        need(length(combos)*length(factors[[k]]$values)<=24L,'METRIC_SCENARIOS','bounded scenario roster')
        nexts<-list();for(cv in combos)for(v in factors[[k]]$values){cc<-cv;cc[[k]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts
    }
    need(length(combos)*as.double(B)<=12000,'METRIC_BUDGET','bounded prospective units')
    scenarios<-lapply(combos,function(cv){
        parts<-list('scenario');for(k in sort(names(cv),method='radix')){z<-cv[[k]]$exact;parts<-c(parts,list(k,factors[[k]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        sid<-do.call(sl_i3_path,parts);N<-sl_f_integer(cv[[n]])
        ge<-lapply(names(factors),function(k)sl_c_binding(factors[[k]]$type,cv[[k]],TRUE));names(ge)<-names(factors)
        law<-sl_w1c_infer(x$law,ge)
        need(all(vapply(law$obligations,function(a)a$status!='violated',logical(1))),'METRIC_DOMAIN','law domain violation')
        env<-setNames(list(sl_c_binding(sl_c_type('Real',list(sl_c_dim(N))),authorized=TRUE)),x$name)
        est<-sl_w1c_infer(o$expression,env)
        need(identical(est$type,sl_c_type('Real')),'METRIC_ESTIMATE','scalar Real estimate required')
        id<-sl_d_instance(reg,tk,cv[mu],sl_d_scope(sk,sid))
        role<-sl_d_role(reg,'Estimate',id,est$type,list(port=sl_d_port(reg,mk,o$name),scale='original',coordinates='scalar'))
        truth<-sl_d_role(reg,'Truth',id,sl_c_type('Real'))
        ref<-sl_d_reference(reg,id,'Exact','source_factor','source_design')
        relation<-sl_d_relation(reg,'error',role,truth,ref)
        list(id=sid,design=cv,count=N,law=law,estimate=est,role=role,truth=truth,reference=ref,relation=relation,reference_factor=mu,
             metric=list(key=ek,template=mk0,identity=id,declared=B,denominator_policy='complete_declared_eligible_cohort',missing_operands='withhold_point_estimate',status='ContractCandidate',value=NULL),
             uncertainty=list(key=uk,operand=ek,method='delta_sqrt_mean_squared_error',conditions=list('complete_cohort','at_least_two_units','positive_mean_squared_error','finite_second_moment_of_contributions','iid_outer_unit_premise'),status='UncertaintyPending',value=NULL))
    })
    list(schema='SimLang-W2E1-metric-contracts-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),registry=reg,study=sk,target=tk,method=mk,metric=mk0,evaluation=ek,uncertainty=uk,template=template,observed=x$name,output=o$name,policy=policy,scenarios=scenarios,replication=list(seed=seed,replicates=B),runnable=FALSE,scientific_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w2e1_check <- function(p,source,profile,namespace,revision){
    sl_w1b_need(identical(p,sl_w2e1_contracts(source,profile,namespace,revision)),'METRIC_REPLAY','metric contract differs from source replay')
    invisible(TRUE)
}
