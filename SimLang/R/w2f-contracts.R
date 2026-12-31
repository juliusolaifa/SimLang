# W2F1: bounded failure-aware static contracts; no stochastic execution.
sl_w2f1_contracts <- function(source,profile,namespace,revision){
    need<-sl_w1b_need
    ds<-sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'FAIL_MODULE','one study required')
    d<-ds[[1L]];bs<-d$body;tags<-vapply(bs,function(a)a$tag,character(1))
    required<-c('aims','design','generate','targets','evaluate','replication')
    need(length(tags)==8L&&sum(tags=='inline_method')==2L&&all(vapply(required,function(t)sum(tags==t)==1L,logical(1))),'FAIL_COMPONENTS','six singleton components and two methods required')
    block<-function(t)bs[[match(t,tags)]]$body
    name_is<-function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    call_is<-function(a,n,arity){a<-sl_b_ungroup(a);identical(a$tag,'call')&&name_is(a$callee,n)&&length(a$arguments)==arity}
    args<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)sl_b_ungroup(q$expression))
    argnames<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)q$name)
    field_is<-function(a,m,o){a<-sl_b_ungroup(a);identical(a$tag,'field')&&name_is(a$object,m)&&identical(a$name,o)}
    de<-block('design');fs<-Filter(function(a)a$tag=='binding',de);pub<-Filter(function(a)a$tag=='public',de)
    need(length(fs)==3L&&length(pub)==1L&&length(de)==4L,'FAIL_DESIGN','three factors and one public directive required')
    fn<-vapply(fs,function(a)a$name,character(1));need(!anyDuplicated(fn),'FAIL_NAMES','distinct factors required')
    factors<-setNames(lapply(fs,function(a){
        t<-sl_b_type(a$type);z<-sl_b_ungroup(a$expression)
        v<-lapply(if(z$tag=='sequence')z$items else list(z),sl_f_literal)
        need(length(v)>0L&&all(vapply(v,function(x)sl_b_membership(t,x)$status=='satisfied',logical(1)))&&!anyDuplicated(lapply(v,function(x)x$exact)),'FAIL_FACTOR','exact distinct typed factors required')
        list(type=t,values=v)
    }),fn)
    g<-block('generate');need(length(g)==2L&&identical(vapply(g,function(a)a$tag,character(1)),c('draw','observe')),'FAIL_GENERATOR','one observed draw required')
    x<-g[[1L]];n<-x$count$name
    need(identical(x$count$tag,'name')&&n %in% fn&&identical(factors[[n]]$type$domain,'PositiveInteger')&&identical(pub[[1L]]$names,list(n))&&identical(g[[2L]]$names,list(x$name))&&!length(x$parents)&&!x$name %in% fn,'FAIL_OBSERVATION','observed vector and public count required')
    need(sl_f_call(x$law,'Normal',2L),'FAIL_LAW','Normal law required')
    aa<-args(x$law);mu<-aa[[1L]]$name;sd<-aa[[2L]]$base$name
    need(identical(aa[[1L]]$tag,'name')&&identical(aa[[2L]]$tag,'superscript_power')&&identical(aa[[2L]]$exponent,'2')&&length(mu)==1L&&length(sd)==1L&&setequal(c(n,mu,sd),fn)&&identical(factors[[mu]]$type$domain,'Real')&&identical(factors[[sd]]$type$domain,'PositiveReal'),'FAIL_LAW','private mean and squared positive scale required')
    tt<-block('targets');need(length(tt)==1L&&identical(tt[[1L]]$tag,'target'),'FAIL_TARGET','one target required');tt<-tt[[1L]]
    need(identical(sl_b_type(tt$type),sl_c_type('Real'))&&name_is(tt$expression,mu),'FAIL_TARGET','private mean target required')
    methods<-bs[tags=='inline_method'];mn<-vapply(methods,function(a)a$name,character(1))
    need(!anyDuplicated(c(fn,x$name,tt$name,mn)),'FAIL_NAMES','distinct interfaces required')
    spec<-sl_fixed_student_specs_local(methods,profile,fn,x,n,tt,mn)
    guarded<-vapply(spec,function(a)!is.null(a$guard),logical(1));need(sum(guarded)==1L,'FAIL_METHOD_PAIR','one regular and one restricted procedure required')
    left<-spec[[which(!guarded)]];right<-spec[[which(guarded)]]
    es<-block('evaluate');need(length(es) %in% 6:8&&all(vapply(es,function(a)a$tag=='evaluation'&&!is.null(a$name),logical(1))),'FAIL_EVALUATIONS','six base requests and at most two optional declared loss evaluations required')
    en<-vapply(es,function(a)a$name,character(1));need(!anyDuplicated(en),'FAIL_EVALUATION_NAMES','unique evaluation names required')
    ex<-lapply(es,function(a)sl_b_ungroup(a$expression));op<-vapply(ex,function(a)if(identical(a$tag,'call')&&identical(a$callee$tag,'name'))a$callee$name else '',character(1))
    need(identical(op[1:6],c('coverage','coverage','joint_success_coverage','failure_rate','completion_bounds','paired_difference')) &&
        all(op[-(1:6)]=='penalized_loss'),'FAIL_EVALUATION_FORMS','registered ordered evaluation inventory required')
    for(i in c(1L,3L,4L))need(sl_f_call(ex[[i]],op[[i]],1L)&&field_is(args(ex[[i]])[[1L]],right$name,right$output),'FAIL_PORT','restricted confidence port required')
    need(call_is(ex[[2L]],'coverage',2L)&&identical(argnames(ex[[2L]]),list(NULL,'cohort'))&&field_is(args(ex[[2L]])[[1L]],right$name,right$output)&&name_is(args(ex[[2L]])[[2L]],'available'),'FAIL_AVAILABLE','explicit available cohort required')
    need(sl_f_call(ex[[5L]],'completion_bounds',1L)&&name_is(args(ex[[5L]])[[1L]],en[[1L]]),'FAIL_COMPLETION','completion of base eligible coverage required')
    pair<-args(ex[[6L]])
    need(call_is(ex[[6L]],'paired_difference',3L)&&identical(argnames(ex[[6L]]),list(NULL,NULL,'cohort'))&&sl_f_call(pair[[1L]],'coverage',1L)&&field_is(args(pair[[1L]])[[1L]],left$name,left$output)&&name_is(pair[[2L]],en[[1L]])&&name_is(pair[[3L]],'available'),'FAIL_PAIR','ordered jointly available contrast of base eligible coverages required')
    penalties<-lapply(ex[-(1:6)],function(a){
        need(call_is(a,'penalized_loss',5L)&&identical(argnames(a),
            list(NULL,'loss','failure','penalty','cohort')),'FAIL_PENALTY_SYNTAX',
            'explicit restricted port, loss, failure, penalty and cohort required')
        v<-args(a)
        need(field_is(v[[1L]],right$name,right$output)&&name_is(v[[2L]],'noncoverage')&&
            name_is(v[[3L]],'terminal_scientific_failure')&&name_is(v[[5L]],'eligible'),
            'FAIL_PENALTY_SCOPE','noncoverage loss on the registered exact restricted port required')
        sl_f_literal(v[[4L]])$literal
    })
    names(penalties)<-en[-(1:6)]
    rp<-block('replication');rn<-vapply(rp,function(a)a$name,character(1))
    need(length(rp)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rp,function(a)a$tag=='binding'&&is.null(a$type),logical(1))),'FAIL_REPLICATION','fixed replication required')
    seed<-sl_f_integer(sl_f_literal(rp[[match('seed',rn)]]$expression),2147483647L,FALSE);B<-sl_f_integer(sl_f_literal(rp[[match('replicates',rn)]]$expression))
    key<-function(k,id)sl_key(k,sl_i3_path(namespace,d$name,id),revision)
    sk<-key('study','study');gk<-key('generator','generate');tk<-key('target',tt$name);lk<-key('method',left$name);rk<-key('method',right$name)
    ek<-setNames(lapply(en,function(a)key('evaluation',a)),en)
    tc<-sl_d_target_contract('estimand',sl_c_type('Real'),sl_ast_payload(tt$expression),setNames(list(factors[[mu]]$type),mu),'scenario','original','scalar')
    reg<-sl_registry(namespace);put<-function(k,p,edges=list())reg<<-sl_reg_add(reg,sl_record(k,p,edges))
    put(gk,list(observed=x$name,law=sl_ast_payload(x$law)));put(tk,tc,list(sl_edge('data',gk)))
    put(lk,left,list(sl_edge('data',gk),sl_edge('descriptive',tk)));put(rk,right,list(sl_edge('data',gk),sl_edge('descriptive',tk)))
    for(i in seq_along(ek)){
        edges<-list(sl_edge('data',rk),sl_edge('data',tk))
        if(i %in% c(5L,6L))edges<-c(edges,list(sl_edge('data',ek[[1L]])))
        if(i==6L)edges<-c(edges,list(sl_edge('data',lk)))
        put(ek[[i]],list(operation=op[[i]],syntax=sl_ast_payload(es[[i]])),edges)
    }
    put(sk,list(name=d$name),lapply(c(list(gk,tk,lk,rk),unname(ek)),function(k)sl_edge('descriptive',k)));sl_reg_check(reg)
    sources<-list(sl_d_source(reg,sk,x$name,'observed'),sl_d_source(reg,sk,n,'public'),sl_d_source(reg,sk,mu,'generator_private',TRUE),sl_d_source(reg,sk,sd,'generator_private'))
    policy<-sl_d_policy(reg,sk,sources,c(lapply(list(lk,rk),function(k)sl_d_consumer(reg,sk,k,'method')),lapply(unname(ek),function(k)sl_d_consumer(reg,sk,k,'evaluation'))))
    for(k in list(lk,rk)){
        policy<-sl_d_grant(policy,sl_d_source_token(sources[[1L]]),k,'observed','source_observe_directive')
        policy<-sl_d_grant(policy,sl_d_source_token(sources[[2L]]),k,'public','source_public_directive')
    }
    for(i in seq_along(ek)){
        policy<-sl_d_grant(policy,sl_d_source_token(sources[[1L]]),ek[[i]],'observed','required_port_provenance')
        if(i!=4L)policy<-sl_d_grant(policy,sl_d_source_token(sources[[3L]]),ek[[i]],'reference','aligned_truth_reference')
    }
    # Exact staged source checks above, plus independent ordinary carrier inference.
    combos<-list(list())
    for(k in names(factors)){
        need(length(combos)*length(factors[[k]]$values)<=24L,'FAIL_SCENARIOS','bounded scenario roster')
        nexts<-list();for(cv in combos)for(v in factors[[k]]$values){cc<-cv;cc[[k]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts
    }
    need(length(combos)*as.double(B)<=12000,'FAIL_BUDGET','bounded prospective units')
    scenarios<-lapply(combos,function(cv){
        parts<-list('scenario');for(k in sort(names(cv),method='radix')){z<-cv[[k]]$exact;parts<-c(parts,list(k,factors[[k]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        sid<-do.call(sl_i3_path,parts);N<-sl_f_integer(cv[[n]]);need(N>=2L,'FAIL_COUNT','sample sd requires at least two observations')
        ge<-lapply(names(factors),function(k)sl_c_binding(factors[[k]]$type,cv[[k]],TRUE));names(ge)<-names(factors)
        law<-sl_w1c_infer(x$law,ge);need(all(vapply(law$obligations,function(a)a$status!='violated',logical(1))),'FAIL_DOMAIN','law domain violation')
        typed<-lapply(methods,function(m){
            env<-ge[n];env[[x$name]]<-sl_c_binding(sl_c_type('Real',list(sl_c_dim(N))),authorized=TRUE)
            st<-m$body;out<-list()
            for(a in st[1:3]){
                z<-sl_w1c_infer(a$expression,env);need(all(vapply(z$obligations,function(b)b$status!='violated',logical(1))),'FAIL_LOCAL_TYPE','local domain violation')
                env[[a$name]]<-sl_c_binding(z$type,authorized=TRUE);out[[a$name]]<-z
            }
            ci<-st[[length(st)]]$expression
            if(length(st)==4L)ci<-args(ci)[[1L]]
            z<-sl_w1c_infer(ci,env);need(identical(z$type,sl_d_set_type(sl_c_type('Real')))&&all(vapply(z$obligations,function(b)b$status!='violated',logical(1))),'FAIL_INTERVAL_TYPE','valid closed interval carrier required')
            list(locals=out,interval=z)
        });names(typed)<-mn
        id<-sl_d_instance(reg,tk,cv[mu],sl_d_scope(sk,sid))
        confidence<-function(k,o)sl_d_role(reg,'ConfidenceSet',id,sl_d_set_type(sl_c_type('Real')),list(port=sl_d_port(reg,k,o),procedure=k,level='0.95',representation='closed_interval',scale='original',coordinates='scalar'))
        lr<-confidence(lk,left$output);rr<-confidence(rk,right$output)
        er<-sl_d_role(reg,'Estimate',id,sl_c_type('Real'),list(port=sl_d_port(reg,lk,left$estimate),scale='original',coordinates='scalar'))
        truth<-sl_d_role(reg,'Truth',id,sl_c_type('Real'));ref<-sl_d_reference(reg,id,'Exact','source_factor','source_design')
        port<-rr$qualifiers$port;lp<-lr$qualifiers$port
        make<-function(i,pop,ports,operand,contribution,denom,type){
            list(key=ek[[i]],operation=op[[i]],population=pop,base_population='eligible',ports=ports,operand=operand,target=id,declared=B,
                contribution=contribution,denominator_policy=denom,result_type=type,status='ContractCandidate',value=NULL)
        }
        prob<-sl_c_type('Probability')
        evals<-list(
            make(1L,'eligible',list(port),NULL,'resolved_membership','complete_eligible_membership',prob),
            make(2L,'available',list(port),NULL,'resolved_membership','resolved_available_count_positive_after_complete_classification',prob),
            make(3L,'eligible',list(port),NULL,'piecewise_terminal_failure_zero_success_membership','complete_eligible_joint_event',prob),
            make(4L,'eligible',list(port),NULL,'terminal_failure_indicator','complete_eligible_terminal_status',prob),
            make(5L,'eligible',list(port),ek[[1L]],'hypothetical_binary_completion_outer_set','fixed_eligible_count',sl_d_set_type(prob)),
            make(6L,'jointly_available',list(lp,port),ek[[1L]],'ordered_paired_membership_difference','jointly_available_count_positive_after_complete_classification',sl_c_type('Real')))
        for(i in seq_along(penalties)){
            j<-i+6L
            penalty<-sl_c7_penalty_literal_local(penalties[[i]])
            evals[[j]]<-make(j,'eligible',list(port),NULL,
                'noncoverage_or_explicit_terminal_penalty','complete_declared_eligible',sl_c_type('NonnegativeReal'))
            evals[[j]]$penalty_bits<-penalty
        }
        names(evals)<-en
        list(id=sid,design=cv,count=N,law=law,typed=typed,regular=lr,restricted=rr,estimate=er,truth=truth,reference=ref,reference_factor=mu,
            regular_relation=sl_d_relation(reg,'covers',lr,truth,ref),restricted_relation=sl_d_relation(reg,'covers',rr,truth,ref),evaluations=evals)
    })
    list(schema='SimLang-W2F1-failure-contracts-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        study=sk,registry=reg,target=tk,regular=lk,restricted=rk,regular_spec=left,restricted_spec=right,
        observed=x$name,public_count=n,policy=policy,evaluations=ek,scenarios=scenarios,replication=list(seed=seed,replicates=B),
        failure_contract=list(terminal_failure='scientific_port_refusal',pending_is_failure=FALSE,missing_reference_is_failure=FALSE,
            available_requires_resolved_membership=TRUE,completion_is_confidence_interval=FALSE,completion_assumption='binary_outer_completion_not_hidden_valid_output',
            paired_orientation='regular_minus_restricted',paired_population='jointly_available'),
        runnable=FALSE,scientific_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w2f1_check <- function(p,source,profile,namespace,revision){
    sl_w1b_need(identical(p,sl_w2f1_contracts(source,profile,namespace,revision)),'FAIL_REPLAY','failure-aware contracts differ from source replay')
    invisible(TRUE)
}

# Shared source-bound Student procedure recognition (ordinary or explicit spread guard).
sl_fixed_student_specs_local <- function(methods,profile,fn,x,n,tt,mn){
    need<-sl_w1b_need
    name_is<-function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    call_is<-function(a,n,arity){a<-sl_b_ungroup(a);identical(a$tag,'call')&&name_is(a$callee,n)&&length(a$arguments)==arity}
    args<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)sl_b_ungroup(q$expression))
    argnames<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)q$name)
    norm<-function(a){
        walk<-function(v){if(!is.list(v))return(if(is.character(v)&&identical(v,'\u00d7'))'*'else v);lapply(v,walk)}
        walk(sl_ast_payload(a))
    }
    lapply(methods,function(m){
        st<-m$body;need(length(st) %in% c(4L,5L)&&all(vapply(st[1:3],function(a)a$tag=='binding'&&is.null(a$type),logical(1)))&&all(vapply(st[-(1:3)],function(a)a$tag=='output',logical(1))),'FAIL_METHOD','three locals and scoped output inventory required')
        nn<-vapply(st,function(a)a$name,character(1));need(!anyDuplicated(c(nn,fn,x$name,tt$name,mn)),'FAIL_LOCAL','distinct local and output names required')
        kinds<-vapply(st[1:2],function(a){
            for(k in c('mean','sd'))if(sl_f_call(a$expression,k,1L)&&name_is(args(a$expression)[[1L]],x$name))return(k)
            need(FALSE,'FAIL_METHOD_INFORMATION','mean and sd of observed sample only')
        },character(1))
        need(setequal(kinds,c('mean','sd')),'FAIL_METHOD','one mean and one sd required')
        ml<-nn[match('mean',kinds)];sl<-nn[match('sd',kinds)];ql<-nn[3L]
        q<-st[[3L]]$expression
        need(sl_f_call(q,'quantile',2L)&&sl_f_call(args(q)[[1L]],'StudentT',1L)&&identical(sl_f_literal(args(q)[[2L]])$exact,sl_b_scalar('0.975')$exact),'FAIL_QUANTILE','registered Student quantile required')
        df<-args(args(q)[[1L]])[[1L]]
        need(identical(df$tag,'binary')&&identical(df$operator,'-')&&name_is(df$left,n)&&identical(sl_f_literal(df$right)$exact,sl_b_scalar('1')$exact),'FAIL_DF','n minus one required')
        o<-st[[length(st)]]
        need(sl_f_call(o$type,'ConfidenceSet',1L)&&name_is(args(o$type)[[1L]],tt$name),'FAIL_ROLE','aligned confidence role required')
        ci<-sl_b_ungroup(o$expression);guard<-NULL;estimate<-NULL
        if(length(st)==4L){
            need(call_is(ci,'require_spread',3L)&&identical(argnames(ci),list(NULL,'spread','minimum')),'FAIL_GUARD','explicit spread adapter required')
            a<-args(ci)
            need(name_is(a[[2L]],sl)&&identical(sl_f_literal(a[[3L]])$exact,sl_b_scalar('2')$exact),'FAIL_THRESHOLD','registered threshold 2 on sample SD required')
            guard<-list(operation='require_spread',spread=sl,minimum=sl_b_scalar('2')$exact,boundary='success_on_equality',refusal='TerminalScientificFailure',reason='sample_spread_below_minimum')
            ci<-a[[1L]]
        }else{
            e<-st[[4L]]
            need(sl_f_call(e$type,'Estimate',1L)&&name_is(args(e$type)[[1L]],tt$name)&&name_is(e$expression,ml),'FAIL_ESTIMATE','aligned mean estimate required')
            estimate<-e$name
        }
        template<-paste0('interval(',ml,'-',ql,'*',sl,'/sqrt(',n,'),',ml,'+',ql,'*',sl,'/sqrt(',n,'))')
        need(identical(norm(ci),norm(sl_parse(charToRaw(enc2utf8(template)),profile,'expression')$tree)),'FAIL_INTERVAL','registered symmetric Student interval required')
        list(name=m$name,mean=ml,spread=sl,quantile=ql,output=o$name,estimate=estimate,guard=guard,
            locals=setNames(lapply(st[1:3],function(a)sl_ast_payload(a$expression)),nn[1:3]),interval=sl_ast_payload(ci),syntax=sl_ast_payload(m))
    })
}
