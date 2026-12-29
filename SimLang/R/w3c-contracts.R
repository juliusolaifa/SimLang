# W3C1: source-bound static structured support recovery, no sampling.
# Scope: identity covariance, sparse fixed coefficients, Normal noise,
# marginal absolute scores and fixed top-k. Set representation and
# scientific role are distinct; numerical realization is deferred.
sl_w3c1_contracts <- function(source,profile,namespace,revision){
    need<-sl_w1b_need
    need(is.raw(source),'SUPPORT_SOURCE','raw source required')
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    ds<-sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'SUPPORT_MODULE','one study required')
    d<-ds[[1L]];bs<-d$body;tags<-vapply(bs,function(a)a$tag,character(1))
    required<-c('aims','design','generate','targets','inline_method','evaluate','replication')
    need(length(tags)==7L&&setequal(tags,required),'SUPPORT_COMPONENTS','singleton inline components required')
    block<-function(t)bs[[match(t,tags)]]$body
    name_is<-function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    args<-function(a)lapply(sl_b_ungroup(a)$arguments,function(q)sl_b_ungroup(q$expression))
    call_is<-function(a,n,an){a<-sl_b_ungroup(a);identical(a$tag,'call')&&name_is(a$callee,n)&&identical(lapply(a$arguments,function(q)q$name),an)}
    literal_is<-function(a,v)identical(sl_f_literal(a)$exact,sl_b_scalar(v)$exact)
    de<-block('design');fs<-Filter(function(a)a$tag=='binding',de);pub<-Filter(function(a)a$tag=='public',de)
    need(length(fs)==2L&&length(pub)==1L&&length(de)==3L,'SUPPORT_DESIGN','two positive integer factors and public directive required')
    fn<-vapply(fs,function(a)a$name,character(1));need(!anyDuplicated(fn),'SUPPORT_NAMES','distinct factors required')
    factors<-setNames(lapply(fs,function(a){
        t<-sl_b_type(a$type);z<-sl_b_ungroup(a$expression)
        v<-lapply(if(z$tag=='sequence')z$items else list(z),sl_f_literal)
        need(identical(t,sl_c_type('PositiveInteger'))&&length(v)>0L&&all(vapply(v,function(x)sl_b_membership(t,x)$status=='satisfied',logical(1)))&&!anyDuplicated(lapply(v,function(x)x$exact)),'SUPPORT_FACTOR','exact distinct positive integer factors required')
        list(type=t,values=v)
    }),fn)
    g<-block('generate')
    need(identical(vapply(g,function(a)a$tag,character(1)),c('binding','draw','draw','binding','observe')),'SUPPORT_GENERATOR','sparse vector, two draws, response and observation required')
    b<-g[[1L]];x<-g[[2L]];eps<-g[[3L]];y<-g[[4L]]
    n<-x$count$name
    need(identical(x$count$tag,'name')&&length(n)==1L&&n %in% fn&&name_is(eps$count,n)&&!length(x$parents)&&!length(eps$parents),'SUPPORT_COUNTS','aligned unconditioned row and error draws required')
    pn<-setdiff(fn,n);need(length(pn)==1L&&setequal(unlist(pub[[1L]]$names,use.names=FALSE),fn)&&length(pub[[1L]]$names)==2L,'SUPPORT_PUBLIC','public row and column dimensions required')
    need(is.null(b$type)&&call_is(b$expression,'sparse_vector',list(NULL,'indices','values')),'SUPPORT_SPARSE','explicit sparse vector construction required')
    ba<-args(b$expression)
    need(name_is(ba[[1L]],pn)&&identical(ba[[2L]]$tag,'sequence')&&identical(ba[[3L]]$tag,'sequence'),'SUPPORT_SPARSE','dimension and literal sparse operands required')
    iv<-lapply(ba[[2L]]$items,sl_f_literal);vv<-lapply(ba[[3L]]$items,sl_f_literal)
    need(length(iv)>0L&&length(iv)==length(vv)&&length(iv)<=1000L,'SUPPORT_SPARSE','aligned nonempty bounded sparse operands required')
    indices<-vapply(iv,function(v)sl_f_integer(v),integer(1))
    need(!anyDuplicated(indices)&&all(vapply(vv,function(v)sl_b_membership(sl_c_type('Real'),v)$status=='satisfied'&&v$exact$sign!=0L,logical(1))),'SUPPORT_SPARSE','distinct positive indices and exact nonzero real coefficients required')
    need(sl_f_call(x$law,'MVNormal',2L),'SUPPORT_MVN','MVNormal descriptor required')
    xa<-args(x$law)
    need(sl_f_call(xa[[1L]],'zero',1L)&&name_is(args(xa[[1L]])[[1L]],pn)&&sl_f_call(xa[[2L]],'identity',1L)&&name_is(args(xa[[2L]])[[1L]],pn),'SUPPORT_MVN','zero mean and identity covariance of declared dimension required')
    need(sl_f_call(eps$law,'Normal',2L)&&literal_is(args(eps$law)[[1L]],'0')&&literal_is(args(eps$law)[[2L]],'1'),'SUPPORT_NOISE','independent standard Normal errors required')
    norm<-function(a){walk<-function(v){if(!is.list(v))return(v);lapply(v,walk)};walk(sl_ast_payload(a))}
    parse<-function(t)sl_parse(charToRaw(enc2utf8(t)),profile,'expression')$tree
    need(is.null(y$type)&&identical(norm(y$expression),norm(parse(paste0(x$name,' @ ',b$name,' + ',eps$name))))&&identical(g[[5L]]$names,list(x$name,y$name)),'SUPPORT_RESPONSE','matrix product plus noise; only X and response observed')
    tt<-block('targets');need(length(tt)==1L&&identical(tt[[1L]]$tag,'target'),'SUPPORT_TARGET','one target required');tt<-tt[[1L]]
    carrier<-sl_d_set_type(sl_c_type('PositiveInteger'))
    need(identical(sl_b_type(tt$type),carrier)&&sl_f_call(tt$expression,'nonzero_indices',1L)&&name_is(args(tt$expression)[[1L]],b$name),'SUPPORT_TARGET','exact coefficient support with positive integer set carrier required')
    m<-bs[[match('inline_method',tags)]];st<-m$body
    need(length(st)==1L&&identical(st[[1L]]$tag,'output'),'SUPPORT_METHOD','one estimate output required');o<-st[[1L]]
    need(sl_f_call(o$type,'Estimate',1L)&&name_is(args(o$type)[[1L]],tt$name)&&call_is(o$expression,'top_indices',list(NULL,'count')),'SUPPORT_SELECTION','aligned set Estimate and top indices required')
    oa<-args(o$expression);k<-sl_f_integer(sl_f_literal(oa[[2L]]))
    need(identical(norm(oa[[1L]]),norm(parse(paste0('abs(transpose(',x$name,') @ ',y$name,')')))),'SUPPORT_SCORE','absolute marginal scores using observed X and y only')
    es<-block('evaluate');need(length(es)==1L&&identical(es[[1L]]$tag,'evaluation')&&!is.null(es[[1L]]$name),'SUPPORT_EVALUATION','one named evaluation required');e<-es[[1L]]
    need(sl_f_call(e$expression,'support_loss',1L),'SUPPORT_LOSS','support loss required');f<-args(e$expression)[[1L]]
    need(identical(f$tag,'field')&&name_is(f$object,m$name)&&identical(f$name,o$name),'SUPPORT_PORT','exact estimate port required')
    nn<-c(fn,b$name,x$name,eps$name,y$name,tt$name,m$name,o$name,e$name)
    need(!anyDuplicated(nn)&&!any(nn %in% c('context','observed','targets','sparse_vector','nonzero_indices','top_indices','support_loss','zero','identity','abs','transpose','Normal','MVNormal')),'SUPPORT_NAMES','distinct nonreserved interfaces required')
    rp<-block('replication');rn<-vapply(rp,function(a)a$name,character(1))
    need(length(rp)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rp,function(a)a$tag=='binding'&&is.null(a$type),logical(1))),'SUPPORT_REPLICATION','fixed replication required')
    seed<-sl_f_integer(sl_f_literal(rp[[match('seed',rn)]]$expression),2147483647L,FALSE);B<-sl_f_integer(sl_f_literal(rp[[match('replicates',rn)]]$expression))
    key<-function(k,id)sl_key(k,sl_i3_path(namespace,d$name,id),revision)
    sk<-key('study','study');gk<-key('generator','generate');tk<-key('target',tt$name);mk<-key('method',m$name);ek<-key('evaluation',e$name)
    tc<-sl_d_target_contract('estimand',carrier,sl_ast_payload(tt$expression),setNames(list(factors[[pn]]$type),pn),'scenario','original','coordinate_indices')
    spec<-list(sparse=list(dimension=pn,indices=as.list(indices),values=vv,syntax=sl_ast_payload(b$expression)),
        design_law=list(operation='MVNormal',mean='zero',covariance='identity',dimension=pn,syntax=sl_ast_payload(x$law)),
        error_law=list(operation='Normal',mean=0L,variance=1L,syntax=sl_ast_payload(eps$law)),
        response=sl_ast_payload(y$expression),selection=list(operation='top_indices',count=k,score=sl_ast_payload(oa[[1L]]),tie_policy='pending_explicit_qualification',realization='pending'),
        loss=list(operation='support_loss',contribution='symmetric_difference_cardinality',functional='expectation',result_type=sl_c_type('NonnegativeReal')))
    reg<-sl_registry(namespace);put<-function(k,p,edges=list())reg<<-sl_reg_add(reg,sl_record(k,p,edges))
    put(gk,list(observed=list(x$name,y$name),spec=spec));put(tk,tc,list(sl_edge('data',gk)))
    put(mk,list(output=o$name,syntax=sl_ast_payload(m)),list(sl_edge('data',gk),sl_edge('descriptive',tk)))
    put(ek,list(operation='support_loss',syntax=sl_ast_payload(e)),list(sl_edge('data',mk),sl_edge('data',tk)))
    put(sk,list(name=d$name),lapply(list(gk,tk,mk,ek),function(k)sl_edge('descriptive',k)));sl_reg_check(reg)
    sources<-list(sl_d_source(reg,sk,x$name,'observed'),sl_d_source(reg,sk,y$name,'observed'),sl_d_source(reg,sk,b$name,'generator_private',TRUE),sl_d_source(reg,sk,eps$name,'generator_private'),sl_d_source(reg,sk,n,'public'),sl_d_source(reg,sk,pn,'public'))
    tokens<-lapply(sources,sl_d_source_token)
    policy<-sl_d_policy(reg,sk,sources,list(sl_d_consumer(reg,sk,mk,'method'),sl_d_consumer(reg,sk,ek,'evaluation')))
    for(j in 1:2){policy<-sl_d_grant(policy,tokens[[j]],mk,'observed','source_observe_directive');policy<-sl_d_grant(policy,tokens[[j]],ek,'observed','declared_estimate_operand')}
    policy<-sl_d_grant(policy,tokens[[3L]],ek,'reference','declared_support_reference')
    combos<-list(list())
    for(f0 in names(factors)){
        need(length(combos)*length(factors[[f0]]$values)<=24L,'SUPPORT_SCENARIOS','bounded scenario roster')
        nexts<-list();for(cv in combos)for(v in factors[[f0]]$values){cc<-cv;cc[[f0]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts
    }
    need(length(combos)*as.double(B)<=8000,'SUPPORT_BUDGET','bounded prospective units')
    scenarios<-lapply(combos,function(cv){
        parts<-list('scenario');for(f0 in sort(names(cv),method='radix')){z<-cv[[f0]]$exact;parts<-c(parts,list(f0,factors[[f0]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        sid<-do.call(sl_i3_path,parts);N<-sl_f_integer(cv[[n]]);P<-sl_f_integer(cv[[pn]])
        need(all(indices<=P)&&k<=P&&as.double(N)*P<=50000,'SUPPORT_EXTENT','indices and top count within bounded dimension')
        id<-sl_d_instance(reg,tk,cv[pn],sl_d_scope(sk,sid))
        role<-sl_d_role(reg,'Estimate',id,carrier,list(port=sl_d_port(reg,mk,o$name),scale='original',coordinates='coordinate_indices'))
        truth<-sl_d_role(reg,'Truth',id,carrier);ref<-sl_d_reference(reg,id,'Exact','source_sparse_support','source_design')
        relation<-sl_d_relation(reg,'support_loss',role,truth,ref)
        exact_support<-sort(indices)
        list(id=sid,design=cv,n=N,p=P,design_type=sl_c_type('Real',list(sl_c_dim(N),sl_c_dim(P))),
            coefficient_type=sl_c_type('Real',list(sl_c_dim(P))),response_type=sl_c_type('Real',list(sl_c_dim(N))),score_type=sl_c_type('Real',list(sl_c_dim(P))),
            role=role,truth=truth,reference=ref,reference_indices=as.list(exact_support),relation=relation,
            evaluation=list(key=ek,operation='support_loss',target=id,port=role$qualifiers$port,declared=B,population='eligible',denominator_policy='complete_declared_eligible_cohort',status='ContractCandidate',value=NULL))
    })
    list(schema='SimLang-W3C1-support-contracts-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),registry=reg,study=sk,target=tk,method=mk,evaluation=ek,
        spec=spec,observed=list(x$name,y$name),private=list(b$name,eps$name),output=o$name,policy=policy,observed_tokens=tokens[1:2],truth_token=tokens[[3L]],error_token=tokens[[4L]],
        scenarios=scenarios,replication=list(seed=seed,replicates=B),runnable=FALSE,scientific_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w3c1_check <- function(candidate,source,profile,namespace,revision){
    sl_w1b_need(identical(candidate,sl_w3c1_contracts(source,profile,namespace,revision)),'SUPPORT_REPLAY','support contracts differ from source reconstruction')
    invisible(TRUE)
}
