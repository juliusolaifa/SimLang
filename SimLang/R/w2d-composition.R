# W2D1: scoped source-bound static composition. No execution or calibration.
# Ordinary mathematical operation ports are distinct from scientific roles.
sl_w2d1_contracts <- function(source,profile,namespace,revision){
    need <- sl_w1b_need
    ds <- sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'COMP_MODULE','one study required')
    d <- ds[[1L]];bs <- d$body;tags <- vapply(bs,function(x)x$tag,character(1))
    required <- c('aims','design','generate','targets','operation','inline_method','evaluate','replication')
    need(length(tags)==length(required)&&setequal(tags,required),'COMP_COMPONENT','singleton components required')
    block <- function(t)bs[[match(t,tags)]]$body
    de <- block('design');fs <- Filter(function(x)x$tag=='binding',de);pub <- Filter(function(x)x$tag=='public',de)
    need(length(fs)==3L&&length(pub)==1L&&length(de)==4L,'COMP_DESIGN','three factors and one public directive required')
    fn <- vapply(fs,function(x)x$name,character(1))
    need(!anyDuplicated(fn),'COMP_NAMES','distinct factor names required')
    factors <- setNames(lapply(fs,function(x){
        t <- sl_b_type(x$type);a <- sl_b_ungroup(x$expression)
        v <- lapply(if(a$tag=='sequence')a$items else list(a),sl_f_literal)
        need(length(v)>0L&&all(vapply(v,function(z)sl_b_membership(t,z)$status=='satisfied',logical(1)))&&!anyDuplicated(lapply(v,function(z)z$exact)),'COMP_FACTOR','exact distinct typed factors required')
        list(type=t,values=v)
    }),fn)
    g <- block('generate')
    need(length(g)==2L&&identical(vapply(g,function(x)x$tag,character(1)),c('draw','observe')),'COMP_GENERATOR','one observed draw required')
    x <- g[[1L]];n <- x$count$name
    need(identical(x$count$tag,'name')&&n %in% fn&&identical(factors[[n]]$type$domain,'PositiveInteger')&&identical(pub[[1L]]$names,list(n))&&identical(g[[2L]]$names,list(x$name))&&!length(x$parents)&&!x$name %in% fn,'COMP_OBSERVATION','one observed vector and public count required')
    need(sl_f_call(x$law,'Normal',2L),'COMP_LAW','Normal law required')
    aa <- lapply(sl_b_ungroup(x$law)$arguments,function(a)sl_b_ungroup(a$expression))
    mu <- aa[[1L]]$name;sd <- aa[[2L]]$base$name
    need(identical(aa[[1L]]$tag,'name')&&identical(aa[[2L]]$tag,'superscript_power')&&identical(aa[[2L]]$exponent,'2')&&length(mu)==1L&&length(sd)==1L&&setequal(c(n,mu,sd),fn)&&identical(factors[[mu]]$type$domain,'Real')&&identical(factors[[sd]]$type$domain,'PositiveReal'),'COMP_LAW','private mean and squared positive scale required')
    tt <- block('targets');need(length(tt)==1L&&identical(tt[[1L]]$tag,'target'),'COMP_TARGET','one target required');tt <- tt[[1L]]
    need(identical(sl_b_type(tt$type),sl_c_type('Real'))&&identical(sl_b_ungroup(tt$expression)$tag,'name')&&identical(sl_b_ungroup(tt$expression)$name,mu),'COMP_TARGET','private mean target required')
    op <- bs[[match('operation',tags)]];m <- bs[[match('inline_method',tags)]]
    need(!anyDuplicated(c(fn,x$name,tt$name,op$name,m$name)),'COMP_NAMES','distinct interface names required')
    oo <- op$body;need(length(oo)==2L&&all(vapply(oo,function(a)a$tag=='output',logical(1))),'COMP_OPERATION','two ordinary output declarations required')
    on <- vapply(oo,function(a)a$name,character(1));need(!anyDuplicated(on),'COMP_PORT','unique operation ports required')
    kind <- vapply(oo,function(a){
        z <- sl_b_ungroup(a$expression)
        for(k in c('mean','sd'))if(sl_f_call(z,k,1L)&&identical(sl_b_ungroup(z$arguments[[1L]]$expression)$tag,'name')&&identical(sl_b_ungroup(z$arguments[[1L]]$expression)$name,x$name))return(k)
        need(FALSE,'COMP_OPERATION_INFORMATION','only observed mean and sample sd supported')
    },character(1))
    need(setequal(kind,c('mean','sd')),'COMP_OPERATION','one mean and one sd required')
    types <- setNames(lapply(oo,function(a)sl_b_type(a$type)),on)
    for(i in seq_along(oo))need(identical(types[[i]],sl_c_type(if(kind[[i]]=='mean')'Real'else'NonnegativeReal')),'COMP_PORT_TYPE','declared ordinary port carrier mismatch')
    st <- m$body
    need(length(st)==4L&&identical(vapply(st,function(a)a$tag,character(1)),c('binding','binding','binding','output')),'COMP_METHOD','three sequential locals and one output required')
    locals <- vapply(st[1:3],function(a)a$name,character(1))
    need(!anyDuplicated(c(locals,fn,x$name,tt$name,op$name,m$name,st[[4L]]$name))&&all(vapply(st[1:3],function(a)is.null(a$type),logical(1))),'COMP_METHOD','distinct untyped sequential locals required')
    for(i in 1:2){
        a <- sl_b_ungroup(st[[i]]$expression)
        need(identical(a$tag,'field')&&identical(a$object$tag,'name')&&identical(a$object$name,op$name)&&a$name %in% on&&identical(kind[[match(a$name,on)]],c('mean','sd')[[i]]),'COMP_METHOD_PORT','aligned mean then sd port required')
    }
    q <- sl_b_ungroup(st[[3L]]$expression)
    need(sl_f_call(q,'quantile',2L)&&sl_f_call(q$arguments[[1L]]$expression,'StudentT',1L)&&identical(sl_f_literal(q$arguments[[2L]]$expression)$exact,sl_b_scalar('0.975')$exact),'COMP_QUANTILE','registered Student t quantile required')
    df <- sl_b_ungroup(sl_b_ungroup(q$arguments[[1L]]$expression)$arguments[[1L]]$expression)
    need(identical(df$tag,'binary')&&identical(df$operator,'-')&&identical(sl_b_ungroup(df$left)$name,n)&&identical(sl_f_literal(df$right)$exact,sl_b_scalar('1')$exact),'COMP_DF','n minus one required')
    o <- st[[4L]]
    need(sl_f_call(o$type,'ConfidenceSet',1L)&&identical(sl_b_ungroup(o$type)$arguments[[1L]]$expression$name,tt$name)&&sl_f_call(o$expression,'interval',2L),'COMP_ROLE','aligned interval confidence role required')
    # Restrict the initial procedure to the exact registered Student interval
    # expression, modulo the source-bound local and count names.
    template <- paste0('interval(',locals[1],'-',locals[3],'*',locals[2],'/sqrt(',n,'),',locals[1],'+',locals[3],'*',locals[2],'/sqrt(',n,'))')
    # Compare canonical mathematical syntax after normalizing multiplication glyph.
    norm <- function(a){
        z <- sl_ast_payload(a)
        walk <- function(v){if(!is.list(v))return(if(is.character(v)&&identical(v,'\u00d7'))'*'else v);lapply(v,walk)}
        walk(z)
    }
    need(identical(norm(o$expression),norm(sl_parse(charToRaw(enc2utf8(template)),profile,'expression')$tree)),'COMP_INTERVAL','registered symmetric Student interval required')
    ev <- block('evaluate');need(length(ev)==1L&&identical(ev[[1L]]$tag,'evaluation')&&!is.null(ev[[1L]]$name),'COMP_EVALUATION','one named evaluation required');ev <- ev[[1L]]
    need(sl_f_call(ev$expression,'coverage',1L),'COMP_EVALUATION','coverage required')
    a <- sl_b_ungroup(sl_b_ungroup(ev$expression)$arguments[[1L]]$expression)
    need(identical(a$tag,'field')&&identical(a$object$name,m$name)&&identical(a$name,o$name),'COMP_EVALUATION_PORT','aligned confidence output required')
    rp <- block('replication');rn <- vapply(rp,function(z)z$name,character(1))
    need(length(rp)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rp,function(z)z$tag=='binding'&&is.null(z$type),logical(1))),'COMP_REPLICATION','fixed replication required')
    seed <- sl_f_integer(sl_f_literal(rp[[match('seed',rn)]]$expression),2147483647L,FALSE)
    B <- sl_f_integer(sl_f_literal(rp[[match('replicates',rn)]]$expression))
    key <- function(k,id)sl_key(k,sl_i3_path(namespace,d$name,id),revision)
    sk <- key('study','study');gk <- key('generator','generate');tk <- key('target',tt$name);ok <- key('operation',op$name);mk <- key('method',m$name);ek <- key('evaluation',ev$name)
    tc <- sl_d_target_contract('estimand',sl_c_type('Real'),sl_ast_payload(tt$expression),setNames(list(factors[[mu]]$type),mu),'scenario','original','scalar')
    reg <- sl_registry(namespace);put <- function(k,p,edges=list())reg <<- sl_reg_add(reg,sl_record(k,p,edges))
    put(gk,list(observed=x$name));put(tk,tc,list(sl_edge('data',gk)))
    put(ok,list(syntax=sl_ast_payload(op),ports=types),list(sl_edge('data',gk)))
    put(mk,list(syntax=sl_ast_payload(m)),list(sl_edge('data',ok),sl_edge('descriptive',tk)))
    put(ek,list(operation='coverage'),list(sl_edge('data',mk),sl_edge('data',tk)))
    put(sk,list(name=d$name),lapply(list(gk,tk,ok,mk,ek),function(k)sl_edge('descriptive',k)))
    sl_reg_check(reg)
    sources <- list(sl_d_source(reg,sk,x$name,'observed'),sl_d_source(reg,sk,n,'public'),sl_d_source(reg,sk,mu,'generator_private',TRUE),sl_d_source(reg,sk,sd,'generator_private'))
    policy <- sl_d_policy(reg,sk,sources,list(sl_d_consumer(reg,sk,ok,'method'),sl_d_consumer(reg,sk,mk,'method')))
    obs <- sl_d_source_token(sources[[1L]]);public <- sl_d_source_token(sources[[2L]])
    for(k in list(ok,mk))policy <- sl_d_grant(policy,obs,k,'observed','source_observe_directive')
    policy <- sl_d_grant(policy,public,mk,'public','source_public_directive')
    # Resolve exact qualified references and retain transitive provenance.
    xn <- sl_i3_path('observed',x$name);nn <- sl_i3_path('public',n)
    nodes <- list(sl_e_node(xn,'post_realization','replicate','stochastic',list(obs)),sl_e_node(nn,'scenario','scenario','pure',list(public)))
    edges <- list();bindings <- list(sl_e_binding(list(x$name),xn))
    catalog <- sl_w1c_catalog();ports <- list()
    for(i in seq_along(oo)){
        a <- oo[[i]];id <- sl_i3_path('operation',op$name,a$name)
        refs <- sl_e_refs(a$expression,bindings,catalog=catalog)
        need(!length(refs$issues),'COMP_REFERENCE','operation reference unresolved')
        nodes <- c(nodes,list(sl_e_node(id,'post_realization','replicate','pure',consumer=ok)))
        edges <- c(edges,sl_e_ref_edges(id,refs))
        ports[[a$name]] <- list(port=sl_d_port(reg,ok,a$name),type=types[[i]],node=id,references=refs)
    }
    mb <- c(list(sl_e_binding(list(n),nn)),lapply(names(ports),function(k)sl_e_binding(list(op$name,k),ports[[k]]$node)))
    local_records <- list()
    for(a in st){
        id <- sl_i3_path('method',m$name,a$name);refs <- sl_e_refs(a$expression,mb,catalog=catalog)
        need(!length(refs$issues),'COMP_REFERENCE','method reference unresolved')
        nodes <- c(nodes,list(sl_e_node(id,'post_realization','replicate','pure',consumer=mk)))
        edges <- c(edges,sl_e_ref_edges(id,refs))
        local_records[[a$name]] <- list(node=id,references=refs)
        if(a$tag=='binding')mb <- c(mb,list(sl_e_binding(list(a$name),id)))
    }
    graph <- sl_e_graph(sl_key_token(sk),nodes,edges);analysis <- sl_e_analyze(graph)
    access <- list()
    for(id in c(vapply(ports,function(a)a$node,character(1)),vapply(local_records,function(a)a$node,character(1)))){
        ac <- sl_e_check_access(analysis,policy,id)
        need(identical(ac$status,'authorized')&&!ac$oracle,'COMP_AUTHORIZATION','all originating information must be authorized')
        access[[id]] <- ac
    }
    combos <- list(list())
    for(k in names(factors)){
        need(length(combos)*length(factors[[k]]$values)<=24L,'COMP_SCENARIOS','bounded scenario roster')
        nexts <- list();for(cv in combos)for(v in factors[[k]]$values){cc<-cv;cc[[k]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts
    }
    need(length(combos)*as.double(B)<=12000,'COMP_BUDGET','bounded prospective units')
    scenarios <- lapply(combos,function(cv){
        parts <- list('scenario');for(k in sort(names(cv),method='radix')){z<-cv[[k]]$exact;parts<-c(parts,list(k,factors[[k]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        sid <- do.call(sl_i3_path,parts);N <- sl_f_integer(cv[[n]])
        need(N>=2L,'COMP_COUNT','sample sd requires at least two observations')
        ge <- lapply(names(factors),function(k)sl_c_binding(factors[[k]]$type,cv[[k]],TRUE));names(ge)<-names(factors)
        law <- sl_w1c_infer(x$law,ge)
        need(all(vapply(law$obligations,function(a)a$status!='violated',logical(1))),'COMP_DOMAIN','law domain violation')
        env <- setNames(list(sl_c_binding(sl_c_type('Real',list(sl_c_dim(N))),authorized=TRUE)),x$name)
        typed <- lapply(oo,function(a)sl_w1c_infer(a$expression,env));names(typed)<-on
        for(k in on)need(identical(typed[[k]]$type,types[[k]])&&all(vapply(typed[[k]]$obligations,function(a)a$status!='violated',logical(1))),'COMP_TYPE','operation output type/domain mismatch')
        me <- ge[n];mt <- list()
        for(i in 1:2){
            a <- sl_b_ungroup(st[[i]]$expression);t <- types[[a$name]]
            mt[[locals[[i]]]] <- list(type=t,port=ports[[a$name]]$port)
            me[[locals[[i]]]] <- sl_c_binding(t,authorized=TRUE)
        }
        c0 <- sl_w1c_infer(st[[3L]]$expression,me);me[[locals[[3L]]]] <- sl_c_binding(c0$type,authorized=TRUE)
        ci <- sl_w1c_infer(o$expression,me)
        need(identical(ci$type,sl_d_set_type(sl_c_type('Real')))&&all(vapply(c(c0$obligations,ci$obligations),function(a)a$status!='violated',logical(1))),'COMP_INTERVAL_TYPE','valid mathematical set contract required')
        id <- sl_d_instance(reg,tk,cv[mu],sl_d_scope(sk,sid))
        # The nominal level is a source-derived procedure premise, not calibration.
        role <- sl_d_role(reg,'ConfidenceSet',id,ci$type,list(port=sl_d_port(reg,mk,o$name),procedure=mk,level='0.95',representation='closed_interval',scale='original',coordinates='scalar'))
        list(id=sid,design=cv,count=N,law=law,operation_types=typed,local_ports=mt,quantile=c0,interval=ci,role=role)
    })
    list(schema='SimLang-W2D1-composition-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),study=sk,registry=reg,operation=ok,method=mk,evaluation=ek,target=tk,ports=ports,method_nodes=local_records,policy=policy,analysis=analysis,access=access,scenarios=scenarios,replication=list(seed=seed,replicates=B),runnable=FALSE,dispatch_authorized=FALSE,scientific_admission=FALSE)
}
sl_w2d1_check <- function(p,source,profile,namespace,revision){
    sl_w1b_need(identical(p,sl_w2d1_contracts(source,profile,namespace,revision)),'COMP_REPLAY','composition differs from source replay')
    invisible(TRUE)
}
