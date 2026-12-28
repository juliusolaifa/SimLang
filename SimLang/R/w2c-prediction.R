# W2C1: bounded RP05 static source contracts, not execution or admission.
sl_w2c1_contracts <- function(source,profile,namespace,revision) {
    need <- sl_w1b_need
    ds <- sl_parse(source,profile,'module')$tree$declarations
    need(length(ds)==1L&&identical(ds[[1L]]$tag,'study_declaration'),'PRED_MODULE','one study required')
    d <- ds[[1L]]; bs <- d$body; tags <- vapply(bs,function(x)x$tag,character(1))
    required <- c('aims','design','generate','targets','inline_method','evaluate','replication')
    need(length(tags)==length(required)&&setequal(tags,required),'PRED_COMPONENT','singleton components required')
    block <- function(t)bs[[match(t,tags)]]$body
    design <- block('design'); fs <- Filter(function(x)x$tag=='binding',design)
    pub <- Filter(function(x)x$tag=='public',design)
    need(length(fs)==3L&&length(pub)==1L&&length(design)==4L,'PRED_DESIGN','three factors and one public declaration required')
    names0 <- vapply(fs,function(x)x$name,character(1))
    need(!anyDuplicated(names0)&&!any(names0 %in% c('context','observed','targets')),'PRED_NAMES','distinct factors required')
    factors <- setNames(lapply(fs,function(x){
        t <- sl_b_type(x$type); a <- sl_b_ungroup(x$expression)
        v <- lapply(if(a$tag=='sequence')a$items else list(a),sl_f_literal)
        need(length(v)>0L&&all(vapply(v,function(z)sl_b_membership(t,z)$status=='satisfied',logical(1)))&&!anyDuplicated(lapply(v,function(z)z$exact)),'PRED_FACTOR','exact distinct typed values required')
        list(type=t,values=v)
    }),names0)
    g <- block('generate')
    need(length(g)==3L&&identical(vapply(g,function(x)x$tag,character(1)),c('draw','draw','observe')),'PRED_GENERATOR','two draws and observation required')
    x <- g[[1L]]; y <- g[[2L]]; n <- x$count$name
    need(identical(x$count$tag,'name')&&n %in% names0&&identical(factors[[n]]$type$domain,'PositiveInteger')&&identical(pub[[1L]]$names,list(n)),'PRED_COUNT','only sample count public')
    need(!length(x$parents)&&!length(y$parents)&&is.null(y$count)&&identical(g[[3L]]$names,list(x$name))&&!anyDuplicated(c(names0,x$name,y$name)),'PRED_OBSERVATION','one observed and one private scalar draw required')
    need(sl_f_call(x$law,'Normal',2L)&&sl_f_call(y$law,'Normal',2L)&&identical(sl_ast_payload(x$law),sl_ast_payload(y$law)),'PRED_LAW','matching unconditional Normal laws required')
    aa <- lapply(sl_b_ungroup(x$law)$arguments,function(a)sl_b_ungroup(a$expression))
    mu <- aa[[1L]]$name; sd <- aa[[2L]]$base$name
    need(identical(aa[[1L]]$tag,'name')&&identical(aa[[2L]]$tag,'superscript_power')&&identical(aa[[2L]]$exponent,'2')&&length(mu)==1L&&length(sd)==1L&&setequal(c(n,mu,sd),names0)&&identical(factors[[mu]]$type$domain,'Real')&&identical(factors[[sd]]$type$domain,'PositiveReal'),'PRED_LAW_PARAMETERS','private mean and squared positive scale required')
    t <- block('targets');need(length(t)==1L&&identical(t[[1L]]$tag,'target'),'PRED_TARGET','one target required')
    t <- t[[1L]];tx <- sl_b_ungroup(t$expression)
    need(identical(tx$tag,'name')&&identical(tx$name,y$name)&&identical(sl_b_type(t$type),sl_c_type('Real'))&&!t$name %in% c(names0,x$name,y$name),'PRED_TARGET','private future response required')
    m <- bs[[match('inline_method',tags)]];o <- m$body
    need(length(o)==1L&&identical(o[[1L]]$tag,'output'),'PRED_METHOD','one output required');o <- o[[1L]]
    need(sl_f_call(o$type,'Prediction',1L)&&identical(sl_b_ungroup(o$type)$arguments[[1L]]$expression$name,t$name),'PRED_ROLE','Prediction of the declared target required')
    need(sl_f_call(o$expression,'mean',1L)&&identical(sl_b_ungroup(sl_b_ungroup(o$expression)$arguments[[1L]]$expression)$name,x$name),'PRED_INFORMATION','only mean of observed sample admitted')
    e <- block('evaluate');need(length(e)==1L&&identical(e[[1L]]$tag,'evaluation')&&!is.null(e[[1L]]$name),'PRED_EVALUATION','one named evaluation required');e <- e[[1L]]
    need(sl_f_call(e$expression,'prediction_mse',1L),'PRED_METRIC','prediction MSE required')
    a <- sl_b_ungroup(sl_b_ungroup(e$expression)$arguments[[1L]]$expression)
    need(identical(a$tag,'field')&&identical(a$object$tag,'name')&&identical(a$object$name,m$name)&&identical(a$name,o$name),'PRED_PORT','exact predictor output required')
    need(!anyDuplicated(c(names0,x$name,y$name,t$name,m$name,o$name,e$name)),'PRED_NAMES','distinct interface names required')
    rp <- block('replication');rn <- vapply(rp,function(z)z$name,character(1))
    need(length(rp)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rp,function(z)z$tag=='binding'&&is.null(z$type),logical(1))),'PRED_REPLICATION','fixed replication required')
    seed <- sl_f_integer(sl_f_literal(rp[[match('seed',rn)]]$expression),2147483647L,FALSE)
    B <- sl_f_integer(sl_f_literal(rp[[match('replicates',rn)]]$expression))
    key <- function(kind,id)sl_key(kind,sl_i3_path(namespace,d$name,id),revision)
    sk <- key('study','study');gk <- key('generator','generate');tk <- key('target',t$name);mk <- key('method',m$name);ek <- key('evaluation',e$name)
    tc <- sl_d_target_contract('predictive',sl_c_type('Real'),sl_ast_payload(t$expression),lapply(factors,function(f)f$type),'unit','original','scalar','next_response')
    reg <- sl_registry(namespace)
    put <- function(k,p,edges=list())reg <<- sl_reg_add(reg,sl_record(k,p,edges))
    put(gk,list(observed=x$name,private=y$name,law=sl_ast_payload(x$law)))
    put(tk,tc,list(sl_edge('data',gk)))
    put(mk,list(output=o$name,observed=x$name),list(sl_edge('data',gk),sl_edge('descriptive',tk)))
    put(ek,list(operation='prediction_mse'),list(sl_edge('data',mk),sl_edge('data',tk)))
    put(sk,list(name=d$name),lapply(list(gk,tk,mk,ek),function(k)sl_edge('descriptive',k)))
    sl_reg_check(reg)
    combos <- list(list())
    for(k in names(factors)){
        need(length(combos)*length(factors[[k]]$values)<=24L,'PRED_SCENARIOS','bounded scenarios required')
        nexts <- list();for(cv in combos)for(v in factors[[k]]$values){cc<-cv;cc[[k]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts
    }
    need(length(combos)*as.double(B)<=12000,'PRED_BUDGET','bounded prospective units required')
    scenarios <- lapply(combos,function(cv){
        parts <- list('scenario');for(k in sort(names(cv),method='radix')){z<-cv[[k]]$exact;parts<-c(parts,list(k,factors[[k]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))}
        sid <- do.call(sl_i3_path,parts)
        ge <- lapply(names(factors),function(k)sl_c_binding(factors[[k]]$type,cv[[k]],TRUE));names(ge)<-names(factors)
        law <- sl_c_infer(x$law,ge,sl_c_catalog())
        need(all(vapply(law$obligations,function(q)q$status!='violated',logical(1))),'PRED_DOMAIN','law domain violation')
        N <- sl_f_integer(cv[[n]])
        extent <- sl_b_dimension(x$count,setNames(list(sl_b_dim_binding(factors[[n]]$type$domain,cv[[n]],TRUE)),n),positive=TRUE)
        need(extent$status=='satisfied'&&extent$value==N,'PRED_EXTENT','resolved count required')
        env <- ge[n];env[[x$name]]<-sl_c_binding(sl_c_type('Real',list(extent)),authorized=TRUE)
        pred <- sl_c_infer(o$expression,env,sl_c_catalog())
        need(identical(pred$type,sl_c_type('Real')),'PRED_TYPE','scalar Real predictor required')
        list(id=sid,design=cv,count=N,law=law,predictor=pred)
    })
    list(schema='SimLang-W2C1-prediction-contracts-v0.1',source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        registry=reg,study=sk,target=tk,method=mk,evaluation=ek,output=o$name,observed=x$name,future=y$name,
        namespace=namespace,replication=list(seed=seed,replicates=B),scenarios=scenarios,
        runnable=FALSE,dispatch_authorized=FALSE,scientific_admission=FALSE)
}
sl_w2c1_unit <- function(p,scenario,replicate){
    need <- sl_w1b_need
    need(is.integer(replicate)&&length(replicate)==1L&&!is.na(replicate)&&replicate>=1L&&replicate<=p$replication$replicates,'PRED_UNIT','declared replicate required')
    ids <- vapply(p$scenarios,function(s)s$id,character(1));i <- match(scenario,ids)
    need(length(i)==1L&&!is.na(i),'PRED_SCENARIO','declared scenario required')
    s <- p$scenarios[[i]];u <- sl_i3_path('unit',as.character(replicate))
    id <- sl_d_instance(p$registry,p$target,s$design,sl_d_scope(p$study,scenario,u))
    role <- sl_d_role(p$registry,'Prediction',id,sl_c_type('Real'),list(port=sl_d_port(p$registry,p$method,p$output),horizon='next_response',scale='original',coordinates='scalar'))
    truth <- sl_d_role(p$registry,'Truth',id,sl_c_type('Real'))
    sl_d_role_check(p$registry,role);sl_d_role_check(p$registry,truth)
    addr <- function(name)sl_5a_address(p$namespace,scenario,replicate,'data',sl_i3_path(sl_key_token(p$study),name))
    a <- addr(p$observed);b <- addr(p$future)
    need(!identical(sl_5a_token(a),sl_5a_token(b)),'PRED_STREAM','separate logical addresses required')
    list(identity=id,prediction=role,truth=truth,observed_address=a,future_address=b,
         reference=sl_d_reference(p$registry,id,'Exact','future_realization_pending','generator_only'),
         method_inputs=list(p$observed),status='StaticUnitCandidate',runnable=FALSE)
}
sl_w2c1_check <- function(p,source,profile,namespace,revision){
    sl_w1b_need(identical(p,sl_w2c1_contracts(source,profile,namespace,revision)),'PRED_REPLAY','source contract replay differs')
    invisible(TRUE)
}
