# C1.2C: source-bound static generator bindings on the common declaration layer.
# The direct stochastic-parent frontier is structural, not a realized law,
# a randomization request, or an authorization grant.
sl_c12c_resolve <- function(source,profile,namespace,revision,name,kind="template") {
    q<-sl_c12a_collect(source,profile,namespace,revision)
    need<-sl_c12a_need
    name<-sl_i3_id(name)
    need(kind %in% c("template","inline"),"GENERATOR_PROFILE","explicit template or inline scope required")
    ds<-sl_parse(source,profile,"module")$tree$declarations
    hits<-Filter(function(d)identical(d$name,name)&&identical(d$tag,
         if(kind=="template")"generate_declaration"else"study_declaration"),ds)
    need(length(hits)==1L,"GENERATOR_PROFILE","one selected source declaration required")
    d<-hits[[1L]];premises<-list();root<-NULL
    if(kind=="template") {
        g<-d;key<-sl_key("generator",sl_i3_path(namespace,"module",name),revision)
        premises<-Filter(function(x)x$tag=="input_slot",g$body)
    } else {
        root_key<-sl_key("study",sl_i3_path(namespace,"module",name),revision)
        roots<-Filter(function(r)identical(r$study,root_key),q$roots)
        need(length(roots)==1L,"GENERATOR_PROFILE","selected study root required")
        root<-roots[[1L]]
        gs<-Filter(function(x)x$tag=="generate",d$body)
        designs<-Filter(function(x)x$tag=="design",d$body)
        need(length(gs)==1L&&length(designs)==1L,"GENERATOR_PROFILE","inline generator and design required; template instantiation separate")
        g<-gs[[1L]];key<-root$B$G[[1L]]
        premises<-Filter(function(x)x$tag=="binding",designs[[1L]]$body)
    }
    rec<-sl_reg_get(q$index$registry,key,"generator")
    need(identical(rec$payload,sl_i3_canonical(sl_ast_payload(g))),"GENERATOR_SOURCE","source and registry mismatch")
    env<-list();inputs<-list();entries<-list();draws<-list();refs<-list();frontier<-list();projection<-NULL
    sorted<-function(x)sort(unique(as.character(x)),method="radix")
    add<-function(n,t,id,parents){
        need(!n %in% names(env),"DUPLICATE_LOCAL","immutable generator binding already exists",key)
        env[[n]]<<-sl_c_binding(t,authorized=TRUE)
        refs[[length(refs)+1L]]<<-sl_e_binding(list(n),id)
        frontier[[n]]<<-parents
    }
    for(x in premises){
        need(!is.null(x$type),"GENERATOR_PROFILE","typed input or design premise required",key)
        t<-sl_b_type(x$type)
        need(sl_c12b_scalar(t),"GENERATOR_PROFILE","scalar input premise required",key)
        id<-sl_i3_path(sl_key_token(key),"premise",x$name)
        add(x$name,t,id,character())
        inputs[[x$name]]<-list(id=id,type=t,syntax=sl_ast_payload(x),status="conditional_unbound_premise")
    }
    # Reuse reference extraction and typing independently. An unresolved
    # reference or unguarded proven domain violation cannot be hidden by aliasing.
    inspect<-function(a,mode="value"){
        rr<-sl_e_refs(a,refs,mode=mode)
        need(!length(rr$issues),"GENERATOR_REFERENCE","unresolved or unsupported generator reference",key)
        st<-sl_c_infer(a,env)
        for(o in st$obligations)need(o$status!="violated"||length(o$guards)>0L,"LOCAL_DOMAIN",o$code,key)
        names_read<-vapply(rr$references,function(r)r$path[[1L]],character(1))
        list(contract=st,references=rr,parents=sorted(unlist(frontier[names_read],use.names=FALSE)))
    }
    for(i in seq_along(g$body)){
        x<-g$body[[i]]
        if(x$tag=="input_slot")next
        need(is.null(projection),"GENERATOR_OBSERVE","observe must be final",key,as.integer(i))
        if(x$tag=="observe"){
            nn<-unlist(x$names,use.names=FALSE)
            need(length(nn)>0L&&!anyDuplicated(nn)&&all(nn %in% names(env)),"GENERATOR_OBSERVE","unique declared observed names required",key)
            projection<-setNames(lapply(nn,function(n)list(type=env[[n]]$type,parents=frontier[[n]],status="declared_projection_only")),nn)
            next
        }
        need(x$tag %in% c("binding","draw"),"GENERATOR_PROFILE","unsupported generator statement",key)
        n<-x$name;id<-sl_i3_path(sl_key_token(key),"local",n)
        if(x$tag=="binding"){
            a<-inspect(x$expression);t<-a$contract$type
            need(t$kind %in% c("scalar","array","distribution"),"GENERATOR_PROFILE","registered scalar, array or descriptor alias required",key)
            ann<-if(is.null(x$type))list(type=t,status="inferred",basis="expression_contract")else {
                need(sl_c12b_scalar(t),"GENERATOR_PROFILE","typed aliases limited to scalar annotations in this increment",key)
                sl_c12b_annotation(x,t)
            }
            add(n,ann$type,id,a$parents)
            entries[[n]]<-list(id=id,owner=key,position=as.integer(i),form="alias",
                syntax=sl_ast_payload(x),type=ann$type,annotation=ann,expression=a,
                parents=a$parents,randomization_requested=FALSE,value=NULL)
        }else{
            law<-inspect(x$law,"stochastic");lt<-law$contract$type
            need(identical(lt$kind,"distribution")&&sl_c12b_scalar(lt$sample),"GENERATOR_PROFILE","registered scalar-carrier law descriptor required",key)
            count<-NULL;dim<-NULL;t<-lt$sample;parents<-law$parents
            if(!is.null(x$count)){
                count<-inspect(x$count,"stochastic")
                need(sl_c_scalar_numeric(count$contract$type),"GENERATOR_COUNT","scalar numeric count contract required",key)
                denv<-lapply(Filter(function(b)sl_c12b_scalar(b$type),env),function(b)
                    sl_b_dim_binding(b$type$domain,authorized=TRUE))
                dim<-sl_b_dimension(x$count,denv,positive=FALSE)
                t<-sl_c_type(lt$sample$domain,list(dim))
                parents<-sorted(c(parents,count$parents))
            }
            if(length(x$parents)){
                asserted<-unlist(x$parents,use.names=FALSE)
                need(!anyDuplicated(asserted)&&identical(sorted(asserted),parents),"GENERATOR_PARENTS","asserted direct stochastic parents differ from derived frontier",key)
            }
            # A draw is a new frontier node; its own upstream parents remain in
            # the draw record. Deterministic aliases do not create a draw node.
            add(n,t,id,n)
            draws[[n]]<-list(id=id,owner=key,position=as.integer(i),law=law,count=count,dimension=dim,
                parents=parents,type=t,status="unrealized_draw_contract")
            entries[[n]]<-list(id=id,owner=key,position=as.integer(i),form="draw",
                syntax=sl_ast_payload(x),type=t,parents=parents,randomization_requested=FALSE,value=NULL)
        }
    }
    need(!is.null(projection),"GENERATOR_OBSERVE","explicit observed projection required",key)
    list(schema="SimLang-C1.2C-static-generator-candidate-v0.1",declaration=q,owner=key,root=root,
         inputs=inputs,entries=entries,draws=draws,observed=projection,
         private_names=setdiff(names(env),names(projection)),pending=q$pending,
         status="conditional_static_candidate",scientific_ir=FALSE,scientific_admission=FALSE,
         authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c12c_check <- function(candidate,source,profile,namespace,revision,name,kind="template") {
    sl_c12a_need(identical(candidate,sl_c12c_resolve(source,profile,namespace,revision,name,kind)),
                 "GENERATOR_REPLAY","candidate differs from source-bound reconstruction")
    invisible(TRUE)
}

# E4A: scoped source-bound scalar stochastic DAG. No host-supplied
# realized law, random state or parent values. The I5A allocation binds
# the declaration BEFORE realization, while each I5C receipt binds its
# exact realized law. Existing sampler and deterministic evaluator reused.
sl_c7_scalar_generator_plan_local <- function(source,profile,namespace,revision,name,scenario,replicate,seed,batch=FALSE){
    sl_c12a_need(is.logical(batch)&&length(batch)==1L&&!is.na(batch),'STOCHASTIC_PROFILE','explicit batch profile required')
    need<-sl_c12a_need
    q<-sl_c12c_resolve(source,profile,namespace,revision,name)
    need(!length(q$inputs)&&length(q$draws)>=2L&&length(q$entries)<=32L,
        'STOCHASTIC_PROFILE','closed scalar generator with 2 or more draws and bounded declarations required')
    replicate<-sl_5a_int(replicate,1L,2147483647L)
    seed<-sl_5a_int(seed,0L,2147483647L)
    scenario<-sl_5a_id(scenario)
    sh<-digest::digest(source,algo='sha256',serialize=FALSE)
    software<-digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE)
    requests<-list();counts<-list();total<-0
    for(n in names(q$entries)){
        e<-q$entries[[n]]
        is_array<-identical(e$type$kind,'array')
        need(sl_c12b_scalar(e$type)||(batch&&is_array&&length(e$type$dimensions)==1L&&
            identical(e$type$dimensions[[1L]]$status,'satisfied')),
            'STOCHASTIC_PROFILE','scalar or resolved one-dimensional generator binding required')
        if(e$form!='draw')next
        d<-q$draws[[n]]
        law<-d$law$contract$type$law
        need((is.null(d$count)||batch)&&law %in% c('Normal','Bernoulli','PointMass'),
            'STOCHASTIC_PROFILE','registered scalar law with supported extent required')
        count<-1L
        if(!is.null(d$count)){
            need(identical(d$dimension$status,'satisfied')&&!length(d$dimension$dependencies),
                'STOCHASTIC_COUNT','fixed exact source extent required in batch profile')
            count<-sl_5a_int(d$dimension$value,0L,4096L)
        }
        counts[[n]]<-count;total<-total+count
        need(total<=4096,'STOCHASTIC_COUNT','combined draw extent exceeds profile')
        sampler<-sl_c2_scalar_sampler(law)
        budget<-switch(law,Normal=2L,Bernoulli=1L,PointMass=1L)
        if(batch)budget<-as.integer(max(1,budget*count))
        label<-if(batch)'C7E4B'else'C7E4A'
        a<-sl_5a_address(namespace,scenario,replicate,'data',sl_i3_path(label,name,revision,n))
        contract<-sl_i3_path(paste0(label,'-declared-draw-r1'),sh,software,sl_key_token(q$owner),d$id,
            sampler$algorithm,sl_w1e4_hash(d))
        requests[[n]]<-sl_5a_request(a,contract,budget)
    }
    out<-list(schema='SimLang-C7-scalar-generator-task-v0.1',source=source,namespace=namespace,revision=revision,
        name=name,scenario=scenario,replicate=replicate,seed=seed,source_sha256=sh,software_sha256=software,
        generator=q,requests=requests,scientific_admission=FALSE,dispatch_authorized=FALSE)
    if(batch){
        out$schema<-'SimLang-C7-batch-generator-task-v0.1'
        out$batch_profile<-TRUE;out$counts<-counts
    }
    out
}
sl_c7_batch_generator_plan_local <- function(source,profile,namespace,revision,name,scenario,replicate,seed)
    sl_c7_scalar_generator_plan_local(source,profile,namespace,revision,name,scenario,replicate,seed,batch=TRUE)
sl_c7_scalar_generator_check_local <- function(task,profile){
    sl_c12a_need(identical(task,sl_c7_scalar_generator_plan_local(task$source,profile,task$namespace,task$revision,
        task$name,task$scenario,task$replicate,task$seed,batch=isTRUE(task$batch_profile))),'STOCHASTIC_TASK','exact source-bound task reconstruction required')
    invisible(TRUE)
}
sl_c7_scalar_generator_register_local <- function(reg,task,profile){
    sl_c7_scalar_generator_check_local(task,profile)
    sl_c12a_need(identical(reg$config$namespace,task$namespace)&&identical(reg$config$seed,task$seed),
        'STOCHASTIC_CONFIG','exact generator master configuration required')
    sl_5a_register(reg,unname(task$requests))$registry
}
# One scalar sample has a scalar generator binding, not a length-one
# vector. Keep stochastic provenance and per-element evidence; Normal
# approximation remains unbounded, never a newly declared native input.
sl_c7_scalar_draw_record_local <- function(sample,t,name){
    need<-sl_c12a_need
    array<-identical(t$kind,'array')
    count<-if(array)sl_c4_shape(t)[[1L]]else 1L
    need(identical(sample$count,count)&&identical(sample$type$domain,t$domain),
        'STOCHASTIC_TYPE','sample and declared carrier/extent must agree')
    prov<-sl_a4_provenance(paste0('generator:',name),'stochastic_generator')
    prov$backend<-sl_5c_backend
    if(sample$status!='Available')return(sl_e4_record(sl_a4_unavailable(t,sample$code,prov,'sample unavailable')))
    need(identical(sample$payload$shape,list(count))&&length(sample$payload$items)==count&&
        identical(sample$payload$order,'row-major'),'STOCHASTIC_TYPE','exact ordered sample extent required')
    items<-lapply(sample$payload$items,function(item){
        if(item$kind=='binary64')list(kind='binary64',bits=item$bits,source=NULL,relation='stochastic_represented')else item
    })
    exact<-sample$evidence %in% c('exact_represented_grid_decision','deterministic_represented_point_mass')
    payload<-if(array)list(kind='array',shape=list(count),order='row-major',items=items)else list(kind='scalar',items=items)
    o<-sl_a4_available(t,payload,prov)
    sl_e4_record(o,exact=rep(exact,count),proof=if(array)'replayed_batch_generator_sample'else'replayed_scalar_generator_sample',backend='R-C7-generator-r1')
}
sl_c7_scalar_generator_execute_local <- function(reg,task,profile){
    need<-sl_c12a_need
    sl_c7_scalar_generator_check_local(task,profile);sl_5a_check(reg)
    need(identical(reg$config$namespace,task$namespace)&&identical(reg$config$seed,task$seed),
        'STOCHASTIC_CONFIG','exact generator master configuration required')
    # Validate all allocations before consuming a single primitive step.
    for(q in task$requests)need(identical(sl_5a_lookup(reg,q$address)$request,q),
        'STOCHASTIC_ALLOCATION','exact declared draw allocation required')
    source<-rawToChar(task$source);Encoding(source)<-'UTF-8'
    ast<-sl_parse(task$source,profile,'module')$tree$declarations
    g<-Filter(function(x)identical(x$tag,'generate_declaration')&&identical(x$name,task$name),ast)[[1L]]
    env<-list();store<-list();records<-list();halt<-FALSE
    for(x in g$body){
        if(x$tag=='observe')next
        n<-x$name;e<-task$generator$entries[[n]]
        if(halt){
            records[[n]]<-list(status='Blocked',parents=e$parents,reason='earlier_generator_value_unavailable',sample=NULL,result=NULL)
            next
        }
        if(x$tag=='binding'){
            r<-sl_e4_core(sl_5d_text(source,x$expression),profile,env,store,paste0('generator:',n))
            records[[n]]<-list(status=r$status,parents=e$parents,sample=NULL,result=r)
        }else{
            text<-sl_5d_text(source,x$law)
            law<-sl_e4_core(text,profile,env,store,'sampling-law')
            if(law$status!='Available'||!sl_d4_exact(law)){
                records[[n]]<-list(status='Unavailable',parents=e$parents,reason='law_not_exact_on_replayed_inputs',
                    law=law,sample=NULL,result=NULL)
                halt<-TRUE;next
            }
            plan<-sl_5c_plan_result_local(NULL,text,law)
            q<-task$requests[[n]]
            cursor<-sl_5b_open(reg,q$address,q$contract)
            count<-if(isTRUE(task$batch_profile))task$counts[[n]]else 1L
            k<-as.integer(count*plan$steps_per_sample)
            need(k<=q$budget,'STOCHASTIC_BUDGET','realized law exceeds reserved primitive-step bound')
            batch<-sl_5b_draw(reg,cursor,k)
            sample<-sl_5c_sample_local(cursor,plan,count,k,batch)
            r<-sl_c7_scalar_draw_record_local(sample,e$type,n)
            records[[n]]<-list(status=r$status,parents=e$parents,allocation=q,realized_law_contract=plan$contract,
                law=law,sample=sample,result=r)
        }
        if(r$status!='Available'){halt<-TRUE;next}
        need(identical(r$outcome$type,e$type),'STOCHASTIC_TYPE','realized scalar binding differs from declared type')
        env[[n]]<-sl_c_binding(e$type,authorized=TRUE);store[[n]]<-r
    }
    observed<-if(halt)list()else store[names(task$generator$observed)]
    list(schema=if(isTRUE(task$batch_profile))'SimLang-C7-batch-generator-receipt-v0.1'else'SimLang-C7-scalar-generator-receipt-v0.1',task=task,records=records,observed=observed,
        status=if(halt)'Withheld'else'ConditionalGeneratorPreview',scientific_admission=FALSE,
        authorization_granted=FALSE,dispatch_authorized=FALSE)
}
sl_c7_scalar_generator_replay_local <- function(reg,receipt,profile){
    z<-sl_c7_scalar_generator_execute_local(reg,receipt$task,profile)
    sl_c12a_need(identical(z,receipt),'STOCHASTIC_REPLAY','exact generator receipt reconstruction required')
    z
}
