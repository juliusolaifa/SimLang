# Scoped deterministic integration. Replay is consistency, not authentication.
# No arbitrary callbacks, implicit casts, role erasure, stochastic dispatch,
# or scientific admission. Public state contains inputs and ordered source steps.
sl_e4_req <- sl_a4_require
sl_e4_fail <- sl_a4_fail
sl_e4_profile <- function()sl_installed_profile()
sl_e4_type <- function(t){
  sl_e4_req(is.list(t)&&identical(t,sl_i3_canonical(t)),'TYPE','canonical mathematical type required')
  if(identical(t$kind,'distribution')){
    sl_i3_fields(t,c('kind','carrier','domain','law','revision','sample','parameters','support','dependence'))
    sl_e4_req(identical(t$carrier,'descriptor')&&identical(t$domain,'Distribution')&&t$law %in% sl_d4_laws,'UNSUPPORTED_CARRIER','registered law descriptor required')
    sl_c4_type(t$sample)
  }else if(identical(t$kind,'sequence')){
    sl_i3_fields(t,c('kind','carrier','domain','element','count'))
    sl_e4_req(identical(t$carrier,'sequence')&&identical(t$domain,'Sequence')&&identical(t$element,sl_c_type('PositiveInteger'))&&is.integer(t$count)&&length(t$count)==1L&&!is.na(t$count)&&t$count>=0L&&t$count<=10000L,'UNSUPPORTED_CARRIER','resolved finite index sequence required')
  }else sl_c4_type(t)
  invisible(TRUE)
}
sl_e4_name <- function(name,profile){
  name<-sl_i3_id(name);x<-sl_parse(charToRaw(enc2utf8(name)),profile,'expression')$tree
  sl_e4_req(identical(x$tag,'name')&&identical(x$name,name),'BINDING_NAME','canonical source identifier required');name
}
sl_e4_record <- function(o,static=NULL,exact=list(),trace=list(),operands=list(),proof=NULL,backend='R-integrated-r1'){
  sl_i3_canonical(list(schema='SimLang-I4E-evaluation-v0.1',status=o$status,outcome=o,static=static,element_exactness=if(o$status=='Available')as.list(exact)else list(),trace=trace,operands=operands,proof=proof,backend=backend,scientific_admission='not_established',dispatch_authorized=FALSE))
}
sl_e4_input <- function(o,t){
  sl_c4_type(t) # External entries may not be law descriptors, roles or previews.
  sl_e4_req(is.list(o)&&identical(o$type,t),'TYPE_MISMATCH','exact external input type required')
  if(identical(o$status,'Available')){
    q<-sl_c4_check(o,t);if(q$status!='Available')sl_e4_fail(q$code,q$context$message)
    e<-vapply(q$payload$items,function(a)a$relation %in% c('exact','native_only'),logical(1),USE.NAMES=FALSE)
    return(sl_e4_record(q,exact=e,backend='R-external-replay-r1'))
  }
  sl_e4_req(identical(o$status,'Unavailable')&&length(o$reasons)==1L&&identical(o,sl_a4_absent(t,o$provenance$id,o$reasons[[1L]]$code)),'STORE_INTEGRITY','only replayable external values or explicit typed absence admitted')
  sl_e4_record(o,backend='R-external-replay-r1')
}
# Internal records can come only from replayed source assignments or checked inputs.
sl_e4_lookup <- function(name,t,store){
  sl_e4_req(name %in% names(store),'STORE_MISSING',paste('no recorded result for',name));r<-store[[name]]
  sl_e4_req(identical(r$schema,'SimLang-I4E-evaluation-v0.1')&&identical(r$outcome$type,t)&&r$status %in% c('Available','Unavailable')&&identical(r$status,r$outcome$status)&&identical(r$dispatch_authorized,FALSE)&&identical(r$scientific_admission,'not_established'),'STORE_INTEGRITY','replayed typed result required')
  if(r$status=='Available'){
    e<-r$element_exactness;k<-if(t$kind %in% c('scalar','array'))length(r$outcome$payload$items)else 1L
    sl_e4_req(length(e)==k&&all(vapply(e,function(x)is.logical(x)&&length(x)==1L&&!is.na(x),logical(1))),'STORE_INTEGRITY','per-element evidence mismatch')
  };r
}
sl_e4_special <- function(x,t,rc2=FALSE){
  if(x$tag!='call')return(FALSE)
  (rc2&&sl_b_ungroup(x$callee)$name %in% c('sd','quantile'))||t$kind=='distribution'||identical(sl_b_ungroup(x$callee)$name,'indices')||any(vapply(x$arguments,function(a)identical(a$name,'over'),logical(1)))
}
sl_e4_core <- function(text,profile,env,store,id,ast=NULL,rc2=FALSE,dimensions=list(),covariance_source=NULL,domain_trace=FALSE){
  st<-NULL
  result<-sl_a4_guard(function(){
    sl_i3_text(text);sl_i3_id(id)
    if(is.null(ast))ast<-sl_parse(charToRaw(enc2utf8(text)),profile,'expression')$tree
    ast<-sl_b_ungroup(ast)
    st<<-sl_c_infer(ast,env,if(rc2)sl_rc2_catalog_local()else sl_c_catalog(),dimensions);t<-st$type
    # Static authorization of the whole AST precedes all realized lookups.
    if(ast$tag=='name'){
      r<-sl_e4_lookup(ast$name,t,store)
      binding_proof<-if(is.list(r$proof)&&identical(r$proof$kind,'rc2s_call'))r$proof else 'replayed_binding'
      return(sl_e4_record(r$outcome,st,r$element_exactness,list(list(event='lookup',span=ast$span,details=list(name=ast$name,source=r$outcome$provenance,element_exactness=r$element_exactness))),proof=binding_proof))
    }
    if(!is.null(st$resolved_call))return(sl_e4_rc2s_call_local(text,profile,env,store,id,ast,st,dimensions))
    if(sl_e4_special(ast,t,rc2)){
      r<-sl_e4_statistical(text,profile,env,store,id,ast,rc2=rc2,dimensions=dimensions,covariance_source=covariance_source)
      if(r$status!='Diagnostic')sl_e4_req(identical(r$outcome$type,t),'INTEGRATION_TYPE','statistical result differs from static type')
      return(sl_e4_record(r$outcome,st,if(r$status=='Available')list(r$exact_on_inputs)else list(),operands=r$operands,proof=r$proof,backend='R-statistical-composition-r1'))
    }
    r<-sl_e4_array(text,profile,env,store,id,ast,rc2=rc2,dimensions=dimensions,domain_trace=domain_trace)
    if(r$status!='Diagnostic')sl_e4_req(identical(r$outcome$type,t),'INTEGRATION_TYPE','array result differs from static type')
    sl_e4_record(r$outcome,st,r$element_exactness,r$trace,backend='R-array-composition-r1')
  })
  if(identical(result$schema,'SimLang-I4A-outcome-v0.1'))sl_e4_record(result,st)else result
}
sl_e4_inputs <- function(env,store,profile){
  sl_b4_map(env);sl_b4_map(store);sl_e4_req(all(names(store)%in%names(env)),'STORE','undeclared input slot')
  values<-list()
  for(n in names(env)){
    sl_e4_name(n,profile);b<-env[[n]];sl_i3_fields(b,c('type','value','authorized','capability'));sl_c4_type(b$type)
    sl_e4_req(is.null(b$value),'STATIC_VALUE','no caller supplied value premise');sl_c_binding(b$type,authorized=b$authorized,capability=b$capability)
    if(n %in% names(store))values[[n]]<-sl_e4_input(store[[n]],b$type)
  };values
}
sl_e4_start <- function(env=list(),store=list(),profile=sl_e4_profile())sl_a4_guard(function(){
  sl_e4_inputs(env,store,profile)
  sl_i3_canonical(list(schema='SimLang-I4E-session-v0.1',frontend='I2-probability-alias-r2',backend='R-integrated-r1',env=env,inputs=store,steps=list()))
})
sl_e4_replay <- function(session,profile){
  sl_i3_fields(session,c('schema','frontend','backend','env','inputs','steps'))
  sl_e4_req(identical(session,sl_i3_canonical(session))&&identical(session$schema,'SimLang-I4E-session-v0.1')&&identical(session$frontend,'I2-probability-alias-r2')&&identical(session$backend,'R-integrated-r1'),'SESSION_INTEGRITY','canonical session and exact version required')
  sl_e4_req(sl_a4_seq(session$steps)&&length(session$steps)<=128L,'RESOURCE_SCOPE','at most 128 immutable assignment steps')
  env<-session$env;store<-sl_e4_inputs(env,session$inputs,profile)
  for(s in session$steps){
    sl_i3_fields(s,c('name','source','result'));n<-sl_e4_name(s$name,profile)
    sl_e4_req(!n %in% names(env),'BINDING_EXISTS','immutable name already declared')
    r<-sl_e4_core(s$source,profile,env,store,paste0('binding:',n))
    sl_e4_req(r$status %in% c('Available','Unavailable')&&identical(r,s$result),'REPLAY_MISMATCH',paste('source/result does not replay:',n))
    sl_e4_type(r$outcome$type);env[[n]]<-sl_c_binding(r$outcome$type,authorized=TRUE);store[[n]]<-r
  };list(env=env,store=store)
}
sl_e4_evaluate <- function(session,text,profile=sl_e4_profile(),id='expression'){
  r<-sl_a4_guard(function(){s<-sl_e4_replay(session,profile);sl_e4_core(text,profile,s$env,s$store,id)})
  if(identical(r$schema,'SimLang-I4A-outcome-v0.1'))sl_e4_record(r)else r
}
sl_e4_bind <- function(session,name,source,profile=sl_e4_profile())sl_a4_guard(function(){
  s<-sl_e4_replay(session,profile);name<-sl_e4_name(name,profile)
  sl_e4_req(!name %in% names(s$env),'BINDING_EXISTS','immutable name already declared')
  sl_e4_req(length(session$steps)<128L,'RESOURCE_SCOPE','at most 128 immutable assignment steps')
  r<-sl_e4_core(source,profile,s$env,s$store,paste0('binding:',name))
  if(r$status=='Diagnostic')return(r$outcome)
  sl_e4_type(r$outcome$type)
  session$steps[[length(session$steps)+1L]]<-sl_i3_canonical(list(name=name,source=source,result=r))
  sl_i3_canonical(list(schema='SimLang-I4E-assignment-v0.1',status='Committed',session=session,result=r,scientific_admission='not_established',dispatch_authorized=FALSE))
})
