# I5D: one selected I3F Normal-study task. No replicate loop, generic conditional
# draws, scientific admission, or mutable persistence. Full audit receipt is
# distinct from the mathematical method environment; it is not a secure sandbox.
sl_5d_profile <- function()sl_profile('I5C/I5B/I5A/I4E/I4D/I4C/I4B/I4A/I3F/I3E/I3D/I3C/I3B/I3A/I2/I1/unicode')
sl_5d_need <- sl_5a_need
sl_5d_text <- function(source,ast){
  b<-charToRaw(enc2utf8(source));a<-ast$span$byte_start;z<-ast$span$byte_end
  sl_5d_need(a>=0L&&z>a&&z<=length(b),'SPAN','invalid expression source span')
  text<-rawToChar(b[seq.int(a+1L,z)]);Encoding(text)<-"UTF-8";sl_i3_text(text)
}
# Build from original source, never from external IR or arbitrary law/store.
# Re-elaboration is required on each public boundary. Selector is exact sid,
# not ordinal. A separate task binds replicate, draw extent and source revision.
sl_5d_prepare <- function(source,namespace,revision,scenario,replicate,profile=sl_5d_profile()){
  source<-sl_i3_text(source);namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision);scenario<-sl_i3_id(scenario)
  ir<-sl_f_elaborate(charToRaw(source),profile,namespace,revision)
  replicate<-sl_5a_int(replicate,1L,ir$replication$replicates)
  ix<-which(vapply(ir$scenarios,function(s)identical(s$id,scenario),logical(1)))
  sl_5d_need(length(ix)==1L,'SCENARIO','unknown exact scenario identity');sc<-ir$scenarios[[ix]]
  sl_5d_need(!ir$runnable&&!ir$dispatch_authorized&&ir$access$generator$status=='authorized','STATIC_IR','expected frozen candidate and generator access')
  d<-sl_parse(charToRaw(source),profile,'module')$tree$declarations[[1L]]
  block<-function(tag)d$body[[which(vapply(d$body,function(x)identical(x$tag,tag),logical(1)))]]
  gen<-block('generate')$body;draw<-gen[[1L]];method<-block('inline_method');design<-block('design')$body
  # The I3F guard already enforces a single unconditional Normal draw, exact
  # observation, named PositiveInteger count and a single estimate port.
  public<-unlist(lapply(Filter(function(x)x$tag=='public',design),function(x)x$names),use.names=FALSE)
  env<-list();inputs<-list()
  for(f in Filter(function(x)x$tag=='binding',design)){
    nm<-f$name;t<-sl_b_type(f$type);v<-sc$design[[nm]]
    o<-sl_a4_realize(t,list(v$literal),'literal',paste0('factor:',nm))
    sl_5d_need(o$status=='Available','FACTOR_UNAVAILABLE',paste('unavailable factor',nm))
    sl_5d_need(identical(o$payload$items[[1L]]$relation,'exact'),'FACTOR_EVIDENCE',paste('rounded design factor',nm))
    env[[nm]]<-sl_c_binding(t,authorized=TRUE);inputs[[nm]]<-o
  }
  s<-sl_e4_start(env,inputs,profile)
  sl_5d_need(identical(s$schema,'SimLang-I4E-session-v0.1'),'GENERATOR_SESSION','generator inputs not replayable')
  count<-sl_e4_evaluate(s,sl_5d_text(source,draw$count),profile,id='draw-count')
  sl_5d_need(count$status=='Available'&&all(unlist(count$element_exactness,use.names=FALSE))&&identical(count$outcome$type,sl_c_type('PositiveInteger')),'COUNT_EVIDENCE','exact positive draw count required')
  n<-sl_c4_items(count$outcome)[[1L]]
  sl_5d_need(n==sc$draw$count&&n<=50000,'COUNT_SCOPE','extent must match frozen IR and sampling profile');n<-as.integer(n)
  law<-sl_5c_plan(s,sl_5d_text(source,draw$law),profile)
  sl_5d_need(identical(law$law$outcome$type$law,'Normal')&&identical(law$steps_per_sample,2L),'LAW_SCOPE','I3F Normal profile only')
  # Component includes registered study revision, not physical worker or attempt.
  # Scenario id includes exact factors/count. Budget fixes this task's full draw.
  a<-sl_5a_address(namespace,scenario,replicate,'data',sl_i3_path('I5D',d$name,revision,draw$name))
  request<-sl_5a_request(a,law$contract,as.integer(n*law$steps_per_sample))
  task<-list(schema='SimLang-I5D-task-v0.1',source=source,namespace=namespace,revision=revision,scenario=scenario,replicate=replicate,seed=ir$replication$seed,draw_name=draw$name,count=n,count_result=count,law=law,request=request,scientific_admission='not_established',dispatch_authorized=FALSE)
  # Internal context is freshly reconstructed; not a caller supplied authority.
  list(task=task,scenario=sc,public=public,env=env,inputs=inputs,method=method,access=ir$access)
}
sl_5d_plan <- function(source,namespace,revision,scenario,replicate,profile=sl_5d_profile())sl_5d_prepare(source,namespace,revision,scenario,replicate,profile)$task
sl_5d_check <- function(task,profile){
  sl_5d_need(is.list(task)&&identical(task$schema,'SimLang-I5D-task-v0.1'),'TASK_INTEGRITY','task plan required')
  q<-sl_5d_prepare(task$source,task$namespace,task$revision,task$scenario,task$replicate,profile)
  sl_5d_need(identical(task,q$task),'TASK_INTEGRITY','task differs from source/scenario replay');q
}
sl_5d_registry <- function(reg,task){
  sl_5a_check(reg);sl_5d_need(identical(reg$config$seed,task$seed)&&identical(reg$config$namespace,task$namespace),'MASTER_CONFIG','study namespace/seed mismatch')
}
sl_5d_register <- function(reg,task,profile=sl_5d_profile()){
  q<-sl_5d_check(task,profile);sl_5d_registry(reg,q$task);sl_5a_register(reg,list(q$task$request))
}
# Internal adapter: only called on a freshly executed sample, never a public
# ingestion path. The full law and RNG receipt are outside the method store.
# Preserve origin and mark all Normal elements unbounded, even if bits happen
# to represent an integer. The observation ID contains no private factor value.
sl_5d_observation <- function(sample,q){
  t<-q$scenario$draw$type;n<-q$task$count;nm<-q$task$draw_name
  sl_5d_need(sample$count==n&&identical(sample$type$domain,t$domain)&&identical(sl_c4_shape(sample$type),sl_c4_shape(t)),'SAMPLE_TYPE','sample differs from IR carrier/extent')
  id<-paste0('observation:',nm);prov<-sl_a4_provenance(id,'stochastic_observation');prov$backend<-sl_5c_backend
  if(sample$status!='Available')return(sl_e4_record(sl_a4_unavailable(t,sample$code,prov,'sampling unavailable; no partial observation'),backend='R-I5D-observation-r1'))
  sl_5d_need(identical(sample$payload$shape,list(n))&&identical(sample$payload$order,'row-major')&&length(sample$payload$items)==n,'SAMPLE_TYPE','invalid sample payload')
  items<-lapply(sample$payload$items,function(a){sl_5d_need(a$kind=='binary64'&&sl_a4_native_domain('Real',sl_a4_unhex(a$bits)),'SAMPLE_TYPE','nonfinite Normal payload');list(kind='binary64',bits=a$bits,source=NULL,relation='stochastic_represented')})
  o<-sl_a4_available(t,list(kind='array',shape=list(n),order='row-major',items=items),prov)
  sl_e4_record(o,exact=rep(FALSE,n),proof='replayed_task_observation',backend='R-I5D-observation-r1')
}
# Execute only the registered parsed method body; no arbitrary source injection.
# Whitelist initial environment, then immutable sequential bindings. All input
# origins and evidence remain as records. Stop downstream after unavailable or
# diagnostic results; no fallback, no replacement draw, no scientific admission.
sl_5d_method <- function(q,obs,profile){
  env<-q$env[q$public];store<-list()
  for(n in q$public)store[[n]]<-sl_e4_input(q$inputs[[n]],env[[n]]$type)
  xn<-q$task$draw_name;env[[xn]]<-sl_c_binding(obs$outcome$type,authorized=TRUE);store[[xn]]<-obs
  visible<-names(env);steps<-list();blocked<-obs$status!='Available';out<-NULL
  for(x in q$method$body){
    nm<-x$name;sl_5d_need(q$access$methods[[nm]]$status=='authorized','METHOD_ACCESS','method access withheld')
    if(blocked){steps[[length(steps)+1L]]<-list(name=nm,status='Blocked',reason='upstream_unavailable_or_diagnostic',result=NULL);next}
    r<-sl_e4_core(sl_5d_text(q$task$source,x$expression),profile,env,store,paste0('method:',nm))
    expected<-q$scenario$expressions[[sl_i3_path('method',nm)]]$type
    if(r$status!='Diagnostic'&&!identical(r$outcome$type,expected))r<-sl_e4_record(sl_c4_diag('METHOD_TYPE','realized static type differs from registered IR type'))
    steps[[length(steps)+1L]]<-list(name=nm,status=r$status,reason=NULL,result=r)
    if(r$status!='Available'){blocked<-TRUE;next}
    if(x$tag=='output'){out<-r;next}
    sl_5d_need(!nm %in% names(env),'METHOD_SCOPE','immutable local name collision')
    env[[nm]]<-sl_c_binding(r$outcome$type,authorized=TRUE);store[[nm]]<-r
  }
  # This role record is audit metadata, never a mathematical input to the method.
  list(visible=as.list(visible),steps=steps,status=if(is.null(out))'Withheld'else'ConditionalPreview',output=out,role=q$scenario$estimate,scientific_admission='not_established')
}
sl_5d_execute <- function(reg,task,profile=sl_5d_profile()){
  q<-sl_5d_check(task,profile);sl_5d_registry(reg,task)
  rec<-sl_5a_lookup(reg,task$request$address)
  sl_5d_need(identical(rec$request,task$request),'TASK_ALLOCATION','allocation contract or budget differs from task')
  cursor<-sl_5b_open(reg,task$request$address,task$law$contract)
  sample<-sl_5c_sample(reg,cursor,task$law,task$count,profile)
  obs<-sl_5d_observation(sample,q);method<-sl_5d_method(q,obs,profile)
  list(schema='SimLang-I5D-receipt-v0.1',task=task,sample=sample,observation=obs,method=method,status=if(method$status=='ConditionalPreview')'ConditionalPreview'else'Withheld',scientific_admission='not_established',dispatch_authorized=FALSE)
}
sl_5d_replay <- function(reg,receipt,profile=sl_5d_profile()){
  sl_5d_need(is.list(receipt)&&identical(receipt$schema,'SimLang-I5D-receipt-v0.1'),'RECEIPT_INTEGRITY','task receipt required')
  r<-sl_5d_execute(reg,receipt$task,profile)
  sl_5d_need(identical(r,receipt),'RECEIPT_INTEGRITY','receipt differs from deterministic replay');r
}
