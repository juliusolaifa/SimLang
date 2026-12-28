# I3F: deliberately restricted fixed-design scalar Normal study elaboration.
# No host evaluation, RNG, reference admission, task expansion or dispatch.
sl_f_fail <- function(code,message) stop(structure(list(message=message,call=NULL,code=code),class=c('simlang_i3f_error','error','condition')))
sl_f_need <- function(ok,code,message) if(!isTRUE(ok))sl_f_fail(code,message)
sl_f_literal <- function(x) {
  x<-sl_b_ungroup(x);if(x$tag=='number')return(sl_b_scalar(x$value))
  if(x$tag=='unary'&&x$operator %in% c('+','-')&&x$operand$tag=='number')return(sl_b_scalar(paste0(x$operator,x$operand$value)))
  sl_f_fail('LITERAL_PROFILE','exact scalar decimal literals required')
}
sl_f_integer <- function(v,limit=1000000L,positive=TRUE) {
  r<-sl_c_rat(v);sl_f_need(!is.null(r)&&r[2L]==1&&r[1L]>=(if(positive)1 else 0),'INTEGER_PROFILE','bounded exact integer required')
  sl_f_need(r[1L]<=limit,'INTEGER_PROFILE','integer outside initial implementation budget');as.integer(r[1L])
}
sl_f_call <- function(x,id,arity) {x<-sl_b_ungroup(x);isTRUE(x$tag=='call'&&x$callee$tag=='name'&&x$callee$name==id&&length(x$arguments)==arity&&all(vapply(x$arguments,function(a)is.null(a$name),logical(1))))}
sl_f_field <- function(x) {x<-sl_b_ungroup(x);sl_f_need(x$tag=='field'&&x$object$tag=='name','EVALUATION_PROFILE','exact method.output reference required');list(x$object$name,x$name)}
sl_f_elaborate <- function(source,profile,namespace,revision) {
  namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
  ast<-sl_parse(source,profile,'module');ds<-ast$tree$declarations
  sl_f_need(length(ds)==1L&&ds[[1L]]$tag=='study_declaration','STUDY_PROFILE','one inline study only')
  d<-ds[[1L]];bs<-d$body;tags<-vapply(bs,function(x)x$tag,character(1));required<-c('aims','design','generate','targets','inline_method','evaluate','replication')
  sl_f_need(length(tags)==7L&&setequal(tags,required),'STUDY_PROFILE','exactly seven inline components and one method required')
  block<-function(t)bs[[match(t,tags)]]
  # I3A syntax inventory is separate from the newly elaborated registry lineage.
  index<-sl_i3a_index(ast,sl_i3_path(namespace,'syntax'),revision)
  key<-function(kind,id)sl_key(kind,sl_i3_path(namespace,d$name,id),revision)
  sk<-key('study','study');dk<-key('design','design');gk<-key('generator','generate');rk<-key('replication','replication');ak<-key('aim','aims')
  method<-block('inline_method');mk<-key('method',method$name)
  # Literal factor lists; no derived factors or silent duplicate removal.
  factors<-list();public<-character();design<-block('design')$body
  for(x in design) {
    if(x$tag=='public'){public<-c(public,unlist(x$names,use.names=FALSE));next}
    sl_f_need(x$tag=='binding'&&!is.null(x$type),'DESIGN_PROFILE','typed scalar literal factors only')
    sl_f_need(!x$name %in% names(factors),'DUPLICATE_FACTOR','duplicate design factor')
    t<-sl_b_type(x$type);sl_f_need(sl_d_numeric_scalar(t),'DESIGN_PROFILE','numeric scalar factor required')
    a<-sl_b_ungroup(x$expression);v<-lapply(if(a$tag=='sequence')a$items else list(a),sl_f_literal)
    sl_f_need(length(v)>0L,'DESIGN_PROFILE','empty factor')
    for(z in v)sl_f_need(sl_b_membership(t,z)$status=='satisfied','FACTOR_DOMAIN','factor outside domain or exact representation')
    sl_f_need(!anyDuplicated(lapply(v,function(z)z$exact)),'DUPLICATE_FACTOR_VALUE','duplicate exact alternatives outside initial profile')
    factors[[x$name]]<-list(type=t,values=v,syntax=sl_ast_payload(x))
  }
  sl_f_need(length(factors)>0L&&!any(names(factors) %in% c('.observed','.truth','.estimate'))&&!anyDuplicated(public)&&all(public %in% names(factors)),'PUBLIC_PROFILE','public names must be unique declared factors')
  # No shadowing across the initial single-study flat interface.
  gen<-block('generate')$body;sl_f_need(length(gen)==2L&&gen[[1L]]$tag=='draw'&&gen[[2L]]$tag=='observe','GENERATOR_PROFILE','one draw followed by explicit observe')
  draw<-gen[[1L]];xn<-draw$name;sl_f_need(!xn %in% names(factors)&&identical(gen[[2L]]$names,list(xn))&&!length(draw$parents),'OBSERVATION_PROFILE','one unconditioned explicitly observed draw required')
  sl_f_need(sl_f_call(draw$law,'Normal',2L)&&!is.null(draw$count)&&draw$count$tag=='name'&&draw$count$name %in% names(factors),'GENERATOR_PROFILE','Normal(mean,variance) with named design count required')
  nn<-draw$count$name;sl_f_need(factors[[nn]]$type$domain=='PositiveInteger','COUNT_TYPE','draw count must be declared PositiveInteger')
  targets<-block('targets')$body;sl_f_need(length(targets)==1L&&targets[[1L]]$tag=='target','TARGET_PROFILE','one scalar target required');target<-targets[[1L]];tn<-target$name;tk<-key('target',tn)
  sl_f_need(!tn %in% c(names(factors),xn)&&target$expression$tag=='name'&&target$expression$name %in% names(factors),'TARGET_PROFILE','distinct target name and exact design-factor reference required')
  truthname<-target$expression$name;sl_f_need(!truthname %in% public,'TRUTH_PUBLIC_PROFILE','public target truth requires explicit known-parameter or oracle regime outside initial profile');tt<-sl_b_type(target$type);sl_f_need(sl_d_numeric_scalar(tt)&&sl_c_implies(factors[[truthname]]$type$domain,tt$domain),'TARGET_TYPE','target carrier incompatible with factor')
  # A single scalar estimate output, with optional sequential local bindings.
  mb<-method$body;sl_f_need(length(mb)>0L&&tail(mb,1L)[[1L]]$tag=='output'&&all(vapply(head(mb,-1L),function(x)x$tag=='binding'&&is.null(x$type),logical(1))),'METHOD_PROFILE','untyped locals followed by one scientific output required')
  out<-tail(mb,1L)[[1L]];ot<-sl_b_ungroup(out$type)
  sl_f_need(sl_f_call(ot,'Estimate',1L),'ROLE_PROFILE','one Estimate role required')
  ta<-ot$arguments[[1L]]$expression
  sl_f_need(ta$tag %in% c('name','target_identity')&&identical(ta$name,tn),'TARGET_ALIGNMENT','output target identity must match declared target')
  mn<-vapply(mb,function(x)x$name,character(1));sl_f_need(!anyDuplicated(mn)&&!any(mn %in% c(names(factors),xn,tn)),'METHOD_SCOPE','local and output names must be distinct and not shadow interface names')
  evals<-block('evaluate')$body;sl_f_need(length(evals)>0L&&all(vapply(evals,function(x)x$tag=='evaluation'&&!is.null(x$name),logical(1))),'EVALUATION_PROFILE','named bias or rmse evaluations required')
  en<-vapply(evals,function(x)x$name,character(1));sl_f_need(!anyDuplicated(en),'DUPLICATE_EVALUATION','duplicate evaluation name')
  ekeys<-lapply(en,function(n)key('evaluation',n));names(ekeys)<-en
  metrics<-list();for(e in evals){a<-e$expression;sl_f_need(sl_f_call(a,'bias',1L)||sl_f_call(a,'rmse',1L),'EVALUATION_PROFILE','only one-operand bias and rmse supported');sl_f_need(identical(sl_f_field(a$arguments[[1L]]$expression),list(method$name,out$name)),'EVALUATION_ALIGNMENT','unknown or mismatched estimate port');metrics[[e$name]]<-a$callee$name}
  rep<-block('replication')$body;rn<-vapply(rep,function(x)if(is.null(x$name))''else x$name,character(1))
  sl_f_need(length(rep)==2L&&setequal(rn,c('seed','replicates'))&&all(vapply(rep,function(x)x$tag=='binding'&&is.null(x$type),logical(1))),'REPLICATION_PROFILE','fixed seed and replicate count only')
  seed<-sl_f_integer(sl_f_literal(rep[[match('seed',rn)]]$expression),2147483647L,FALSE);reps<-sl_f_integer(sl_f_literal(rep[[match('replicates',rn)]]$expression))
  # Explicit design Cartesian expansion; finite resource ceiling, not a language restriction.
  combos<-list(list());for(n in names(factors)){sl_f_need(length(combos)*length(factors[[n]]$values)<=256L,'SCENARIO_BUDGET','initial profile limited to 256 scenarios');nexts<-list();for(c in combos)for(v in factors[[n]]$values){cc<-c;cc[[n]]<-v;nexts[[length(nexts)+1L]]<-cc};combos<-nexts}
  r<-sl_registry(namespace);put<-function(k,p,deps=list()){r<<-sl_reg_add(r,sl_record(k,p,deps));invisible(k)}
  for(rec in sl_c_registry()$records)r<-sl_reg_add(r,rec)
  aims<-lapply(block('aims')$body,sl_ast_payload);put(ak,list(aims=aims));put(dk,list(factors=factors,public=as.list(public)))
  put(gk,list(syntax=sl_ast_payload(draw),observation=list(xn),contract='iid_conditional_on_scenario'),list(sl_edge('data',dk)))
  put(tk,sl_d_target_contract('estimand',tt,sl_ast_payload(target$expression),setNames(list(factors[[truthname]]$type),truthname),'scenario','original','scalar'),list(sl_edge('data',dk)))
  put(mk,list(syntax=sl_ast_payload(method),output=out$name),list(sl_edge('data',gk),sl_edge('descriptive',tk)))
  for(n in en)put(ekeys[[n]],list(metric=metrics[[n]],population='eligible',eligibility='all_registered_outer_units_in_scenario',missing_operands='withhold_point_estimate',uncertainty=list(status='unsupported_pending_registered_uncertainty_contract',fallback=FALSE),reference='required_exact_candidate',contribution=if(metrics[[n]]=='bias')'error'else'squared_error',transform=if(metrics[[n]]=='bias')'identity'else'sqrt'),list(sl_edge('data',mk),sl_edge('data',tk)))
  put(rk,list(seed=seed,replicates=reps,scope='per_scenario',policy='fixed'))
  B<-list(A=list(ak),D=list(dk),G=list(gk),T=list(tk),M=list(mk),E=unname(ekeys),R=list(rk));put(sk,list(name=d$name,responsibilities=B,source=sl_ast_payload(d)),lapply(unlist(B,recursive=FALSE,use.names=FALSE),function(k)sl_edge('descriptive',k)));sl_reg_check(r)
  scope<-sl_key_token(sk)
  # Only explicit observed X is released from the generator. The scientific
  # computational DAG retains ancestry; the interface DAG starts at released
  # observation and declared evaluation ports, never at their private ancestors.
  sources<-list();for(n in names(factors))sources[[n]]<-sl_d_source(r,sk,sl_i3_path('factor',n),if(n %in% public)'public'else'generator_private',truth_bearing=identical(n,truthname))
  sources[['.observed']]<-sl_d_source(r,sk,sl_i3_path('observation',xn),'observed')
  sources[['.truth']]<-sl_d_source(r,sk,sl_i3_path('truth',tn),'evaluation_only')
  sources[['.estimate']]<-sl_d_source(r,sk,sl_i3_path('output',method$name,out$name),'observed')
  st<-lapply(sources,sl_d_source_token);cons<-c(list(sl_d_consumer(r,sk,gk,'generator'),sl_d_consumer(r,sk,mk,'method')),lapply(unname(ekeys),function(k)sl_d_consumer(r,sk,k,'evaluation')))
  policy<-sl_d_policy(r,sk,unname(sources),cons)
  for(n in names(factors)){policy<-sl_d_grant(policy,st[[n]],gk,if(n %in% public)'public'else'generator','declared design input');if(n %in% public)policy<-sl_d_grant(policy,st[[n]],mk,'public','explicit public directive')}
  policy<-sl_d_grant(policy,st[['.observed']],mk,'observed','explicit observe directive')
  for(k in ekeys){policy<-sl_d_grant(policy,st[['.truth']],k,'reference','evaluation-only target');policy<-sl_d_grant(policy,st[['.estimate']],k,'observed','declared estimate port')}
  fnode<-function(n)sl_i3_path('factor',n);xnode<-sl_i3_path('draw',xn);onode<-sl_i3_path('observation',xn);tnode<-sl_i3_path('target',tn);mnode<-function(n)sl_i3_path('method',method$name,n);evnode<-function(n)sl_i3_path('evaluate',n)
  bind<-lapply(names(factors),function(n)sl_e_binding(list(n),fnode(n)));gb<-sl_e_statement_refs(draw,bind);gedges<-sl_e_statement_edges(xnode,gb)
  refs<-c(bind,list(sl_e_binding(list(xn),onode),sl_e_binding(list(tn),tnode,'identity'),sl_e_binding(list('targets',tn),tnode,'identity')))
  methodrefs<-list();medges<-list();for(x in mb){z<-sl_e_statement_refs(x,refs);methodrefs[[x$name]]<-z;medges<-c(medges,sl_e_statement_edges(mnode(x$name),z));refs<-c(refs,list(sl_e_binding(list(x$name),mnode(x$name))))}
  nodes<-lapply(names(factors),function(n)sl_e_node(fnode(n),'scenario','scenario','pure',sources=list(st[[n]]),contract=dk))
  nodes<-c(nodes,list(sl_e_node(xnode,'post_realization','replicate','stochastic',consumer=gk,contract=gk),sl_e_node(onode,'post_realization','replicate','pure',sources=list(st[['.observed']]),contract=gk),sl_e_node(tnode,'scenario','scenario','pure',sources=list(st[['.truth']]),contract=tk)),lapply(mb,function(x)sl_e_node(mnode(x$name),'post_realization','replicate','unknown',consumer=mk,contract=mk)))
  edges<-c(gedges,list(sl_e_edge(onode,xnode,'value'),sl_e_edge(tnode,fnode(truthname),'value')),medges)
  for(n in en){nodes<-c(nodes,list(sl_e_node(evnode(n),'evaluation','evaluation','pure',consumer=ekeys[[n]],contract=ekeys[[n]])));edges<-c(edges,list(sl_e_edge(evnode(n),mnode(out$name),'value'),sl_e_edge(evnode(n),tnode,'value')))}
  full<-sl_e_analyze(sl_e_graph(scope,nodes,edges))
  # Method interface graph cuts only explicit observed release. Evaluation
  # access is separately checked on its exact scientific reference/port pair.
  iface<-sl_e_analyze(sl_e_graph(scope,Filter(function(n)!startsWith(n$id,sl_i3_path('evaluate')),nodes),Filter(function(e)!(e$consumer==onode&&e$producer==xnode)&&!startsWith(e$consumer,sl_i3_path('evaluate')),edges)))
  access<-list(generator=sl_e_check_access(full,policy,xnode),methods=list(),evaluations=list())
  sl_f_need(access$generator$status=='authorized','GENERATOR_ACCESS','generator access withheld')
  for(x in mb){a<-sl_e_check_access(iface,policy,mnode(x$name));sl_f_need(a$status=='authorized','METHOD_ACCESS','method provenance not authorized');access$methods[[x$name]]<-a}
  for(n in en){a<-sl_d_access(policy,ekeys[[n]],sl_d_derive(policy,list(sl_d_information(policy,st[['.truth']]),sl_d_information(policy,st[['.estimate']]))));sl_f_need(a$status=='authorized','EVALUATION_ACCESS','evaluation access withheld');access$evaluations[[n]]<-a}
  scenarios<-list();for(j in seq_along(combos)){
    cv<-combos[[j]];parts<-list('scenario');for(n in sort(names(cv),method='radix')){z<-cv[[n]]$exact;parts<-c(parts,list(n,factors[[n]]$type$domain,as.character(z$sign),z$digits,as.character(z$exponent)))};sid<-do.call(sl_i3_path,parts);ge<-list();me<-list()
    for(n in names(factors)){ge[[n]]<-sl_d_authorized_binding(policy,gk,sl_d_information(policy,st[[n]]),factors[[n]]$type,cv[[n]])$binding;if(n %in% public)me[[n]]<-sl_d_authorized_binding(policy,mk,sl_d_information(policy,st[[n]]),factors[[n]]$type,cv[[n]])$binding}
    law<-sl_c_infer(draw$law,ge);count<-sl_c_infer(draw$count,ge);N<-sl_f_integer(cv[[nn]]);dimenv<-setNames(list(sl_b_dim_binding(factors[[nn]]$type$domain,cv[[nn]],TRUE)),nn);extent<-sl_b_dimension(draw$count,dimenv,positive=TRUE);sl_f_need(extent$status=='satisfied'&&extent$value==N,'COUNT_TYPE','dependent extent not established');xt<-sl_c_type('Real',list(extent))
    me[[xn]]<-sl_d_authorized_binding(policy,mk,sl_d_information(policy,st[['.observed']]),xt)$binding
    expressions<-list(law=law,count=count);req<-list();reported<-list()
    addreq<-function(z,k,id,stage){for(o in z$obligations)if(o$status=='violated'&&!length(o$guards))sl_f_fail('DOMAIN_VIOLATION',paste(id,o$code));b<-sl_e_import_expression(z,scope,k,sl_i3_path(sid,id),stage,list('execution'),list('mechanical','analytical','declared_assumption'));req<<-c(req,b$requirements);reported<<-c(reported,b$reported_candidates)}
    addreq(law,gk,'law','scenario');addreq(count,gk,'count','scenario')
    for(x in mb){z<-sl_c_infer(x$expression,me);sl_f_need(sl_d_numeric_scalar(z$type),'METHOD_TYPE','numeric scalar method expression required');expressions[[sl_i3_path('method',x$name)]]<-z;addreq(z,mk,x$name,'post_realization');if(x$tag=='binding'){info<-sl_d_derive(policy,lapply(access$methods[[x$name]]$information$sources,function(s)sl_d_information(policy,s)));me[[x$name]]<-sl_d_authorized_binding(policy,mk,info,z$type)$binding}else ot_actual<-z$type}
    identity<-sl_d_instance(r,tk,setNames(list(cv[[truthname]]),truthname),sl_d_scope(sk,sid));truth<-sl_d_role(r,'Truth',identity,tt);estimate<-sl_d_role(r,'Estimate',identity,ot_actual,list(port=sl_d_port(r,mk,out$name),scale='original',coordinates='scalar'))
    reference<-sl_d_reference(r,identity,'Exact',sl_i3_path(sid,'reference'),'declared target factor; admission not established')
    relation<-sl_d_relation(r,'error',estimate,truth,reference)
    for(n in en)for(o in relation$obligations)req<-c(req,list(sl_e_requirement(sl_i3_path(sid,n,o),scope,ekeys[[n]],list(code=o),'evidence','evaluation',list('execution'))))
    req<-c(req,list(sl_e_requirement(sl_i3_path(sid,'backend'),scope,gk,list(code='realization_unqualified'),'execution_capability','preflight',list('execution'),bases=list('qualified_capability'))))
    gate<-sl_e_gate(scope,'execution','declaration',req)
    scenarios[[j]]<-list(id=sid,ordinal=as.integer(j),design=cv,draw=list(count=N,type=xt,law=law$type),truth=truth,estimate=estimate,reference=reference,relation=relation,expressions=expressions,requirements=req,reported_candidates=reported,gate=gate)
  }
  # All operation occurrences must resolve to registered exact operation keys.
  for(s in scenarios)for(z in s$expressions)for(o in z$operations)sl_reg_get(r,sl_key('operation',sl_i3_path(o$form,o$id),o$revision))
  list(schema='SimLang-I3F-static-v0.1',status='integrated_static_candidate',runnable=FALSE,dispatch_authorized=FALSE,ir=list(v='0.1',s=sk,rho=r,B=B),syntax_index=index,policy=policy,computational=full,interface=iface,access=access,scenarios=scenarios,replication=list(seed=seed,replicates=reps,scope='per_scenario'),limitations=list('no_reference_admission','no_realized_validation','no_backend_qualification','no_task_expansion','no_canonical_interchange'))
}
