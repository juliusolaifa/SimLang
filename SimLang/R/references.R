# Scoped extraction for the I2 expression fragment. Unknown calls/paths are retained.
# The caller supplies exact bindings. No automatic namespace or grant admission.
sl_e_binding <- function(path,node,relation='value') {
  path<-sl_e_seq(path);if(!length(path))sl_e_fail('BINDING','empty reference path')
  sl_i3_canonical(list(path=lapply(path,sl_i3_id),node=sl_i3_id(node),relation=sl_e_choice(relation,c('value','identity'),'BINDING_RELATION')))
}
sl_e_path_token <- function(path) do.call(sl_i3_path,path)
sl_e_refs <- function(ast,bindings=list(),mode='value',catalog=sl_c_catalog()) {
  mode<-sl_e_choice(mode,c('value','type','policy','stochastic'),'REFERENCE_MODE');env<-list();sl_e_seq(bindings)
  for(b in bindings){sl_i3_fields(b,c('path','node','relation'));b<-do.call(sl_e_binding,b);k<-sl_e_path_token(b$path);if(k %in% names(env))sl_e_fail('DUPLICATE_BINDING','ambiguous exact path');env[[k]]<-b}
  refs<-list();issues<-list();locals<-list();ops<-list()
  issue<-function(code,x,detail) {issues[[length(issues)+1L]]<<-list(code=code,syntax=sl_ast_payload(x),span=x$span,detail=detail)}
  add<-function(path,x,bound,rel) {
    if(length(path)==1L&&path[[1L]] %in% bound)return(invisible(NULL))
    k<-sl_e_path_token(path);b<-env[[k]];if(is.null(b)){issue('UNRESOLVED_REFERENCE',x,path);return(invisible(NULL))}
    # Policy references remain policy edges even when they read an evaluation.
    r<-if(rel=='policy')'policy'else if(b$relation=='identity')'identity'else rel
    refs[[length(refs)+1L]]<<-list(path=path,producer=b$node,relation=r,span=x$span)
  }
  path_of<-function(x) {x<-sl_b_ungroup(x);if(x$tag=='name')return(list(x$name));if(x$tag=='target_identity')return(list('targets',x$name));if(x$tag=='field'){p<-path_of(x$object);if(!is.null(p))return(c(p,list(x$name)))};NULL}
  type_calls<-c('Symmetric','PSD','PD','Simplex','Set','Sequence','Probability','Distribution','Hypothesis','Truth','Estimate','StandardError','ConfidenceSet','CredibleSet','Posterior','Prediction','PredictionSet','PredictiveDistribution','PValue','TestDecision')
  role_calls<-c('Truth','Estimate','StandardError','ConfidenceSet','CredibleSet','Posterior','Prediction','PredictionSet','PredictiveDistribution','PValue','TestDecision')
  walk<-function(x,bound=character(),rel=mode) {
    if(is.null(x))return(invisible(NULL));tag<-x$tag
    if(tag %in% c('number','string','boolean','domain','infinity','all'))return(invisible(NULL))
    if(tag=='name'&&rel=='type'&&x$name %in% c('Probability','Distribution','Hypothesis'))return(invisible(NULL))
    if(tag %in% c('name','target_identity','field')){p<-path_of(x);if(!is.null(p)){if(length(p)>1L&&p[[1L]] %in% bound){issue('UNSUPPORTED_BOUND_FIELD',x,p);return(invisible(NULL))};add(p,x,bound,rel);return(invisible(NULL))};walk(x$object,bound,rel);issue('UNRESOLVED_FIELD',x,list());return(invisible(NULL))}
    if(tag=='group'){walk(x$expression,bound,rel);return(invisible(NULL))}
    if(tag=='binary'){walk(x$left,bound,rel);walk(x$right,bound,rel);return(invisible(NULL))}
    if(tag=='unary'){walk(x$operand,bound,rel);return(invisible(NULL))}
    if(tag=='superscript_power'){walk(x$base,bound,rel);return(invisible(NULL))}
    if(tag=='sequence'){for(y in x$items)walk(y,bound,rel);return(invisible(NULL))}
    if(tag=='index'){walk(x$object,bound,rel);for(y in x$selectors)walk(y,bound,rel);return(invisible(NULL))}
    if(tag!='call'){issue('UNSUPPORTED_REFERENCE_SYNTAX',x,list(tag));return(invisible(NULL))}
    cal<-sl_b_ungroup(x$callee);args<-x$arguments;an<-vapply(args,function(y)if(is.null(y$name))''else y$name,character(1));id<-if(cal$tag %in% c('name','math_callable'))cal$name else NULL
    if(rel=='type'&&(cal$tag=='domain'||(!is.null(id)&&id %in% type_calls))) {
      for(y in args)walk(y$expression,bound,if(!is.null(id)&&id %in% role_calls)'identity'else rel);return(invisible(NULL))
    }
    if('over' %in% an) {
      # Only registered binder forms have authority to introduce lexical scope.
      c<-if(is.null(id))NULL else catalog[[sl_i3_path('binder',id)]];a<-NULL
      if(!is.null(c)&&!id %in% bound&&!sl_e_path_token(list(id)) %in% names(env)){pars<-unlist(c$parameters,use.names=FALSE);a<-setNames(rep(list(NULL),length(pars)),pars);j<-1L;ok<-TRUE
        for(y in args){p<-y$name;if(is.null(p)){if(j>length(pars)){ok<-FALSE;break};p<-pars[j];j<-j+1L};if(!p %in% pars||!is.null(a[[p]])){ok<-FALSE;break};a[[p]]<-y$expression}
        if(!ok||any(vapply(a,is.null,logical(1)))||sl_b_ungroup(a$over)$tag!='name')a<-NULL
      }
      if(!is.null(a)){n<-sl_b_ungroup(a$over)$name;d<-if('law' %in% names(a))a$law else a$domain;walk(d,bound,rel);locals[[length(locals)+1L]]<<-list(name=n,span=x$span);ops[[length(ops)+1L]]<<-list(id=id,form='binder',revision=c$revision);walk(a$body,c(bound,n),rel);return(invisible(NULL))}
      issue('UNRESOLVED_BINDER',x,list());for(y in args)walk(y$expression,bound,rel);return(invisible(NULL))
    }
    p<-path_of(cal);shadowed<-!is.null(p)&&length(p)==1L&&(p[[1L]] %in% bound||sl_e_path_token(p) %in% names(env))
    c<-if(is.null(id)||shadowed)NULL else catalog[[sl_i3_path('call',id)]]
    candidates<-if(is.null(id)||shadowed)NULL else sl_c2_rc2s_named(catalog,id)
    if(length(candidates)){
      if(!is.null(c))candidates<-c(list(c),candidates)
      ops[[length(ops)+1L]]<<-list(id=id,form='call',
        candidates=unname(lapply(candidates,function(s)list(id=s$id,revision=s$revision))))
    }else if(!is.null(c))ops[[length(ops)+1L]]<<-list(id=id,form='call',revision=c$revision)
    else {issue('UNRESOLVED_CALL_CONTRACT',cal,list());if(!is.null(p)&&sl_e_path_token(p) %in% names(env))add(p,cal,bound,rel)}
    for(y in args)walk(y$expression,bound,rel);invisible(NULL)
  }
  walk(ast);sl_i3_canonical(list(schema='SimLang-I3E-references-v0.1',references=refs,issues=issues,binders=locals,operations=ops,status=if(length(issues))'unresolved'else'declared_fragment_candidate',runnable=FALSE))
}
sl_e_ref_edges <- function(consumer,refs) {
  if(!identical(refs$schema,'SimLang-I3E-references-v0.1')||refs$status!='declared_fragment_candidate'||length(refs$issues))sl_e_fail('UNRESOLVED_REFERENCES','withhold graph handoff for unresolved syntax')
  out<-list();for(r in refs$references){e<-sl_e_edge(consumer,r$producer,r$relation);out[[sl_i3_path(e$consumer,e$producer,e$relation)]]<-e};unname(out)
}
# Source inventory: AST occurrence custody only; callers still bind exact scopes.
sl_i3e_inventory <- function(ast) {
  if(!identical(ast$schema,'SimLang-AST-v0.1')||ast$mode!='module')sl_e_fail('AST_SCHEMA','module AST required')
  records<-list();walk<-function(x,path=list()) {
    if(!is.list(x))return(invisible(NULL))
    if(!is.null(x$tag)){
      for(f in c('type','expression','law','count'))if(!is.null(x[[f]])&&x$tag %in% c('binding','output','target','input_slot','target_slot','draw','evaluation','where','until','report_expression','method_reference','design_reference','generate_reference','design_declaration_reference')){
        rel<-if(f=='type')'type'else if(x$tag=='until')'policy'else if(x$tag=='draw')'stochastic'else 'value'
        records[[length(records)+1L]]<<-list(path=path,tag=x$tag,field=f,relation=rel,syntax=sl_ast_payload(x[[f]]),span=x[[f]]$span,status='unbound_occurrence')
      }
      if(x$tag=='draw'&&length(x$parents))records[[length(records)+1L]]<<-list(path=path,tag=x$tag,field='parents',relation='stochastic',syntax=x$parents,span=x$span,status='unbound_occurrence')
    }
    for(j in seq_along(x))if(is.list(x[[j]]))walk(x[[j]],c(path,list(if(is.null(names(x)))as.character(j)else names(x)[j])))
  };walk(ast$tree)
  sl_i3_canonical(list(schema='SimLang-I3E-inventory-v0.1',status='unbound_occurrences',runnable=FALSE,occurrences=records))
}
# Resolve the expressions of one supported declaration against its caller-bound
# lexical environment. Source paths and conditional parents survive the handoff.
sl_e_statement_refs <- function(x,bindings=list(),catalog=sl_c_catalog()) {
  if(!x$tag %in% c('binding','output','target','input_slot','target_slot','draw','evaluation','where','until'))sl_e_fail('STATEMENT','unsupported declaration fragment')
  parts<-list();put<-function(key,ast,mode){if(!is.null(ast))parts[[key]]<<-sl_e_refs(ast,bindings,mode,catalog)}
  put('type',x$type,'type');put('expression',x$expression,if(x$tag=='until')'policy'else'value')
  if(x$tag=='draw'){
    put('law',x$law,'stochastic');put('count',x$count,'stochastic')
    for(j in seq_along(x$parents))put(paste0('parent_',j),list(tag='name',name=x$parents[[j]],span=x$span),'stochastic')
  }
  sl_i3_canonical(list(schema='SimLang-I3E-statement-references-v0.1',syntax=sl_ast_payload(x),parts=parts,status=if(all(vapply(parts,function(r)r$status=='declared_fragment_candidate',logical(1))))'declared_fragment_candidate'else'unresolved',runnable=FALSE))
}
sl_e_statement_edges <- function(consumer,statement) {
  if(!identical(statement$schema,'SimLang-I3E-statement-references-v0.1')||statement$status!='declared_fragment_candidate')sl_e_fail('UNRESOLVED_REFERENCES','statement contains unresolved references')
  out<-list();for(p in statement$parts)for(e in sl_e_ref_edges(consumer,p))out[[sl_i3_path(e$consumer,e$producer,e$relation)]]<-e;unname(out)
}
