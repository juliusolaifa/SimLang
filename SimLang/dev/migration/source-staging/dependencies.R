# I3E: finite declared dependency graph, not a task plan or an access grant.
sl_e_fail <- function(code,message) stop(structure(list(message=message,call=NULL,code=code),class=c('simlang_dependency_error','error','condition')))
sl_e_choice <- function(x,choices,code) {x<-sl_i3_id(x);if(!x %in% choices)sl_e_fail(code,paste('unsupported',x));x}
sl_e_flag <- function(x) {if(!is.logical(x)||length(x)!=1L||is.na(x)||!is.null(attributes(x)))sl_e_fail('FLAG','explicit Boolean required');x}
sl_e_seq <- function(x) {if(!is.list(x)||!is.null(names(x)))sl_e_fail('SEQUENCE','unnamed list required');x}
sl_e_ids <- function(x) {sl_e_seq(x);v<-vapply(x,sl_i3_id,character(1),USE.NAMES=FALSE);if(anyDuplicated(v))sl_e_fail('DUPLICATE_ID','duplicate identity');as.list(sort(v,method='radix'))}
sl_e_stages <- c('declaration','scenario','preflight','post_realization','evaluation','report_policy')
sl_e_stage <- function(x) sl_e_choice(x,sl_e_stages,'STAGE')
sl_e_frequency <- c('constant','scenario','replicate','inner','evaluation','unknown')
sl_e_ordering <- c('value','type','stochastic','information','validation','execution')
sl_e_relations <- c(sl_e_ordering,'identity','descriptive','policy','template')
sl_e_node <- function(id,stage,frequency='unknown',effect='unknown',sources=list(),consumer=NULL,obligations=list(),contract=NULL,guarded=FALSE) {
  sl_i3_canonical(list(id=sl_i3_id(id),stage=sl_e_stage(stage),frequency=sl_e_choice(frequency,sl_e_frequency,'FREQUENCY'),effect=sl_e_choice(effect,c('pure','stochastic','external','unknown'),'EFFECT'),sources=sl_e_ids(sources),consumer=if(is.null(consumer))NULL else sl_key_check(consumer),obligations=sl_e_ids(obligations),contract=if(is.null(contract))NULL else sl_key_check(contract),guarded=sl_e_flag(guarded)))
}
sl_e_edge <- function(consumer,producer,relation) sl_i3_canonical(list(consumer=sl_i3_id(consumer),producer=sl_i3_id(producer),relation=sl_e_choice(relation,sl_e_relations,'RELATION')))
sl_e_graph <- function(scope,nodes,edges=list()) {
  scope<-sl_i3_id(scope);sl_e_seq(nodes);sl_e_seq(edges)
  n<-list();for(x in nodes){sl_i3_fields(x,c('id','stage','frequency','effect','sources','consumer','obligations','contract','guarded'));y<-do.call(sl_e_node,x);if(y$id %in% names(n))sl_e_fail('DUPLICATE_NODE','duplicate graph node');n[[y$id]]<-y}
  e<-list();for(x in edges){sl_i3_fields(x,c('consumer','producer','relation'));y<-do.call(sl_e_edge,x);if(!all(c(y$consumer,y$producer) %in% names(n)))sl_e_fail('DANGLING_EDGE','edge endpoint absent');k<-sl_i3_path(y$consumer,y$producer,y$relation);if(k %in% names(e))sl_e_fail('DUPLICATE_EDGE','duplicate graph edge');e[[k]]<-y}
  sl_i3_canonical(list(schema='SimLang-I3E-graph-v0.1',scope=scope,nodes=n,edges=e,runnable=FALSE))
}
sl_e_analyze <- function(g) {
  # Reconstruct at the public boundary rather than trust caller-mutated lists.
  if(!identical(g$schema,'SimLang-I3E-graph-v0.1')||!identical(g$runnable,FALSE))sl_e_fail('GRAPH_SCHEMA','expected non-runnable graph')
  g<-sl_e_graph(g$scope,unname(g$nodes),unname(g$edges));ids<-names(g$nodes);if(is.null(ids))ids<-character()
  parents<-setNames(rep(list(character()),length(ids)),ids)
  for(e in g$edges)if(e$relation %in% sl_e_ordering){parents[[e$consumer]]<-union(parents[[e$consumer]],e$producer)}
  todo<-ids;order<-character();while(length(todo)) {
    ready<-todo[vapply(todo,function(k)all(parents[[k]] %in% order),logical(1))]
    if(!length(ready))sl_e_fail('COMPUTATIONAL_CYCLE',paste('unorderable remaining nodes',paste(todo,collapse=', ')))
    k<-sort(ready,method='radix')[1L];order<-c(order,k);todo<-setdiff(todo,k)
  }
  ancestors<-list();provenance<-list();frequency<-list();hoist<-list()
  for(k in order){n<-g$nodes[[k]];p<-parents[[k]];a<-sort(unique(as.character(c(p,unlist(ancestors[p],use.names=FALSE)))),method='radix');ancestors[[k]]<-as.list(a)
    src<-sort(unique(as.character(c(unlist(n$sources,use.names=FALSE),unlist(provenance[p],use.names=FALSE)))),method='radix');provenance[[k]]<-as.list(src)
    for(j in p)if(match(g$nodes[[j]]$stage,sl_e_stages)>match(n$stage,sl_e_stages))sl_e_fail('STAGE_ORDER','computational producer declared after consumer stage')
    f<-c(n$frequency,unlist(frequency[p],use.names=FALSE));frequency[[k]]<-sl_e_frequency[max(match(f,sl_e_frequency))]
    closure<-c(k,a);ns<-g$nodes[closure];reasons<-character()
    if(any(vapply(ns,function(x)x$effect!='pure',logical(1))))reasons<-c(reasons,'effect_not_declared_pure')
    if(any(vapply(ns,function(x)x$guarded,logical(1))))reasons<-c(reasons,'guarded_computation')
    if(any(vapply(ns,function(x)length(x$obligations)>0L,logical(1))))reasons<-c(reasons,'validation_obligations_present')
    if(length(src)||any(vapply(ns,function(x)!is.null(x$consumer),logical(1))))reasons<-c(reasons,'information_authorization_required')
    if(any(vapply(ns,function(x)is.null(x$contract),logical(1))))reasons<-c(reasons,'unbound_contract')
    if(any(vapply(ns,function(x)!x$stage %in% c('declaration','scenario'),logical(1))))reasons<-c(reasons,'later_stage')
    if(!frequency[[k]] %in% c('constant','scenario'))reasons<-c(reasons,'not_scenario_invariant')
    # A candidate is not permission to move or merge computations.
    hoist[[k]]<-list(status=if(length(reasons))'withheld'else'candidate_only',frequency=frequency[[k]],reasons=as.list(reasons),authorized=FALSE)
  }
  sl_i3_canonical(list(schema='SimLang-I3E-analysis-v0.1',scope=g$scope,graph=g,order=as.list(order),ancestors=ancestors,provenance=provenance,frequency=frequency,hoisting=hoist,runnable=FALSE))
}
sl_e_check_access <- function(analysis,policy,node) {
  # No access grant is inferred from an edge or an observed/public directive.
  if(!identical(analysis$schema,'SimLang-I3E-analysis-v0.1'))sl_e_fail('GRAPH_SCHEMA','analysis required')
  a<-sl_e_analyze(analysis$graph);if(!identical(a,analysis))sl_e_fail('ANALYSIS_INTEGRITY','analysis differs from reconstructed graph')
  if(!identical(a$scope,sl_key_token(policy$study)))sl_e_fail('POLICY_SCOPE','graph and policy study scope differ')
  if(!node %in% names(a$graph$nodes))sl_e_fail('UNKNOWN_NODE','node absent')
  n<-a$graph$nodes[[node]];src<-a$provenance[[node]]
  if(is.null(n$consumer)||!length(src))return(list(status='unresolved',reason='explicit consumer and nonempty declared provenance required'))
  sl_d_access(policy,n$consumer,sl_d_derive(policy,lapply(src,function(s)sl_d_information(policy,s))))
}
