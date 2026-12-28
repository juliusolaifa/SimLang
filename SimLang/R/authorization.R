# Declared-interface authorization, not a sandbox. All access is deny-by-default.
# Source keys are exact strings scoped by study; consumers are exact registry keys.
sl_d_source <- function(r,study,id,class,truth_bearing=FALSE) {
  study<-sl_d_exact(r,study,'study');class<-sl_d_choice(class,c('public','observed','known_parameter','generator_private','evaluation_only'),'SOURCE_CLASS')
  if(!is.logical(truth_bearing)||length(truth_bearing)!=1L||is.na(truth_bearing))sl_d_fail('SOURCE_CLASS','explicit truth-bearing classification required')
  if(class=='evaluation_only')truth_bearing<-TRUE
  sl_i3_canonical(list(study=study,id=sl_i3_id(id),class=class,truth_bearing=truth_bearing))
}
sl_d_source_token <- function(s) sl_i3_path(sl_key_token(s$study),s$id)
sl_d_consumer <- function(r,study,key,role) {
  study<-sl_d_exact(r,study,'study');role<-sl_d_choice(role,c('generator','method','evaluation'),'CONSUMER_ROLE')
  kinds<-switch(role,generator='generator',method=c('method','operation'),evaluation=c('evaluation','metric'))
  sl_i3_canonical(list(study=study,key=sl_d_exact(r,key,kinds),role=role))
}
sl_d_policy <- function(r,study,sources,consumers) {
  study<-sl_d_exact(r,study,'study');s<-list();c<-list()
  for(x in sources){y<-sl_d_source(r,x$study,x$id,x$class,x$truth_bearing);if(!identical(y$study,sl_i3_canonical(study)))sl_d_fail('POLICY_SCOPE','source belongs to another study');k<-sl_d_source_token(y);if(k %in% names(s))sl_d_fail('DUPLICATE_SOURCE','duplicate source');s[[k]]<-y}
  for(x in consumers){y<-sl_d_consumer(r,x$study,x$key,x$role);if(!identical(y$study,sl_i3_canonical(study)))sl_d_fail('POLICY_SCOPE','consumer belongs to another study');k<-sl_key_token(y$key);if(k %in% names(c))sl_d_fail('DUPLICATE_CONSUMER','duplicate consumer');c[[k]]<-y}
  sl_i3_canonical(list(schema='SimLang-I3D-policy-v0.1',lineage=r$lineage,study=study,sources=s,consumers=c,grants=list()))
}
sl_d_grant_rule <- function(s,c,mode) {
  # Explicit oracle grants can permit a private/evaluation truth to a method;
  # a known parameter is a separate scientific premise, not implicit truth access.
  if(mode=='oracle')return(c$role=='method')
  if(c$role=='method'&&isTRUE(s$truth_bearing))return(FALSE)
  switch(mode,public=s$class=='public',observed=s$class=='observed',known_by_design=s$class=='known_parameter'&&c$role=='method',generator=s$class=='generator_private'&&c$role=='generator',reference=s$class %in% c('evaluation_only','generator_private')&&c$role=='evaluation',FALSE)
}
sl_d_grant <- function(p,source,consumer,mode,reason) {
  source<-sl_i3_id(source);k<-sl_key_token(consumer);mode<-sl_d_choice(mode,c('public','observed','known_by_design','generator','reference','oracle'),'GRANT_MODE');reason<-sl_i3_id(reason)
  if(!source %in% names(p$sources)||!k %in% names(p$consumers))sl_d_fail('UNKNOWN_PRINCIPAL','explicit registered source and consumer required')
  s<-p$sources[[source]];c<-p$consumers[[k]];if(!sl_d_grant_rule(s,c,mode))sl_d_fail('GRANT_DENIED','scientific information regime incompatible with grant')
  key<-sl_i3_path(source,k);if(key %in% names(p$grants))sl_d_fail('DUPLICATE_GRANT','grant already declared; revise policy explicitly')
  p$grants[[key]]<-sl_i3_canonical(list(source=source,consumer=c$key,mode=mode,reason=reason));sl_i3_canonical(p)
}
# Derived references retain all source identities. No automatic release or
# declassification by projection, arithmetic or role/carrier extraction.
sl_d_information <- function(p,source) {
  if(!source %in% names(p$sources))sl_d_fail('UNKNOWN_SOURCE','source absent from policy');sl_i3_canonical(list(study=p$study,lineage=p$lineage,sources=list(source)))
}
sl_d_info_check <- function(p,x) {
  if(!identical(x$study,p$study)||!identical(x$lineage,p$lineage)||!is.list(x$sources)||!length(x$sources)||!all(unlist(x$sources,use.names=FALSE) %in% names(p$sources)))sl_d_fail('INFORMATION_SCOPE','unknown or out-of-scope source');invisible(TRUE)
}
sl_d_derive <- function(p,inputs) {
  if(!is.list(inputs)||!length(inputs))sl_d_fail('DERIVATION','nonempty declared input provenance required');for(x in inputs)sl_d_info_check(p,x)
  sl_i3_canonical(list(study=p$study,lineage=p$lineage,sources=as.list(sort(unique(unlist(lapply(inputs,function(x)x$sources),use.names=FALSE)),method='radix'))))
}
sl_d_access <- function(p,consumer,information) {
  sl_d_info_check(p,information);k<-sl_key_token(consumer);if(!k %in% names(p$consumers))sl_d_fail('UNKNOWN_PRINCIPAL','unknown consumer')
  required<-lapply(information$sources,function(s){g<-p$grants[[sl_i3_path(s,k)]];if(is.null(g))return(list(source=s,status='denied',mode=NULL));if(!sl_d_grant_rule(p$sources[[s]],p$consumers[[k]],g$mode))sl_d_fail('POLICY_INTEGRITY','invalid grant');list(source=s,status='authorized',mode=g$mode)})
  allowed<-all(vapply(required,function(g)g$status=='authorized',logical(1)))
  sl_i3_canonical(list(status=if(allowed)'authorized'else'denied',requirements=required,oracle=any(vapply(required,function(g)identical(g$mode,'oracle'),logical(1))),consumer=sl_key_check(consumer),information=information))
}
# Bridge for *ordinary* I3C mathematical bindings. A binding is a static premise;
# scientific role erasure must never be implicit. No external code sandbox.
sl_d_authorized_binding <- function(p,consumer,information,type,value=NULL) {
  a<-sl_d_access(p,consumer,information);if(a$status!='authorized')sl_d_fail('UNAUTHORIZED_INFORMATION','not all originating sources granted to consumer')
  list(binding=sl_d_plain_binding(type,value,TRUE,do.call(sl_i3_path,c(list('I3D',sl_key_token(consumer)),information$sources))),access=a)
}
