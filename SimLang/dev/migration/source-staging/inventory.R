sl_i3d_inventory <- function(ast,namespace,revision) {
  idx<-sl_i3a_index(ast,namespace,revision);annotations<-list();directives<-list()
  walk<-function(x,scope=NULL) {
    if(!is.list(x))return(invisible(NULL))
    if(identical(x$tag,'study_declaration'))scope<-sl_i3_path(namespace,'study',x$name)
    if(!is.null(x$tag)&&!is.null(x$type)) {
      t<-sl_b_type(x$type,inventory=TRUE)
      if(t$kind=='role_pending') {
        ref<-sl_b_ungroup(x$type)$arguments[[1L]]$expression;k<-NULL;status<-'deferred_target_resolution'
        if(!is.null(scope)&&ref$tag %in% c('name','target_identity')) {
          a<-sl_alias(scope,ref$name,sl_key('target','placeholder','0'));ix<-which(vapply(idx$authoring_aliases,sl_alias_token,character(1))==sl_alias_token(a));if(length(ix)==1L){k<-idx$authoring_aliases[[ix]]$key;status<-'nominal_reference_only'}
        }
        annotations[[length(annotations)+1L]]<<-list(name=x$name,role=t$domain,target_syntax=sl_ast_payload(ref),nominal_key=k,status=status,span=x$type$span,qualifiers='unelaborated',carrier='unelaborated')
      }
    }
    if(identical(x$tag,'public')||identical(x$tag,'observe'))directives[[length(directives)+1L]]<<-list(kind=x$tag,names=x$names,scope=scope,span=x$span,status='syntax_only_not_a_grant')
    for(y in x)if(is.list(y))walk(y,scope);invisible(NULL)
  }
  walk(ast$tree);sl_i3_canonical(list(schema='SimLang-I3D-inventory-v0.1',status='unelaborated',runnable=FALSE,annotations=annotations,directives=directives,pending=list('target_context_and_class','role_qualifiers','information_dataflow','scientific_admission')))
}
