# Static expression typing. The only value inspection is exact literal/domain
# evidence and a bounded rational comparison; never invokes a backend.
sl_c_dim <- function(n=NULL,expression=NULL) list(expression=expression,dependencies=list(),positive=FALSE,status=if(is.null(n))'unresolved' else 'satisfied',value=if(is.null(n))NULL else as.integer(n))
sl_c_type <- function(domain='Real',dimensions=list()) sl_i3_canonical(list(kind=if(length(dimensions))'array' else 'scalar',carrier=if(length(dimensions))'array' else 'scalar',domain=domain,dimensions=dimensions))
sl_c_seq <- function(element,count) list(kind='sequence',carrier='sequence',domain='Sequence',element=element,count=count)
sl_c_unknown <- function(reason) list(kind='unresolved',carrier='unresolved',domain='Unresolved',reason=reason)
sl_c_binding <- function(type,value=NULL,authorized=FALSE,capability=NULL) {
  if(!is.logical(authorized)||length(authorized)!=1L||is.na(authorized))sl_c_fail('AUTHORIZATION','explicit authorization required')
  if(!is.null(capability))capability<-sl_i3_id(capability)
  # A typed binding is a caller-supplied static premise, not a validated scientific port.
  if(!is.null(value)&&sl_b_membership(type,value)$status=='violated')sl_c_fail('BINDING_DOMAIN','binding violates declared carrier')
  list(type=type,value=value,authorized=authorized,capability=capability)
}
sl_c_numeric <- function(t) t$kind %in% c('scalar','array') && t$domain %in% c(setdiff(sl_b_domains,'Boolean'),'PSD','PD','Symmetric','Simplex')
sl_c_scalar_numeric <- function(t) sl_c_numeric(t)&&t$kind=='scalar'
sl_c_bool <- function(t) identical(t$kind,'scalar')&&identical(t$domain,'Boolean')
sl_c_implies <- function(a,b) {
  if(identical(a,b))return(TRUE)
  b %in% switch(a,PositiveInteger=c('Natural','Integer','PositiveReal','NonnegativeReal','Rational','Real'),Natural=c('Integer','NonnegativeReal','Rational','Real'),Integer=c('Rational','Real'),PositiveReal=c('NonnegativeReal','Real'),NonnegativeReal='Real',Probability=c('NonnegativeReal','Real'),Rational='Real',PD=c('PSD','Symmetric','Real'),PSD=c('Symmetric','Real'),Symmetric='Real',Simplex='Real',character())
}
sl_c_element <- function(t) if(t$domain %in% c('PSD','PD','Symmetric'))'Real' else if(t$domain=='Simplex')'Probability' else t$domain
sl_c_rat <- function(v) if(is.list(v)&&identical(v$kind,'decimal'))sl_b_decimal_rat(v$exact)else NULL
sl_c_infer <- function(ast,env=list(),catalog=sl_c_catalog(),dimensions=list()) {
  if(!is.list(env)||(length(env)&&is.null(names(env)))||anyDuplicated(names(env)))sl_c_fail('ENV','unique named environment required')
  obligations<-list();capabilities<-character();used<-list();scope<-list();bindings<-list()
  issue<-function(code,status,at,guards,details=list()) {
    obligations[[length(obligations)+1L]]<<-list(code=code,status=status,span=at$span,guards=guards,details=details)
  }
  record<-function(c,before=NULL){
    k<-sl_i3_path(c$form,c$id)
    entry<-list(form=c$form,id=c$id,revision=c$revision)
    if(is.null(before))used[[k]]<<-entry
    else {
      # Typed selection follows child inference. Keep the existing call-first
      # inventory order, including the identity of inherited collection mean.
      before[[k]]<-entry
      used<<-c(before,used[setdiff(names(used),names(before))])
    }
    c
  }
  use<-function(form,id)record(sl_c_lookup(catalog,form,id))
  result<-function(type,value=NULL,call=NULL)list(type=type,value=value,call=call)
  numeric_req<-function(x,scalar=FALSE) {if(!(if(scalar)sl_c_scalar_numeric(x$type)else sl_c_numeric(x$type)))sl_c_fail('NUMERIC_TYPE','numeric carrier required')}
  bool_req<-function(x)if(!sl_c_bool(x$type))sl_c_fail('BOOLEAN_TYPE','scalar Boolean required')
  eqdim<-function(a,b,at,g) {
    if(a$status=='satisfied'&&b$status=='satisfied') {if(a$value!=b$value)sl_c_fail('SHAPE','incompatible dimensions');return(invisible(NULL))}
    issue('DIMENSION_EQUAL','unresolved',at,g,list(left=a,right=b))
  }
  same_shape<-function(a,b,at,g) {if(length(a)!=length(b))sl_c_fail('SHAPE','different ranks');for(j in seq_along(a))eqdim(a[[j]],b[[j]],at,g)}
  dims<-function(a,b,at,g) {if(!length(a))return(b);if(!length(b))return(a);same_shape(a,b,at,g);a}
  # Exact evidence is assessed first; type-based proof is conditional on the input premise.
  need<-function(x,d,at,g) {
    numeric_req(x,TRUE);s<-if(!is.null(x$value))sl_b_scalar_check(d,x$value)$status else if(sl_c_implies(x$type$domain,d))'satisfied' else 'unresolved'
    issue(paste0('DOMAIN_',d),s,at,g,list(required=d,basis=if(!is.null(x$value))'exact_operand'else if(s=='satisfied')'declared_type_premise'else'none'));invisible(s)
  }
  nonzero<-function(x,at,g) {
    s<-if(!is.null(x$value)&&!is.null(x$value$exact)) {if(x$value$exact$sign==0L)'violated' else 'satisfied'} else if(x$type$domain %in% c('PositiveReal','PositiveInteger'))'satisfied' else 'unresolved'
    issue('NONZERO',s,at,g)
  }
  power<-function(a,b,at,g) {
    numeric_req(a);numeric_req(b);d<-dims(a$type$dimensions,b$type$dimensions,at,g)
    av<-if(is.null(a$value))NULL else a$value$exact; bv<-if(is.null(b$value))NULL else b$value$exact
    bi<-!is.null(bv)&&(bv$sign==0L||bv$exponent>=0L);even<-bi&&(bv$sign==0L||bv$exponent>0L||as.integer(substr(bv$digits,nchar(bv$digits),nchar(bv$digits)))%%2L==0L)
    positive<-(!is.null(av)&&av$sign>0L)||sl_c_implies(a$type$domain,'PositiveReal')
    # A positive base suffices; integer positive exponent is defined even at zero.
    s<-if(positive||(bi&&bv$sign>0L))'satisfied' else if(!is.null(av)&&!is.null(bv)) {if((av$sign==0L&&bv$sign<=0L)||(av$sign<0L&&!bi))'violated' else 'satisfied'} else if(bi&&bv$sign!=0L&&!is.null(av)&&av$sign!=0L)'satisfied' else 'unresolved'
    issue('REAL_POWER_DOMAIN',s,at,g)
    result(sl_c_type(if(positive)'PositiveReal' else if(even)'NonnegativeReal' else 'Real',d))
  }
  binary<-function(op,a,b,at,g) {
    c<-use('binary',op);ta<-a$type;tb<-b$type;da<-ta$dimensions;db<-tb$dimensions
    if(c$rule=='comparison') {if(sl_c_bool(ta)&&sl_c_bool(tb)&&op %in% c('==','!='))return(result(sl_c_type('Boolean')));numeric_req(a,TRUE);numeric_req(b,TRUE);return(result(sl_c_type('Boolean')))}
    numeric_req(a);numeric_req(b)
    if(op=='@') {
      na<-length(da);nb<-length(db);if(!na %in% 1:2||!nb %in% 1:2)sl_c_fail('MATMUL_RANK','matrix product needs vectors or matrices')
      eqdim(da[[na]],db[[1L]],at,g)
      return(result(sl_c_type('Real',c(if(na==2L)da[1L]else list(),if(nb==2L)db[2L]else list()))))
    }
    if(op=='^')return(power(a,b,at,g))
    d<-dims(da,db,at,g);dom<-'Real'
    if(op=='/')nonzero(b,at,g)
    if(op %in% c('+','-')&&length(da)==2L&&length(db)==2L&&sl_c_implies(ta$domain,'Symmetric')&&sl_c_implies(tb$domain,'Symmetric')) {
      dom<-'Symmetric';if(op=='+'&&sl_c_implies(ta$domain,'PSD')&&sl_c_implies(tb$domain,'PSD'))dom<-if('PD' %in% c(ta$domain,tb$domain))'PD' else 'PSD'
    } else if(op %in% c('+','*')&&sl_c_implies(ta$domain,'NonnegativeReal')&&sl_c_implies(tb$domain,'NonnegativeReal'))dom<-if(sl_c_implies(ta$domain,'PositiveReal')&&sl_c_implies(tb$domain,'PositiveReal'))'PositiveReal' else 'NonnegativeReal'
    result(sl_c_type(dom,d))
  }
  assign_args<-function(args,pars) {
    out<-setNames(vector('list',length(pars)),pars);j<-1L
    for(a in args) {k<-if(is.null(a$name)){if(j>length(pars))sl_c_fail('ARITY','too many arguments');p<-pars[j];j<-j+1L;p}else a$name
      if(!k %in% pars||!is.null(out[[k]]))sl_c_fail('ARGUMENT','unknown or duplicate argument');out[[k]]<-a$expression}
    if(any(vapply(out,is.null,logical(1))))sl_c_fail('ARITY','missing required argument');out
  }
  infer<-function(x,e,g=list()) {
    x<-sl_b_ungroup(x);tag<-x$tag
    if(tag=='number') {v<-sl_b_scalar(x$value);z<-v$exact;d<-if(is.null(z))'Real' else if(z$sign==0L)'Natural' else if(z$exponent>=0L)if(z$sign>0L)'PositiveInteger'else'Integer' else if(z$sign>0L)'PositiveReal'else'Rational';return(result(sl_c_type(d),v))}
    if(tag=='boolean')return(result(sl_c_type('Boolean'),sl_b_scalar(x$value)))
    if(tag=='string')return(result(list(kind='scalar',carrier='text',domain='Text',dimensions=list())))
    if(tag=='name') {n<-x$name;if(!n %in% names(e))sl_c_fail('UNBOUND_NAME',paste('unbound',n));b<-e[[n]];if(!isTRUE(b$authorized))sl_c_fail('UNAUTHORIZED_NAME',paste('unauthorized',n));if(!is.null(b$capability))capabilities<<-union(capabilities,b$capability);if(!is.null(b$value)){m<-sl_b_membership(b$type,b$value);issue('BINDING_MEMBERSHIP',m$status,x,g)};return(result(b$type,b$value))}
    if(tag=='unary') {a<-infer(x$operand,e,g);op<-x$operator;use('unary',op);if(op=='not'){bool_req(a);return(result(sl_c_type('Boolean')))};numeric_req(a);if(op=='+')return(a)
      v<-a$value;if(!is.null(v)&&identical(v$kind,'decimal')){s<-v$literal;v<-sl_b_scalar(if(startsWith(s,'-'))substring(s,2L)else paste0('-',sub('^\\+','',s)))}else v<-NULL
      return(result(sl_c_type('Real',a$type$dimensions),v))}
    if(tag=='binary') {a<-infer(x$left,e,g);op<-x$operator
      if(op %in% c('and','or')) {use('binary',op);bool_req(a);gg<-c(g,list(list(guard=sl_ast_payload(x$left),when=op=='and')));b<-infer(x$right,e,gg);bool_req(b);return(result(sl_c_type('Boolean')))}
      b<-infer(x$right,e,g);return(binary(op,a,b,x,g))}
    if(tag=='superscript_power') {use('binary','^');return(power(infer(x$base,e,g),result(sl_c_type('Integer'),sl_b_scalar(x$exponent)),x,g))}
    if(tag=='sequence') {a<-lapply(x$items,infer,e=e,g=g);if(!length(a))return(result(sl_c_seq(sl_c_unknown('empty sequence element context'),0L)))
      types<-lapply(a,function(z)z$type);t<-types[[1L]];if(all(vapply(types,sl_c_scalar_numeric,logical(1))))t<-sl_c_type('Real') else if(!all(vapply(types,function(z)identical(z,t),logical(1))))sl_c_fail('SEQUENCE_TYPE','no admitted common element type')
      return(result(sl_c_seq(t,as.integer(length(a)))))}
    if(tag=='index') {use('postfix','index');a<-infer(x$object,e,g);t<-a$type
      if(t$kind=='sequence') {if(length(x$selectors)!=1L)sl_c_fail('INDEX_RANK','sequence selector count');ds<-list(sl_c_dim(t$count));el<-t$element} else if(t$kind=='array'){ds<-t$dimensions;el<-sl_c_type(sl_c_element(t))}else sl_c_fail('INDEX_TYPE','array or sequence required')
      if(length(ds)!=length(x$selectors))sl_c_fail('INDEX_RANK','one selector per axis')
      keep<-list();for(j in seq_along(ds)) {i<-x$selectors[[j]];if(i$tag=='all'){keep<-c(keep,list(ds[[j]]));next};b<-infer(i,e,g);s<-need(b,'PositiveInteger',i,g);r<-sl_c_rat(b$value);status<-if(s=='violated')'violated' else if(!is.null(r)&&ds[[j]]$status=='satisfied')if(r[2]==1&&r[1]>=1&&r[1]<=ds[[j]]$value)'satisfied'else'violated' else 'unresolved';issue('INDEX_BOUNDS',status,i,g,list(axis=as.integer(j)))}
      return(result(if(!length(keep))el else if(t$kind=='sequence')t else sl_c_type(el$domain,keep)))}
    if(tag!='call')sl_c_fail('UNSUPPORTED_EXPRESSION',paste('no admitted expression contract for',tag))
    cal<-sl_b_ungroup(x$callee);if(!cal$tag %in% c('name','math_callable'))sl_c_fail('UNKNOWN_OPERATION','external/domain calls require separate contract')
    id<-cal$name;an<-vapply(x$arguments,function(a)if(is.null(a$name))''else a$name,character(1));binder<-'over' %in% an
    candidates<-if(!binder)sl_c2_rc2s_named(catalog,id)else NULL
    before<-if(length(candidates))used else NULL
    c<-if(length(candidates))candidates[[1L]]else use(if(binder)'binder'else'call',id)
    if(length(candidates)&&id %in% names(e))sl_c_fail('CALLABLE_BINDING','registered callable cannot be replaced by a value')
    args<-assign_args(x$arguments,unlist(c$parameters,use.names=FALSE))
    if(binder) {
      n<-sl_b_ungroup(args$over);if(n$tag!='name')sl_c_fail('BINDER_NAME','binder must be name');n<-n$name
      islaw<-id %in% c('expectation','probability');dom<-if(islaw)args$law else args$domain
      # No own-bound-name references in the domain in the initial profile.
      if(n %in% sl_b_dim_names(dom))sl_c_fail('BINDER_DOMAIN','domain refers to its bound name')
      d<-sl_b_ungroup(dom)
      if(d$tag=='domain'&&!islaw)elt<-sl_c_type(d$value) else {a<-infer(dom,e,g);if(islaw&&a$type$kind=='distribution')elt<-a$type$sample else if(!islaw&&a$type$kind %in% c('sequence','set'))elt<-a$type$element else sl_c_fail('BINDER_DOMAIN','law or explicit domain required')}
      ee<-e;ee[[n]]<-sl_c_binding(elt,authorized=TRUE);bindings[[length(bindings)+1L]]<<-list(name=n,span=x$span,type=elt)
      # Obligations in a body are per-bound-element, not unconditional.
      body<-infer(args$body,ee,c(g,list(list(binder=n,domain=sl_ast_payload(dom)))))
      if(id=='probability'){bool_req(body);t<-sl_c_type('Probability')}else{numeric_req(body,TRUE);t<-if(id %in% c('argmin','argmax'))list(kind='set',carrier='set',domain='Set',element=elt)else sl_c_type('Real')}
      issue('BINDER_MATHEMATICAL_REQUIREMENTS','unresolved',x,g,list(operation=id));return(result(t))
    }
    # Type-check arguments in source order, then bind them to the signature.
    vals<-lapply(x$arguments,function(a)infer(a$expression,e,g));a<-setNames(vector('list',length(args)),names(args));j<-1L
    for(i in seq_along(vals)){k<-x$arguments[[i]]$name;if(is.null(k)){k<-names(a)[j];j<-j+1L};a[[k]]<-vals[[i]]}
    z<-a[[1L]];t<-z$type
    if(length(candidates)){
      if(id=='mean'&&t$kind!='distribution')c<-sl_c_lookup(catalog,'call','mean')
      if(id=='variance') {
        selected<-if(t$kind=='distribution')'population_variance'else'sample_variance'
        c<-candidates[[sl_i3_path('call',selected)]]
      }
      c<-record(c,before)
    }
    rule<-c$rule
    if(rule=='rc2s'){
      m<-c$metadata;op<-m$operation;out<-NULL
      if(op=='sample_variance'){
        if(!sl_c_numeric(t)||length(t$dimensions)!=1L)
          sl_c_fail('SAMPLE_VARIANCE_SHAPE','numeric vector required')
        d<-t$dimensions[[1L]]
        status<-if(d$status!='satisfied')'unresolved'else if(d$value<2L)'violated'else'satisfied'
        issue('SAMPLE_VARIANCE_COUNT',status,x,g,list(minimum=2L))
      }else if(op=='solve'){
        b<-a$b$type
        if(!sl_c_numeric(t)||length(t$dimensions)!=2L||
           !sl_c_numeric(b)||length(b$dimensions)!=1L)
          sl_c_fail('LINEAR_SHAPE','square matrix and vector right-hand side required')
        eqdim(t$dimensions[[1L]],t$dimensions[[2L]],x,g)
        eqdim(t$dimensions[[1L]],b$dimensions[[1L]],x,g)
        issue('NONSINGULAR',if(t$domain=='PD')'satisfied'else'unresolved',x,g)
        out<-sl_c_type('Real',t$dimensions[1L])
      }else{
        if(t$kind!='distribution'||!identical(t$revision,'r1')||
           !t$law %in% unlist(m$laws,use.names=FALSE)||
           (t$law!='MVNormal'&&!sl_c_scalar_numeric(t$sample)))
          sl_c_fail('LAW_CALL_SCOPE',paste('registered law required for',id))
        if(op %in% c('density','mass','cdf')){
          q<-a$x$type
          if(t$law=='MVNormal'){
            if(!sl_c_numeric(q)||length(q$dimensions)!=1L)
              sl_c_fail('QUERY_SHAPE','real vector query required')
            eqdim(t$sample$dimensions[[1L]],q$dimensions[[1L]],x,g)
            issue('DENSITY_PD','unresolved',x,g)
          }else numeric_req(a$x,TRUE)
        }
        if(t$law=='StudentT'&&op %in% c('mean','variance'))
          issue('FINITE_LAW_MOMENT','unresolved',x,g,list(df_strictly_above=if(op=='mean')1L else 2L))
        if(op=='mean')out<-sl_c_type('Real',t$sample$dimensions)
        if(op=='covariance')out<-sl_c_type('Real',rep(t$sample$dimensions,2L))
      }
      if(is.null(out))out<-sl_c_type(m$result)
      return(result(out,call=list(form=c$form,id=c$id,revision=c$revision)))
    }
    # W1C1 opt-in rules; inherited default catalog does not contain these signatures.
    if(rule=='w1c_sample_sd') {
      numeric_req(z)
      if(t$kind!='array'||length(t$dimensions)!=1L)sl_c_fail('SD_SHAPE','numeric vector required')
      d<-t$dimensions[[1L]]
      issue('SD_MINIMUM_COUNT',if(d$status!='satisfied'||is.null(d$value))'unresolved'else if(d$value>=2L)'satisfied'else'violated',x,g,list(minimum=2L))
      return(result(sl_c_type('NonnegativeReal')))
    }
    if(rule=='w1c_quantile') {
      if(!identical(t$kind,'distribution'))sl_c_fail('QUANTILE_LAW','distribution descriptor required')
      rc2<-isTRUE(attr(catalog,'rc2'))
      if(!rc2&&(!t$law %in% c('Normal','StudentT')||!identical(t$revision,'r1')||!identical(t$sample,sl_c_type('Real'))||!identical(t$support,'real_line')))sl_c_fail('QUANTILE_PROFILE','law outside initial scalar quantile profile')
      if(rc2&&(!t$law %in% names(sl_rc2_sampler_profiles())||!sl_c_scalar_numeric(t$sample)))sl_c_fail('QUANTILE_PROFILE','registered ordered scalar law required')
      prob<-a[[2L]];numeric_req(prob,TRUE)
      need(prob,'Probability',x,g)
      # Endpoints belong to the mathematical extended-real quantile problem,
      # but are outside this initial finite-real result profile.
      zz<-if(is.null(prob$value))NULL else prob$value$exact
      s<-if(is.null(zz))'unresolved'else if(sl_b_scalar_check('Probability',prob$value)$status!='satisfied'||zz$sign==0L||(zz$digits=='1'&&zz$exponent==0L))'violated'else'satisfied'
      issue('QUANTILE_INTERIOR_PROBABILITY',s,x,g,list(profile='finite_real'))
      return(result(sl_c_type('Real')))
    }
    if(rule=='w1c_interval') {
      numeric_req(z,TRUE);numeric_req(a[[2L]],TRUE)
      lo<-sl_c_rat(z$value);hi<-sl_c_rat(a[[2L]]$value)
      # Bounded rational operands are <= 2^25; cross products <= 2^50,
      # hence exact in binary64. Otherwise retain the ordering obligation.
      issue('INTERVAL_ORDER',if(is.null(lo)||is.null(hi))'unresolved'else if(lo[1]*hi[2]<=hi[1]*lo[2])'satisfied'else'violated',x,g)
      return(result(sl_d_set_type(sl_c_type('Real'))))
    }
    if(rule=='distribution') {
      for(j in seq_along(a)) {v<-a[[j]];d<-c$domains[[j]]
        if(d=='RealVector'||d=='NonnegativeVector'){numeric_req(v);if(length(v$type$dimensions)!=1L)sl_c_fail('LAW_SHAPE','vector parameter required');if(d=='NonnegativeVector')issue('NONNEGATIVE_VECTOR',if(sl_c_implies(v$type$domain,'NonnegativeReal'))'satisfied'else'unresolved',x,g)} else if(d=='PSDMatrix'){numeric_req(v);dd<-v$type$dimensions;if(length(dd)!=2L)sl_c_fail('LAW_SHAPE','covariance matrix required');eqdim(dd[[1]],dd[[2]],x,g);issue('PSD_MEMBERSHIP',if(sl_c_implies(v$type$domain,'PSD'))'satisfied'else'unresolved',x,g)} else if(d=='AdmittedCarrier'){if(!v$type$kind %in% c('scalar','array','sequence','set'))sl_c_fail('LAW_CARRIER','unsupported point mass carrier');issue('POINT_MASS_CARRIER','unresolved',x,g)}else need(v,d,x,g)
      }
      if(id=='MVNormal')eqdim(a[[1]]$type$dimensions[[1]],a[[2]]$type$dimensions[[1]],x,g)
      if(id=='Uniform'){u<-sl_c_rat(a[[1]]$value);v<-sl_c_rat(a[[2]]$value);issue('ORDERED_ENDPOINTS',if(is.null(u)||is.null(v))'unresolved'else if(u[1]*v[2]<v[1]*u[2])'satisfied'else'violated',x,g)}
      sample<-switch(c$metadata$sample,row_shape=sl_c_type('Real',a[[2L]]$type$dimensions),mean_shape=sl_c_type('Real',t$dimensions),natural_vector=sl_c_type('Natural',t$dimensions),input_carrier=t,sl_c_type(c$metadata$sample))
      return(result(list(kind='distribution',carrier='descriptor',domain='Distribution',law=id,revision=c$revision,sample=sample,parameters=lapply(args,sl_ast_payload),support=c$metadata$support,dependence=c$metadata$dependence)))
    }
    if(rule=='unary_numeric'){numeric_req(z);if(id %in% c('sqrt','log')){d<-if(id=='sqrt')'NonnegativeReal'else'PositiveReal';if(t$kind=='scalar')need(z,d,x,g)else issue(paste0('ELEMENTWISE_',d),if(sl_c_implies(t$domain,d))'satisfied'else'unresolved',x,g)};return(result(sl_c_type(if(id=='exp')'PositiveReal'else if(id %in% c('sqrt','abs'))'NonnegativeReal'else'Real',t$dimensions)))}
    if(rule=='reduction'){if(t$kind=='sequence'){if(!sl_c_scalar_numeric(t$element))sl_c_fail('NUMERIC_TYPE','numeric sequence required');nn<-t$count}else{numeric_req(z);if(t$kind!='array')sl_c_fail('REDUCTION_TYPE','collection required');nn<-if(all(vapply(t$dimensions,function(d)d$status=='satisfied',logical(1))))prod(vapply(t$dimensions,function(d)d$value,integer(1)))else NULL};if(id=='mean')issue('NONEMPTY',if(is.null(nn))'unresolved'else if(nn==0)'violated'else'satisfied',x,g);return(result(sl_c_type('Real')))}
    if(rule=='repeat_blocks'){
      need(z,'PositiveInteger',x,g)
      for(v in a[2:3])need(v,'Real',x,g)
      extent<-args[[1L]]
      deps<-sl_b_dim_names(extent)
      d<-if(all(deps %in% names(dimensions)))sl_b_dimension(extent,dimensions,TRUE)else sl_c_dim(expression=sl_ast_payload(extent))
      if(d$status=='satisfied'&&d$value%%2L!=0L)sl_c_fail('BLOCK_EXTENT','even block extent required')
      if(d$status=='satisfied')d<-sl_c_dim(d$value)
      return(result(sl_c_type('Real',list(d))))
    }
    if(rule %in% c('zero','identity')){
      positive <- rule=='identity'
      s <- need(z,if(positive)'PositiveInteger'else'Natural',x,g)
      a <- args[[1L]]
      deps <- sl_b_dim_names(a)
      b <- if(length(deps)&&all(deps %in% names(dimensions)))sl_b_dimension(a,dimensions,positive)else NULL
      r <- sl_c_rat(z$value)
      d <- if(!is.null(b)&&b$status=='satisfied')sl_c_dim(b$value)else
        if(s=='satisfied'&&!is.null(r)&&r[2]==1&&r[1]>=0)sl_c_dim(r[1])else
          sl_c_dim(expression=sl_ast_payload(a))
      return(result(sl_c_type('Real',if(positive)list(d,d)else list(d))))
    }
    if(rule=='vector'){if(t$kind!='sequence'||!sl_c_scalar_numeric(t$element))sl_c_fail('CONSTRUCTION','numeric sequence required');return(result(sl_c_type('Real',list(sl_c_dim(t$count)))))}
    if(rule=='matrix'){if(t$kind!='sequence'||t$element$kind!='sequence'||!sl_c_scalar_numeric(t$element$element))sl_c_fail('CONSTRUCTION','rectangular numeric rows required');return(result(sl_c_type('Real',list(sl_c_dim(t$count),sl_c_dim(t$element$count)))))}
    if(rule=='indices'){if(t$kind=='sequence')nn<-t$count else if(t$kind=='array'&&length(t$dimensions)==1L)nn<-t$dimensions[[1]]$value else sl_c_fail('INDEX_TYPE','vector or sequence required');return(result(sl_c_seq(sl_c_type('PositiveInteger'),nn)))}
    numeric_req(z);dd<-t$dimensions
    if(rule=='norm'){if(length(dd)!=1L)sl_c_fail('NORM_CONVENTION','only vector norm admitted');return(result(sl_c_type('NonnegativeReal')))}
    if(length(dd)!=2L)sl_c_fail('MATRIX_TYPE','matrix required')
    if(rule=='transpose')return(result(sl_c_type(t$domain,rev(dd))))
    eqdim(dd[[1]],dd[[2]],x,g);if(rule=='inverse'){issue('NONSINGULAR',if(t$domain=='PD')'satisfied'else'unresolved',x,g);return(result(sl_c_type(if(t$domain=='PD')'PD'else if(sl_c_implies(t$domain,'Symmetric'))'Symmetric'else'Real',dd)))}
    result(sl_c_type('Real'))
  }
  z<-infer(ast,env)
  contract<-list(schema='SimLang-I3C-expression-v0.1',syntax=sl_ast_payload(ast),type=z$type,capabilities=as.list(sort(capabilities,method='radix')),operations=unname(used),binders=bindings,obligations=obligations,runnable=FALSE,status='static_contract_candidate')
  if(!is.null(z$call))contract$resolved_call<-z$call
  sl_i3_canonical(contract)
}

# Only verified fixed scalar premises enter the separate extent environment.
sl_c_resolve_extents_local <- function(t,dimensions) {
    if(!identical(t$kind,"array"))return(t)
    t$dimensions <- lapply(t$dimensions,function(d){
        if(d$status=="satisfied"||is.null(d$expression))return(d)
        deps <- sl_b_dim_names(d$expression)
        if(!all(deps %in% names(dimensions)))return(d)
        resolved <- sl_b_dimension(d$expression,dimensions,isTRUE(d$positive))
        if(resolved$status=="satisfied")sl_c_dim(resolved$value)else d
    })
    sl_i3_canonical(t)
}
