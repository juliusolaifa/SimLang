# I4E integration variant of frozen I4D evaluator. Original I4D file remains unchanged.
sl_e4_statistical <- function(text,profile,env,store,id,ast,rc2=FALSE,dimensions=list(),covariance_source=NULL){
  static<-NULL;records<-list();proof<-NULL;exact<-FALSE
  fail<-function(code,msg)sl_d4_fail(code,msg)
  unavailable<-function(t,code,msg)sl_a4_unavailable(t,code,sl_a4_provenance(id,'statistical_operation'),msg)
  # Preserve the complete failed operand record, including reasons and origin.
  propagate<-function(t,r){if(r$status=='Diagnostic')return(r$outcome);o<-unavailable(t,'OPERAND_UNAVAILABLE','required operand unavailable');o$reasons<-r$outcome$reasons;sl_i3_canonical(o)}
  subeval<-function(x,e=env,v=store){r<-sl_e4_core(text,profile,e,v,id,x,rc2=rc2,dimensions=dimensions);records[[length(records)+1L]]<<-r;r}
  scalar<-function(r)sl_c4_items(r$outcome)[[1L]]
  prim<-function(op,a,b)sl_c4_primitive('binary',op,list(a$value,b$value),c(a$exact,b$exact))
  val<-function(t,z){if(!is.null(z$code))return(unavailable(t,z$code,'numerical binder operation'));exact<<-isTRUE(z$exact);o<-sl_a4_realize(t,list(z$value),'native',id);if(o$status=='Available')o$provenance$origin<-'statistical_operation';sl_i3_canonical(o)}
  law<-function(x){x<-sl_b_ungroup(x);st<-sl_c_infer(x,env,if(rc2)sl_rc2_catalog_local()else sl_c_catalog(),dimensions);t<-st$type
    if(x$tag=='name'){r<-subeval(x);if(r$status!='Available')return(propagate(t,r));sl_d4_req(t$kind=='distribution'&&identical(r$outcome$payload$kind,'law_descriptor')&&(if(rc2)!is.null(r$outcome$payload$rc2)else sl_d4_exact(r)),'UNRESOLVED_PARAMETER','law binding evidence required');proof<<-'replayed_law_descriptor';exact<<-sl_d4_exact(r);return(r$outcome)}
    if(rc2&&is.null(covariance_source)&&identical(t$law,"MVNormal"))
      covariance_source<-sl_rc2_covariance_source_local(x,list(),list())
    sl_c2_law_descriptor(x,t,subeval,propagate,unavailable,function(e=TRUE){proof<<-if(e)'exact_on_represented_inputs_parameter_checks'else 'represented_approximate_parameter_checks';exact<<-e},id,rc2=rc2,covariance_source=covariance_source)
  }
  main<-function(){sl_i3_id(id);sl_i3_text(text);sl_b4_map(env);sl_b4_map(store)
    for(b in env){sl_i3_fields(b,c('type','value','authorized','capability'));sl_e4_type(b$type);sl_d4_req(is.null(b$value),'STATIC_VALUE','no caller supplied value premise');sl_c_binding(b$type,authorized=b$authorized,capability=b$capability)}
    sl_d4_req(all(names(store)%in%names(env)),'STORE','undeclared slot')
    ast<-sl_b_ungroup(ast);static<<-sl_c_infer(ast,env,if(rc2)sl_rc2_catalog_local()else sl_c_catalog(),dimensions);t<-static$type
    if(t$kind=='distribution')return(law(ast))
    iscall<-ast$tag=='call';op<-if(iscall)sl_b_ungroup(ast$callee)$name else ''
    binder<-iscall&&any(vapply(ast$arguments,function(a)identical(a$name,'over'),logical(1)))
    indices<-function(x){x<-sl_b_ungroup(x);if(x$tag=='name'){r<-subeval(x);if(r$status!='Available')return(list(error=r));sl_d4_req(identical(r$outcome$payload$kind,'index_sequence')&&sl_d4_exact(r),'UNSUPPORTED_BINDER','replayed index sequence required');return(list(values=r$outcome$payload$values))};sl_d4_req(x$tag=='call'&&identical(sl_b_ungroup(x$callee)$name,'indices'),'UNSUPPORTED_BINDER','only indices(vector) supported');a<-sl_d4_args(x,sl_c_lookup(sl_c_catalog(),'call','indices'));r<-subeval(a$x);if(r$status!='Available')return(list(error=r));sl_c2_index_values(r$outcome$type)}
    if(iscall&&!binder&&op=='indices'){
      q<-indices(ast);if(!is.null(q$error))return(propagate(t,q$error));proof<<-'finite_index_sequence';exact<<-TRUE
      return(sl_a4_available(t,list(kind='index_sequence',values=q$values),sl_a4_provenance(id,'index_sequence')))
    }
    if(rc2&&iscall&&op=='sd'){
      a<-subeval(ast$arguments[[1L]]$expression)
      if(a$status!='Available')return(propagate(t,a))
      x<-sl_c4_values(a$outcome)
      if(length(x)<2L)fail('MATHEMATICAL_DOMAIN','sample SD requires at least two values')
      if(length(x)>4096L)return(unavailable(t,'REDUCTION_RESOURCE','sample extent exceeds RC2 profile'))
      z<-sl_w1c_sd_kernel(x)
      if(!is.null(z$code))return(unavailable(t,z$code,'sample SD unavailable'))
      if(z$constant&&!sl_d4_exact(a))return(unavailable(t,'UNRESOLVED_ZERO_SD','rounded observations do not establish a constant sample'))
      proof<<-'R-scaled-sample-sd-r1'
      return(val(t,list(value=z$value,exact=z$constant&&sl_d4_exact(a))))
    }
    if(rc2&&iscall&&op=='quantile'){
      a<-sl_d4_args(ast,sl_c2_stat_signature('quantile'))
      D<-law(a$D);u<-subeval(a$p)
      if(D$status!='Available')return(propagate(t,list(status=D$status,outcome=D)))
      if(u$status!='Available')return(propagate(t,u))
      x<-scalar(u)
      if(!sl_d4_exact(u)&&x%in%c(0,1))return(unavailable(t,'PARAMETER_BOUNDARY_UNRESOLVED','rounded quantile endpoint'))
      z<-sl_rc2_law_query_local(D,'quantile',x)
      if(z$status=='Diagnostic')fail(z$code,'invalid quantile operands')
      if(z$status!='Available')return(unavailable(t,z$code,'quantile outside represented scope'))
      proof<<-z$algorithm
      return(val(t,list(value=z$value,exact=FALSE)))
    }
    if(!binder)fail('UNSUPPORTED_EXPRESSION','statistical dispatch requires a law, indices, or binder')
    refusal<-if(rc2&&op=='product'&&length(static$binders)==1L)NULL else sl_c2_binder_refusal(op,static)
    if(!is.null(refusal))return(unavailable(t,'UNSUPPORTED_BINDER',refusal))
    a<-sl_d4_args(ast,sl_c_lookup(sl_c_catalog(),'binder',op));n<-sl_b_ungroup(a$over)$name;bt<-static$binders[[1L]]$type
    # The binder's entire source is statically typed and authorized before any realization.
    ee<-env;ee[[n]]<-sl_c4_binding(bt,TRUE);vv<-store
    body<-function(x){vv[[n]]<-sl_e4_input(sl_a4_realize(bt,list(x),'native',id),bt);subeval(a$body,ee,vv)}
    total<-list(value=0,exact=TRUE)
    if(op=='sum'||(rc2&&op=='product')){
      q<-indices(a$domain);if(!is.null(q$error))return(propagate(t,q$error))
      fold<-sl_c2_binder_fold(q$values,body,operation=op)
      if(!is.null(fold$operand))return(propagate(t,fold$operand))
      total<-fold$total
      proof<<-if(op=='product')'finite_product_indices'else 'finite_sum_indices';return(val(t,total))
    }
    l<-law(a$law);law_exact<-exact;exact<<-FALSE;proof<<-NULL
    if(l$status!='Available')return(propagate(t,list(status=l$status,outcome=l)))
    if(rc2&&!law_exact)return(unavailable(t,'UNRESOLVED_PARAMETER','this binder requires exact parameter evidence'))
    p<-l$payload$parameters;pv<-function(n)sl_c4_items(p[[n]])[[1L]];ln<-l$type$law
    if(ln %in% c('Bernoulli','PointMass')){
      if(ln=='PointMass'&&bt$kind!='scalar')return(unavailable(t,'UNSUPPORTED_BINDER','scalar point mass only'))
      xs<-if(ln=='Bernoulli')list(0,1)else list(pv('x'));weights<-if(ln=='Bernoulli')list(prim('-',list(value=1,exact=TRUE),list(value=pv('p'),exact=TRUE)),list(value=pv('p'),exact=TRUE))else list(list(value=1,exact=TRUE))
      fold<-sl_c2_binder_fold(xs,body,weights)
      if(!is.null(fold$operand))return(propagate(t,fold$operand))
      if(isTRUE(fold$early))return(val(t,fold$total))
      total<-fold$total
      proof<<-'finite_support_weighted_sum';return(val(t,total))
    }
    if(ln=='Normal'){
      b<-sl_b_ungroup(a$body);m<-pv('mean');v<-pv('variance');M<-list(value=m,exact=TRUE);V<-list(value=v,exact=TRUE)
      if(op=='expectation'&&sl_d4_name(b,n)){proof<<-'normal_first_moment';return(val(t,M))}
      square<-identical(b$tag,'superscript_power')&&identical(b$exponent,'2')&&sl_d4_name(b$base,n)
      if(identical(b$tag,'binary')&&identical(b$operator,'^')){r<-sl_b_ungroup(b$right);square<-sl_d4_name(b$left,n)&&identical(r$tag,'number')&&identical(r$value,'2')}
      if(op=='expectation'&&square){z<-prim('*',M,M);if(!is.null(z$code))return(val(t,z));proof<<-'normal_second_moment';return(val(t,prim('+',z,V)))}
      if(op=='probability'&&b$tag=='binary'&&b$operator %in% c('<','<=','>','>=','==','!=')&&sl_d4_name(b$left,n)){
        # Only literal threshold at the exact mean; no arbitrary quadrature/CDF.
        rhs<-sl_b_ungroup(b$right);if(rhs$tag=='number'){r<-subeval(rhs);if(sl_d4_exact(r)&&scalar(r)==m){proof<<-'normal_continuity_and_symmetry';return(val(t,list(value=if(b$operator=='==')0 else if(b$operator=='!=')1 else 0.5,exact=TRUE)))}}
      }
    }
    unavailable(t,'UNSUPPORTED_BINDER','no qualified analytic or finite-support realization for this body and law')
  }
  o<-sl_a4_guard(main)
  sl_i3_canonical(list(schema='SimLang-I4D-evaluation-v0.1',status=o$status,outcome=o,static=static,operands=records,exact_on_inputs=o$status=='Available'&&exact,proof=proof,scientific_admission='not_established',dispatch_authorized=FALSE))
}

# RC2S guards apply to native call semantics. Historical law and sampler
# kernels continue to receive the same represented operands.
sl_rc2s_decimal_local <- function(item,exact,syntax=NULL) {
  if(!is.null(item$source))return(sl_b_scalar(item$source)$exact)
  if(exact)return(sl_a4_dyadic_decimal(sl_a4_unhex(item$bits)))
  x<-sl_b_ungroup(syntax)
  if(identical(x$tag,'number')||(identical(x$tag,'unary')&&
      x$operator %in% c('+','-')&&identical(x$operand$tag,'number')))
    return(sl_f_literal(x)$exact)
  NULL
}

sl_rc2s_law_query_local <- function(D,operation,query=NULL) {
  descriptor<-D$payload$rc2
  if(is.null(descriptor))return(sl_rc2_withheld('REPRESENTED_LAW_REQUIRED'))
  law<-D$type$law
  sig<-sl_c2_lookup('call',law,D$type$revision,'I3C')
  expected_key<-sl_i3_canonical(sl_key('operation',sl_i3_path('call',law),sig$revision))
  expected_profile<-sl_i3_canonical(sl_rc2_sampler_profiles()[[law]])
  sl_d4_req(identical(D$payload$key,expected_key)&&identical(D$payload$signature,sig)&&
      identical(descriptor$profile,expected_profile),
    'LAW_CALL_CUSTODY','exact registered law and represented descriptor required')
  p<-sl_rc2_law_values_local(descriptor)
  parameter<-function(n)sl_rc2s_decimal_local(descriptor$evidence[[n]]$operands[[1L]],
      isTRUE(descriptor$evidence[[n]]$exact[[1L]]),D$type$parameters[[n]])
  compare<-function(a,b)if(is.null(a)||is.null(b))NA_integer_ else sl_d4_signed_cmp(a,b)
  if(law=='StudentT'&&operation %in% c('mean','variance')){
    threshold<-if(operation=='mean')1 else 2
    resolved<-compare(parameter('df'),sl_a4_dyadic_decimal(threshold))
    if(is.na(resolved))return(sl_rc2_withheld('MOMENT_EXISTENCE_UNRESOLVED'))
    if(resolved<=0)return(sl_rc2_invalid('MOMENT_NOT_FINITE'))
    if(p$df<=threshold)return(sl_rc2_withheld('MOMENT_BOUNDARY_ROUNDING'))
  }
  x<-if(is.null(query))NULL else sl_c4_values(query$outcome)
  positive<-NA
  if(operation=='density'){
    positive<-TRUE
    if(law %in% c('Uniform','Exponential')){
      q<-sl_rc2s_decimal_local(query$outcome$payload$items[[1L]],sl_d4_exact(query),query$static$syntax)
      if(law=='Uniform'){
        a<-compare(q,parameter('a'));b<-compare(q,parameter('b'))
        positive<-x>=p$a&&x<=p$b
        intended<-a>=0&&b<=0
      }else{
        positive<-x>=0
        intended<-compare(q,sl_a4_dyadic_decimal(0))>=0
      }
      if(is.na(intended)||intended!=positive)return(sl_rc2_withheld('QUERY_BOUNDARY_UNRESOLVED'))
    }
  }
  if(operation %in% c('mass','cdf')){
    if(law=='PointMass'){
      q<-sl_rc2s_decimal_local(query$outcome$payload$items[[1L]],sl_d4_exact(query),query$static$syntax)
      relation<-compare(q,parameter('x'))
      positive<-x==p$x
      matches<-if(operation=='mass')relation==0 else (relation>=0)==(x>=p$x)
      if(is.na(matches)||(operation=='mass'&&matches!=positive)||(operation=='cdf'&&!matches))
        return(sl_rc2_withheld('QUERY_BOUNDARY_UNRESOLVED'))
    }else if(law %in% c('Bernoulli','Binomial','Poisson')){
      integer<-x==floor(x)
      if(!sl_d4_exact(query)){
        q<-sl_rc2s_decimal_local(query$outcome$payload$items[[1L]],FALSE,query$static$syntax)
        if(operation=='mass'){
          at_atom<-compare(q,sl_a4_dyadic_decimal(x))
          if(is.na(at_atom)||(q$exponent>=0L)!=integer||(integer&&at_atom!=0))
            return(sl_rc2_withheld('QUERY_BOUNDARY_UNRESOLVED'))
        }else{
          lower<-floor(x);upper<-lower+1
          lo<-compare(q,sl_a4_dyadic_decimal(lower));hi<-compare(q,sl_a4_dyadic_decimal(upper))
          if(is.na(lo)||is.na(hi)||lo<0||hi>=0)
            return(sl_rc2_withheld('QUERY_BOUNDARY_UNRESOLVED'))
        }
      }
      if(operation=='mass')positive<-integer&&x>=0&&switch(law,
        Bernoulli=x<=1&&(if(x==0)p$p<1 else p$p>0),
        Binomial=x<=p$n&&(x==0||p$p>0)&&(x==p$n||p$p<1),
        Poisson=x==0||p$rate>0)
    }
  }
  result<-sl_rc2_law_query_local(D,operation,x)
  if(result$status=='Available'&&isTRUE(positive)&&result$value==0)
    return(sl_rc2_withheld('NONZERO_UNDERFLOW'))
  if(result$status=='Available'&&identical(positive,FALSE)&&operation %in% c('mass','density'))
    result$exact<-TRUE
  result
}

sl_e4_rc2s_call_local <- function(text,profile,env,store,id,ast,static,dimensions=list()) {
  call<-static$resolved_call
  registry<-sl_c2_rc2s_signatures()
  key<-sl_i3_path(call$form,call$id)
  signature<-registry[[key]]
  sl_d4_req(!is.null(signature)&&identical(call$revision,signature$revision),
    'OPERATION_REVISION','exact native callable revision required')
  actuals<-sl_d4_args(ast,signature)
  args<-setNames(vector('list',length(actuals)),names(actuals))
  records<-list()
  position<-1L
  reasons<-list()
  proof<-list(kind='rc2s_call',key=sl_key('operation',key,call$revision),
    callable=signature$metadata$callable,measure=signature$metadata$measure,
    realization='R-rc2s-native-r1')
  typed_absence<-function(code,detail)sl_a4_unavailable(static$type,code,
    sl_a4_provenance(id,'rc2s_operation'),detail)
  finish<-function(outcome,exact=FALSE){
    count<-length(outcome$payload$items)
    sl_e4_record(outcome,static,rep(exact,count),operands=records,proof=proof,
      backend='R-rc2s-native-r1')
  }
  for(actual in ast$arguments){
    formal<-actual$name
    if(is.null(formal)){
      formal<-names(actuals)[[position]]
      position<-position+1L
    }
    record<-sl_e4_core(text,profile,env,store,id,actual$expression,rc2=TRUE,dimensions=dimensions)
    args[[formal]]<-record
    records[[length(records)+1L]]<-record
    if(record$status=='Diagnostic')return(finish(record$outcome))
    if(record$status=='Unavailable'){
      for(reason in record$outcome$reasons)reasons[[length(reasons)+1L]]<-
        list(code=reason$code,detail=reason$detail,formal=formal,
             source=record$outcome$provenance,prior=reason)
    }
  }
  if(length(reasons)){
    outcome<-typed_absence('OPERAND_UNAVAILABLE','required native call operands are unavailable')
    outcome$reasons<-reasons
    return(finish(outcome))
  }
  proof$operands<-lapply(args,function(r)list(sha256=sl_w1e4_hash(r),type=r$outcome$type,
    source=r$outcome$provenance,exactness=r$element_exactness))
  op<-signature$metadata$operation
  if(op=='sample_variance'){
    result<-sl_rc2_variance_local(sl_c4_values(args$x$outcome))
    if(result$status=='Available'&&result$exact_constant){
      if(!sl_d4_exact(args$x))result<-sl_rc2_withheld('UNRESOLVED_ZERO_VARIANCE')
      else result$exact<-TRUE
    }
  }else if(op=='solve'){
    shape<-sl_c4_shape(args$A$outcome$type)
    entries<-sl_c4_values(args$A$outcome)
    A<-sl_c4_matrix(entries,shape)
    b<-sl_c4_values(args$b$outcome)
    if(sl_d4_exact(args$A)&&sl_c4_small_matrix(entries,shape)&&sl_b_det(A)==0)
      result<-sl_rc2_invalid('SINGULAR_SYSTEM')
    else result<-sl_rc2_linear_local(A,'solve',b)
    if(result$status=='Available')proof$numerical_checks<-lapply(
      result[c('rcond','residual','residual_limit')],sl_a4_hex)
  }else{
    D<-args[[1L]]$outcome
    query<-if(op %in% c('density','mass','cdf'))args$x else NULL
    result<-sl_rc2s_law_query_local(D,op,query)
    proof$law<-list(key=D$payload$key,evidence=D$payload$rc2$evidence,
      covariance_evidence=if(op %in% c('covariance','density'))D$payload$rc2$factor else NULL)
  }
  if(result$status=='Diagnostic')
    return(finish(sl_c4_diag(result$code,paste('invalid operands for',signature$metadata$callable))))
  if(result$status!='Available')
    return(finish(typed_absence(result$code,'native call realization unavailable')))
  proof$algorithm<-result$algorithm
  proof$approximation<-if(isTRUE(result$exact))'exact_structural_zero'else'represented_no_general_error_bound'
  shape<-sl_c4_shape(static$type)
  items<-as.list(if(is.matrix(result$value))as.double(t(result$value))else result$value)
  outcome<-sl_a4_realize(static$type,items,'native',id,if(length(shape))shape else NULL)
  finish(outcome,isTRUE(result$exact))
}
