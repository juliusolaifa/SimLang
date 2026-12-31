# I4D: no RNG, integration, arbitrary host callbacks, or scientific admission.
sl_d4_req <- sl_a4_require
sl_d4_fail <- sl_a4_fail
sl_d4_laws <- c('Normal','StudentT','Bernoulli','Binomial','Poisson','Uniform','Gamma','Exponential','MVNormal','IndependentNormal','IndependentRows','IndependentPoisson','PointMass')
sl_d4_catalog <- function(c0=sl_c_catalog()){
  ans<-sl_c4_catalog(c0)
  for(f in c('call','binder')){
    ids<-if(f=='call')c(sl_d4_laws,'indices')else c('sum','expectation','probability')
    for(op in ids[vapply(ids,function(id)sl_i3_path(f,id)%in%names(c0),logical(1))]){s<-sl_c_lookup(c0,f,op);k<-sl_i3_path(f,op);ans[[k]]<-sl_i3_canonical(list(key=sl_key('operation',k,s$revision),signature=s,backend='R-statistical-descriptor-r1'))}
  };ans
}
sl_d4_args <- function(x,s){p<-unlist(s$parameters,use.names=FALSE);a<-setNames(vector('list',length(p)),p);j<-1L
  for(z in x$arguments){k<-z$name;if(is.null(k)){sl_d4_req(j<=length(p),'ARITY','too many arguments');k<-p[j];j<-j+1L};sl_d4_req(k %in% p&&is.null(a[[k]]),'ARGUMENT','unknown or duplicate argument');a[[k]]<-z$expression}
  sl_d4_req(!any(vapply(a,is.null,logical(1))),'ARITY','missing argument');a
}
sl_d4_subtext <- function(text,x){b<-charToRaw(enc2utf8(text));a<-x$span$byte_start;z<-x$span$byte_end;sl_d4_req(a>=0L&&z>a&&z<=length(b),'SPAN','invalid source span');enc2utf8(rawToChar(b[seq.int(a+1L,z)]))}
sl_d4_exact <- function(r) r$status=='Available'&&all(unlist(r$element_exactness,use.names=FALSE))
# Frozen midpoint comparator is for nonnegative magnitudes only.
sl_d4_signed_cmp <- function(a,b){if(a$sign!=b$sign)return(sign(a$sign-b$sign));if(a$sign==0L)return(0L);a$sign*sl_a4_decimal_cmp(a,b)}
sl_d4_name <- function(x,n){x<-sl_b_ungroup(x);identical(x$tag,'name')&&identical(x$name,n)}
# C2.3: finite index domains, lexical binder scope and ordered accumulation.
# Body callbacks are internal evaluator closures only, never user adapters.
sl_c2_index_values <- function(t){
  sh<-sl_c4_shape(t)
  sl_d4_req(length(sh)==1L,'UNSUPPORTED_BINDER','vector indices only')
  sl_d4_req(sh[1L]<=10000L,'RESOURCE_SCOPE','finite binder extent exceeds 10000')
  list(values=as.list(seq_len(sh[1L])))
}
sl_c2_binder_refusal <- function(op,static){
  if(!op %in% c('sum','expectation','probability'))return('binder outside registered realization profile')
  if(length(static$binders)!=1L)return('nested binders outside profile')
  NULL
}
sl_c2_binder_fold <- function(xs,body,weights=NULL,operation='sum'){
  total<-list(value=if(operation=='product')1 else 0,exact=TRUE)
  prim<-function(op,a,b)sl_c4_primitive('binary',op,list(a$value,b$value),c(a$exact,b$exact))
  for(j in seq_along(xs)){
    if(!is.null(weights)){
      w<-weights[[j]]
      if(!is.null(w$code))return(list(total=w,early=TRUE))
      if(w$exact&&w$value==0)next
    }
    r<-body(xs[[j]])
    if(r$status!='Available')return(list(operand=r))
    z<-list(value=sl_c4_items(r$outcome)[[1L]],exact=sl_d4_exact(r))
    if(!is.null(weights)){
      z$value<-as.numeric(z$value)
      z<-prim('*',w,z)
      if(!is.null(z$code))return(list(total=z,early=TRUE))
    }
    total<-prim(if(operation=='product')'*'else'+',total,z)
    if(!is.null(total$code))break
  }
  list(total=total,early=FALSE)
}
# C2.4: shared descriptor realization; exact signature and source-order operands.
# Internal callbacks preserve the distinct evaluator trace and failure records.
sl_c2_law_descriptor <- function(x,t,subeval,propagate,unavailable,mark,id,rc2=FALSE,covariance_source=NULL){
  fail<-sl_d4_fail
  scalar<-function(r)sl_c4_items(r$outcome)[[1L]]
    sl_d4_req(x$tag=='call'&&t$kind=='distribution'&&t$law %in% sl_d4_laws,'UNSUPPORTED_LAW','registered law call required')
    s<-sl_c2_lookup('call',t$law,t$revision,if(rc2)'common_probability'else'I3C');a<-sl_d4_args(x,s)
    # Evaluate arguments in source order, retaining exact signature associations.
    rs<-setNames(vector('list',length(a)),names(a));j<-1L
    for(arg in x$arguments){k<-arg$name;if(is.null(k)){k<-names(a)[j];j<-j+1L};rs[[k]]<-subeval(arg$expression)}
    for(r in rs)if(r$status=='Diagnostic')return(r$outcome)
    for(r in rs)if(r$status!='Available')return(propagate(t,r))
    if(rc2){
      qualified<-sl_rc2_parameter_evidence_local(s,rs,covariance_source)
      if(qualified$status=='Diagnostic')fail(qualified$code,'invalid qualified law parameter')
      if(qualified$status!='Available')return(unavailable(t,qualified$code,'represented law outside qualified scope'))
      mark(all(vapply(rs,sl_d4_exact,logical(1))))
      return(sl_a4_available(t,list(kind='law_descriptor',key=sl_key('operation',sl_i3_path('call',t$law),s$revision),
        signature=s,parameters=lapply(rs,function(r)r$outcome),support=t$support,sample=t$sample,
        dependence=t$dependence,sampling_authorized=FALSE,rc2=qualified),sl_a4_provenance(id,'law_descriptor')))
    }
    # Deliberately conservative: a rounded parameter may be mathematically valid,
    # but this initial realization requires exact-on-inputs evidence for all.
    if(!all(vapply(rs,sl_d4_exact,logical(1))))return(unavailable(t,'UNRESOLVED_PARAMETER','exact-on-inputs parameter evidence required'))
    for(j in seq_along(rs)){
      r<-rs[[j]];d<-s$domains[[j]];v<-sl_c4_items(r$outcome);ty<-r$outcome$type;sh<-sl_c4_shape(ty)
      if(d=='PSDMatrix'){
        sl_d4_req(length(sh)==2L&&sh[1L]==sh[2L]&&sh[1L]>0L,'LAW_SHAPE','nonempty square covariance required')
        status<-sl_c4_membership(sl_c_type('PSD',ty$dimensions),unlist(v,use.names=FALSE))
        if(status=='violated')fail('MATHEMATICAL_DOMAIN','covariance not PSD')
        if(status!='satisfied')return(unavailable(t,'UNRESOLVED_MEMBERSHIP','covariance outside exact proof profile'))
      }else if(d %in% c('RealVector','NonnegativeVector')){
        sl_d4_req(length(sh)==1L,'LAW_SHAPE','vector required');sl_d4_req(all(vapply(v,function(y)sl_a4_native_domain(if(d=='RealVector')'Real'else'NonnegativeReal',y),logical(1))),'MATHEMATICAL_DOMAIN','invalid vector parameter')
      }else if(d=='AdmittedCarrier'){
        sl_d4_req(ty$kind %in% c('scalar','array'),'UNSUPPORTED_CARRIER','point mass carrier outside profile')
      }else sl_d4_req(ty$kind=='scalar'&&sl_a4_native_domain(d,v[[1L]]),'MATHEMATICAL_DOMAIN',paste('invalid',d,'parameter'))
    }
    if(t$law=='Uniform')sl_d4_req(scalar(rs$a)<scalar(rs$b),'MATHEMATICAL_DOMAIN','uniform endpoints not ordered')
    if(t$law=='MVNormal')sl_d4_req(length(sl_c4_items(rs$mean$outcome))==sl_c4_shape(rs$covariance$outcome$type)[1L],'LAW_SHAPE','mean and covariance differ')
    mark()
    sl_a4_available(t,list(kind='law_descriptor',key=sl_key('operation',sl_i3_path('call',t$law),s$revision),signature=s,parameters=lapply(rs,function(r)r$outcome),support=t$support,sample=t$sample,dependence=t$dependence,sampling_authorized=FALSE),sl_a4_provenance(id,'law_descriptor'))
}
# Law-specific capabilities are distinct from law identity and sampling.
# This discovery record is not a numerical dispatch or scientific admission grant.
sl_c2_law_capabilities <- function(id,revision='r1'){
  s<-sl_c2_lookup('call',id,revision,'I3C')
  sl_d4_req(identical(s$rule,'distribution'),'UNSUPPORTED_LAW','registered law required')
  moment<-switch(id,Normal='first_and_second_raw_moments',Bernoulli='finite_support_scalar_binder',PointMass='scalar_point_mass_binder','not_realized')
  probability<-switch(id,Normal='literal_threshold_at_mean',Bernoulli='finite_support_scalar_binder',PointMass='scalar_point_mass_binder','not_realized')
  sl_i3_canonical(list(key=sl_key('operation',sl_i3_path('call',id),revision),signature=s,
    descriptor='exact_parameter_evidence_required',support=s$metadata$support,
    moment=moment,probability=probability,density_mass='not_realized',cdf='not_realized',
    quantile=if(id %in% c('Normal','StudentT'))'W1C_finite_real_interior_probability'else'not_realized',
    moment_existence=if(id=='StudentT')'mean_df_gt_1_variance_df_gt_2_not_evaluated'else'requires_applicable_operation_contract',
    sampling_authorized=FALSE,dispatch_authorized=FALSE,scientific_admission=FALSE))
}
sl_d4_evaluate <- function(text,profile,env=list(),store=list(),id='expression'){
  static<-NULL;records<-list();proof<-NULL;exact<-FALSE
  fail<-function(code,msg)sl_d4_fail(code,msg)
  unavailable<-function(t,code,msg)sl_a4_unavailable(t,code,sl_a4_provenance(id,'statistical_operation'),msg)
  # Preserve the complete failed operand record, including reasons and origin.
  propagate<-function(t,r){if(r$status=='Diagnostic')return(r$outcome);o<-unavailable(t,'OPERAND_UNAVAILABLE','required operand unavailable');o$reasons<-r$outcome$reasons;sl_i3_canonical(o)}
  subeval<-function(x,e=env,v=store){r<-sl_c4_evaluate(sl_d4_subtext(text,x),profile,e,v,id);records[[length(records)+1L]]<<-r;r}
  scalar<-function(r)sl_c4_items(r$outcome)[[1L]]
  prim<-function(op,a,b)sl_c4_primitive('binary',op,list(a$value,b$value),c(a$exact,b$exact))
  val<-function(t,z){if(!is.null(z$code))return(unavailable(t,z$code,'numerical binder operation'));exact<<-isTRUE(z$exact);o<-sl_a4_realize(t,list(z$value),'native',id);if(o$status=='Available')o$provenance$origin<-'statistical_operation';sl_i3_canonical(o)}
  law<-function(x){x<-sl_b_ungroup(x);st<-sl_c_infer(x,env);t<-st$type
    sl_c2_law_descriptor(x,t,subeval,propagate,unavailable,function(){proof<<-'exact_on_represented_inputs_parameter_checks';exact<<-TRUE},id)
  }
  main<-function(){sl_i3_id(id);sl_i3_text(text);sl_b4_map(env);sl_b4_map(store)
    for(b in env){sl_i3_fields(b,c('type','value','authorized','capability'));sl_c4_type(b$type);sl_d4_req(is.null(b$value),'STATIC_VALUE','no caller supplied value premise');sl_c4_binding(b$type,b$authorized,b$capability)}
    sl_d4_req(all(names(store)%in%names(env)),'STORE','undeclared slot')
    ast<-sl_b_ungroup(sl_parse(charToRaw(enc2utf8(text)),profile,'expression')$tree);static<<-sl_c_infer(ast,env);t<-static$type
    if(t$kind=='distribution')return(law(ast))
    iscall<-ast$tag=='call';op<-if(iscall)sl_b_ungroup(ast$callee)$name else ''
    binder<-iscall&&any(vapply(ast$arguments,function(a)identical(a$name,'over'),logical(1)))
    indices<-function(x){x<-sl_b_ungroup(x);sl_d4_req(x$tag=='call'&&identical(sl_b_ungroup(x$callee)$name,'indices'),'UNSUPPORTED_BINDER','only indices(vector) supported');a<-sl_d4_args(x,sl_c_lookup(sl_c_catalog(),'call','indices'));r<-subeval(a$x);if(r$status!='Available')return(list(error=r));sl_c2_index_values(r$outcome$type)}
    if(iscall&&!binder&&op=='indices'){
      q<-indices(ast);if(!is.null(q$error))return(propagate(t,q$error));proof<<-'finite_index_sequence';exact<<-TRUE
      return(sl_a4_available(t,list(kind='index_sequence',values=q$values),sl_a4_provenance(id,'index_sequence')))
    }
    if(!binder){r<-subeval(ast);exact<<-sl_d4_exact(r);return(r$outcome)}
    refusal<-sl_c2_binder_refusal(op,static)
    if(!is.null(refusal))return(unavailable(t,'UNSUPPORTED_BINDER',refusal))
    a<-sl_d4_args(ast,sl_c_lookup(sl_c_catalog(),'binder',op));n<-sl_b_ungroup(a$over)$name;bt<-static$binders[[1L]]$type
    # The binder's entire source is statically typed and authorized before any realization.
    ee<-env;ee[[n]]<-sl_c4_binding(bt,TRUE);vv<-store
    body<-function(x){vv[[n]]<-sl_a4_realize(bt,list(x),'native',id);subeval(a$body,ee,vv)}
    total<-list(value=0,exact=TRUE)
    if(op=='sum'){
      q<-indices(a$domain);if(!is.null(q$error))return(propagate(t,q$error))
      fold<-sl_c2_binder_fold(q$values,body)
      if(!is.null(fold$operand))return(propagate(t,fold$operand))
      total<-fold$total
      proof<<-'finite_sum_indices';return(val(t,total))
    }
    l<-law(a$law);if(l$status!='Available')return(propagate(t,list(status=l$status,outcome=l)))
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
# Scientific computations are explicitly conditional previews. They retain the
# original role descriptors, exact reference candidate and I3D gates; they are
# never admitted outputs or ordinary reusable numeric store values.
sl_d4_scientific <- function(registry,op,a,b,reference=NULL,id='scientific')sl_a4_guard(function(){
  sl_i3_id(id);sl_d4_req(op %in% c('error','covers','se_association'),'SCIENTIFIC_OPERATION','unsupported scientific operation')
  at<-a$type;bt<-b$type;rel<-sl_d_relation(registry,op,at,bt,reference)
  if(op!='se_association'){
    # Reconstruct the exact unverified reference contract; it is not admission.
    rr<-sl_d_reference(registry,reference$identity,reference$form,reference$evidence_id,reference$provenance,reference$attributes)
    sl_d4_req(identical(rr,reference),'REFERENCE_INTEGRITY','reference does not replay')
  }
  checked<-function(o,t){q<-sl_a4_check_available(o,t,registry);if(q$status!='Available')sl_d4_fail(q$code,q$context$message);sl_d4_req(q$payload$items[[1L]]$relation %in% c('exact','native_only'),'UNRESOLVED_OPERAND','exact-on-represented-inputs required');q}
  bb<-checked(b,bt);v<-sl_c4_items(bb)[[1L]];z<-NULL
  if(op=='covers'){
    sl_i3_fields(a,c('type','value'))
    # Only the bounded closed interval profile; exact stored dyadic comparisons.
    sl_d4_req(at$qualifiers$representation=='closed_interval','UNSUPPORTED_SET','closed interval required')
    sl_i3_fields(a$value,c('kind','lower','upper'));sl_d4_req(identical(a$value$kind,'closed_interval'),'SET_MEMBERSHIP','closed interval required')
    for(endpoint in list(a$value$lower,a$value$upper))sl_d4_req(identical(sl_i3_canonical(endpoint),sl_i3_canonical(sl_b_scalar(endpoint$literal))),'SET_INTEGRITY','endpoint does not replay')
    m<-sl_d_set_value(at,a$value);sl_d4_req(m$status=='satisfied','SET_MEMBERSHIP','explicit validated set required')
    x<-sl_a4_dyadic_decimal(v);lo<-a$value$lower$exact;hi<-a$value$upper$exact
    z<-list(kind='boolean',value=sl_d4_signed_cmp(x,lo)>=0L&&sl_d4_signed_cmp(x,hi)<=0L,exact_on_inputs=TRUE)
  }else{
    aa<-checked(a,at);u<-sl_c4_items(aa)[[1L]]
    if(op=='error'){r<-sl_c4_primitive('binary','-',list(u,v),c(TRUE,TRUE));sl_d4_req(is.null(r$code),'NUMERICAL_UNAVAILABLE','error payload unavailable');z<-list(kind='binary64',bits=sl_a4_hex(r$value),exact_on_inputs=r$exact)}else z<-list(kind='association',value=TRUE)
  }
  sl_i3_canonical(list(schema='SimLang-I4D-scientific-preview-v0.1',status='ConditionalPreview',relation=rel,inputs=list(a,b),result=z,provenance=sl_a4_provenance(id,'scientific_preview'),scientific_admission='not_established',dispatch_authorized=FALSE))
})
sl_d4_decision <- function(registry,pvalue,decision,id='decision')sl_a4_guard(function(){
  sl_i3_id(id);rel<-sl_d_test_relation(registry,pvalue$type,decision)
  q<-sl_a4_check_available(pvalue,pvalue$type,registry);if(q$status!='Available')return(q)
  sl_d4_req(q$payload$items[[1L]]$relation %in% c('exact','native_only'),'UNRESOLVED_OPERAND','exact p-value representation required')
  z<-sl_d4_signed_cmp(sl_a4_dyadic_decimal(sl_c4_items(q)[[1L]]),decision$qualifiers$level)
  ans<-if(decision$qualifiers$rule=='p_le_alpha')z<=0 else z<0
  sl_i3_canonical(list(schema='SimLang-I4D-scientific-preview-v0.1',status='ConditionalPreview',relation=rel,inputs=list(pvalue,decision),result=list(kind='boolean',value=ans,exact_on_inputs=TRUE),provenance=sl_a4_provenance(id,'scientific_preview'),scientific_admission='not_established',dispatch_authorized=FALSE))
})
