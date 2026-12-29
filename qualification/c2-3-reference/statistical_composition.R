# I4E integration variant of frozen I4D evaluator. Original I4D file remains unchanged.
sl_e4_statistical <- function(text,profile,env,store,id,ast){
  static<-NULL;records<-list();proof<-NULL;exact<-FALSE
  fail<-function(code,msg)sl_d4_fail(code,msg)
  unavailable<-function(t,code,msg)sl_a4_unavailable(t,code,sl_a4_provenance(id,'statistical_operation'),msg)
  # Preserve the complete failed operand record, including reasons and origin.
  propagate<-function(t,r){if(r$status=='Diagnostic')return(r$outcome);o<-unavailable(t,'OPERAND_UNAVAILABLE','required operand unavailable');o$reasons<-r$outcome$reasons;sl_i3_canonical(o)}
  subeval<-function(x,e=env,v=store){r<-sl_e4_core(text,profile,e,v,id,x);records[[length(records)+1L]]<<-r;r}
  scalar<-function(r)sl_c4_items(r$outcome)[[1L]]
  prim<-function(op,a,b)sl_c4_primitive('binary',op,list(a$value,b$value),c(a$exact,b$exact))
  val<-function(t,z){if(!is.null(z$code))return(unavailable(t,z$code,'numerical binder operation'));exact<<-isTRUE(z$exact);o<-sl_a4_realize(t,list(z$value),'native',id);if(o$status=='Available')o$provenance$origin<-'statistical_operation';sl_i3_canonical(o)}
  law<-function(x){x<-sl_b_ungroup(x);st<-sl_c_infer(x,env);t<-st$type
    if(x$tag=='name'){r<-subeval(x);if(r$status!='Available')return(propagate(t,r));sl_d4_req(t$kind=='distribution'&&identical(r$outcome$payload$kind,'law_descriptor')&&sl_d4_exact(r),'UNRESOLVED_PARAMETER','law binding evidence required');proof<<-'replayed_law_descriptor';exact<<-TRUE;return(r$outcome)}
    sl_d4_req(x$tag=='call'&&t$kind=='distribution'&&t$law %in% sl_d4_laws,'UNSUPPORTED_LAW','registered law call required')
    s<-sl_c_lookup(sl_c_catalog(),'call',t$law);a<-sl_d4_args(x,s)
    # Evaluate arguments in source order, retaining exact signature associations.
    rs<-setNames(vector('list',length(a)),names(a));j<-1L
    for(arg in x$arguments){k<-arg$name;if(is.null(k)){k<-names(a)[j];j<-j+1L};rs[[k]]<-subeval(arg$expression)}
    for(r in rs)if(r$status=='Diagnostic')return(r$outcome)
    for(r in rs)if(r$status!='Available')return(propagate(t,r))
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
    proof<<-'exact_on_represented_inputs_parameter_checks';exact<<-TRUE
    sl_a4_available(t,list(kind='law_descriptor',key=sl_key('operation',sl_i3_path('call',t$law),s$revision),signature=s,parameters=lapply(rs,function(r)r$outcome),support=t$support,sample=t$sample,dependence=t$dependence,sampling_authorized=FALSE),sl_a4_provenance(id,'law_descriptor'))
  }
  main<-function(){sl_i3_id(id);sl_i3_text(text);sl_b4_map(env);sl_b4_map(store)
    for(b in env){sl_i3_fields(b,c('type','value','authorized','capability'));sl_e4_type(b$type);sl_d4_req(is.null(b$value),'STATIC_VALUE','no caller supplied value premise');sl_c_binding(b$type,authorized=b$authorized,capability=b$capability)}
    sl_d4_req(all(names(store)%in%names(env)),'STORE','undeclared slot')
    ast<-sl_b_ungroup(ast);static<<-sl_c_infer(ast,env);t<-static$type
    if(t$kind=='distribution')return(law(ast))
    iscall<-ast$tag=='call';op<-if(iscall)sl_b_ungroup(ast$callee)$name else ''
    binder<-iscall&&any(vapply(ast$arguments,function(a)identical(a$name,'over'),logical(1)))
    indices<-function(x){x<-sl_b_ungroup(x);if(x$tag=='name'){r<-subeval(x);if(r$status!='Available')return(list(error=r));sl_d4_req(identical(r$outcome$payload$kind,'index_sequence')&&sl_d4_exact(r),'UNSUPPORTED_BINDER','replayed index sequence required');return(list(values=r$outcome$payload$values))};sl_d4_req(x$tag=='call'&&identical(sl_b_ungroup(x$callee)$name,'indices'),'UNSUPPORTED_BINDER','only indices(vector) supported');a<-sl_d4_args(x,sl_c_lookup(sl_c_catalog(),'call','indices'));r<-subeval(a$x);if(r$status!='Available')return(list(error=r));sh<-sl_c4_shape(r$outcome$type);sl_d4_req(length(sh)==1L,'UNSUPPORTED_BINDER','vector indices only');sl_d4_req(sh[1L]<=10000L,'RESOURCE_SCOPE','finite binder extent exceeds 10000');list(values=as.list(seq_len(sh[1L])))}
    if(iscall&&!binder&&op=='indices'){
      q<-indices(ast);if(!is.null(q$error))return(propagate(t,q$error));proof<<-'finite_index_sequence';exact<<-TRUE
      return(sl_a4_available(t,list(kind='index_sequence',values=q$values),sl_a4_provenance(id,'index_sequence')))
    }
    if(!binder)fail('UNSUPPORTED_EXPRESSION','statistical dispatch requires a law, indices, or binder')
    if(!op %in% c('sum','expectation','probability'))return(unavailable(t,'UNSUPPORTED_BINDER','binder outside registered realization profile'))
    if(length(static$binders)!=1L)return(unavailable(t,'UNSUPPORTED_BINDER','nested binders outside profile'))
    a<-sl_d4_args(ast,sl_c_lookup(sl_c_catalog(),'binder',op));n<-sl_b_ungroup(a$over)$name;bt<-static$binders[[1L]]$type
    # The binder's entire source is statically typed and authorized before any realization.
    ee<-env;ee[[n]]<-sl_c4_binding(bt,TRUE);vv<-store
    body<-function(x){vv[[n]]<-sl_e4_input(sl_a4_realize(bt,list(x),'native',id),bt);subeval(a$body,ee,vv)}
    total<-list(value=0,exact=TRUE)
    if(op=='sum'){
      q<-indices(a$domain);if(!is.null(q$error))return(propagate(t,q$error))
      for(x in q$values){r<-body(x);if(r$status!='Available')return(propagate(t,r));total<-prim('+',total,list(value=scalar(r),exact=sl_d4_exact(r)));if(!is.null(total$code))break}
      proof<<-'finite_sum_indices';return(val(t,total))
    }
    l<-law(a$law);exact<<-FALSE;proof<<-NULL;if(l$status!='Available')return(propagate(t,list(status=l$status,outcome=l)))
    p<-l$payload$parameters;pv<-function(n)sl_c4_items(p[[n]])[[1L]];ln<-l$type$law
    if(ln %in% c('Bernoulli','PointMass')){
      if(ln=='PointMass'&&bt$kind!='scalar')return(unavailable(t,'UNSUPPORTED_BINDER','scalar point mass only'))
      xs<-if(ln=='Bernoulli')list(0,1)else list(pv('x'));weights<-if(ln=='Bernoulli')list(prim('-',list(value=1,exact=TRUE),list(value=pv('p'),exact=TRUE)),list(value=pv('p'),exact=TRUE))else list(list(value=1,exact=TRUE))
      for(j in seq_along(xs)){w<-weights[[j]];if(!is.null(w$code))return(val(t,w));if(w$exact&&w$value==0)next;r<-body(xs[[j]]);if(r$status!='Available')return(propagate(t,r));z<-prim('*',w,list(value=as.numeric(scalar(r)),exact=sl_d4_exact(r)));if(!is.null(z$code))return(val(t,z));total<-prim('+',total,z);if(!is.null(total$code))break}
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
