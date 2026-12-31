# I4E integration variant of frozen I4C evaluator. Original I4C file remains unchanged.
sl_e4_array <- function(text,profile,env,store,id,ast,rc2=FALSE,dimensions=list(),domain_trace=FALSE){
  static<-NULL;trace<-list();wrap<-function(o,exact=FALSE)list(out=o,exact=exact)
  emit<-function(event,x,details=list())trace[[length(trace)+1L]]<<-list(event=event,span=x$span,details=details)
  absent<-function(t,code,msg)wrap(sl_c4_unavailable(t,id,code,msg))
  main<-function(){
    sl_i3_id(id);sl_i3_text(text);sl_b4_map(env);sl_b4_map(store)
    for(b in env){sl_i3_fields(b,c('type','value','authorized','capability'));sl_e4_type(b$type);sl_c4_req(is.null(b$value),'STATIC_VALUE','no caller supplied value premise');sl_c_binding(b$type,authorized=b$authorized,capability=b$capability)}
    sl_c4_req(all(names(store)%in%names(env)),'STORE','undeclared slot')
    c0<-if(rc2)sl_rc2_catalog_local()else sl_c_catalog();cat0<-sl_c4_catalog(c0)
    static<<-sl_c_infer(ast,env,c0,dimensions)
    # Compile every branch before evaluation. Sequences are only syntax for
    # constructors, not general runtime carriers. Unresolved dimensions refused.
    build<-function(x){
      x<-sl_b_ungroup(x);s<-sl_c_infer(x,env,c0,dimensions);t<-s$type;sl_c4_type(t);tag<-x$tag;ch<-list();key<-NULL;selectors<-NULL;op<-NULL;form<-NULL
      if(!is.null(s$resolved_call)||sl_e4_special(x,t,rc2))return(list(x=x,type=t,special=TRUE))
      if(tag %in% c('number','boolean','name')){}
      else if(tag=='unary'){form<-'unary';op<-x$operator;ch<-list(build(x$operand))}
      else if(tag=='binary'){form<-'binary';op<-x$operator;ch<-list(build(x$left),build(x$right))}
      else if(tag=='superscript_power'){form<-'binary';op<-'^';ch<-list(build(x$base),list(x=list(tag='number',value=x$exponent,span=x$span),type=sl_c_type('Integer'),children=list(),op=NULL,form=NULL,selectors=NULL,violation=FALSE,key=NULL))}
      else if(tag=='index'){form<-'postfix';op<-'index';ch<-list(build(x$object));selectors<-lapply(x$selectors,function(a)if(a$tag=='all')NULL else build(a));sl_c4_req(ch[[1]]$type$kind=='array','UNSUPPORTED_CARRIER','array indexing only')}
      else if(tag=='call'){
        form<-'call';op<-sl_b_ungroup(x$callee)$name
        sl_c4_req(!any(vapply(x$arguments,function(a)identical(a$name,'over'),logical(1))),'UNSUPPORTED_OPERATION','binder realization deferred')
        if(op=='repeat_blocks')return(list(x=x,type=t,op=op,children=lapply(x$arguments,function(a)build(a$expression))))
        sl_c4_req(length(x$arguments)==1L,'UNSUPPORTED_OPERATION','initial unary call profile')
        a<-sl_b_ungroup(x$arguments[[1L]]$expression)
        if(op %in% c('vector','matrix')){
          sl_c4_req(a$tag=='sequence','CONSTRUCTION','literal sequence syntax required')
          items<-if(op=='matrix')unlist(lapply(a$items,function(row){row<-sl_b_ungroup(row);sl_c4_req(row$tag=='sequence','CONSTRUCTION','explicit rows required');row$items}),recursive=FALSE)else a$items
          ch<-lapply(items,build);sl_c4_req(all(vapply(ch,function(z)sl_c_scalar_numeric(z$type),logical(1))),'CONSTRUCTION','scalar numeric elements required')
        }else ch<-list(build(a))
      }else sl_c4_fail('UNSUPPORTED_EXPRESSION',tag)
      if(!is.null(op)){k<-sl_i3_path(form,op);sl_c4_req(k %in% names(cat0),'UNSUPPORTED_OPERATION',op);key<-cat0[[k]]$key;sl_c4_req(identical(cat0[[k]]$signature,sl_c_lookup(c0,form,op)),'CONTRACT_REVISION','signature mismatch')}
      violation<-any(vapply(s$obligations,function(o)o$status=='violated'&&!length(o$guards)&&identical(o$span,sl_i3_canonical(x$span))&&o$code %in% c('DOMAIN_PositiveReal','DOMAIN_NonnegativeReal','NONZERO','REAL_POWER_DOMAIN','NONEMPTY'),logical(1)))
      if(identical(op,'index'))violation<-violation||any(vapply(s$obligations,function(o)o$status=='violated'&&!length(o$guards)&&o$code %in% c('INDEX_BOUNDS','DOMAIN_PositiveInteger'),logical(1)))
      list(x=x,type=t,children=ch,op=op,form=form,selectors=selectors,violation=violation,key=key)
    }
    plan<-build(ast)
    value<-function(t,items,exact){
      d<-sl_c4_shape(t);sl_c4_req(length(items)==sl_c4_count(d),'SHAPE','computed item count mismatch')
      if(!sl_c4_struct(t)&&!all(vapply(items,function(v)sl_a4_native_domain(t$domain,v),logical(1))))return(absent(t,'REALIZED_DOMAIN','computed payload outside inferred carrier'))
      if(sl_c4_struct(t)&&!all(exact))return(absent(t,'UNRESOLVED_MEMBERSHIP','structured result has no exact-input witness'))
      o<-sl_c4_realize(t,items,'native',id,if(length(d))d else NULL)
      if(o$status=='Available')o$provenance$origin<-'array_operation'
      wrap(o,if(o$status=='Available')exact else FALSE)
    }
    prop<-function(t,rs){
      for(r in rs)if(r$out$status=='Diagnostic')return(r)
      bad<-which(vapply(rs,function(r)r$out$status=='Unavailable',logical(1)));if(!length(bad))return(NULL)
      reasons<-list();for(j in bad)for(reason in rs[[j]]$out$reasons)reasons[[length(reasons)+1L]]<-list(code=reason$code,detail=reason$detail,operand=as.integer(j),source=rs[[j]]$out$provenance,prior=reason)
      wrap(sl_i3_canonical(list(schema='SimLang-I4A-outcome-v0.1',status='Unavailable',type=t,reasons=reasons,provenance=sl_a4_provenance(id,'array_operation'))))
    }
    run<-function(p){
      t<-p$type;d<-sl_c4_shape(t);x<-p$x;tag<-x$tag;op<-p$op;form<-p$form
      if(identical(op,'repeat_blocks')){
        rs<-lapply(p$children,run);bad<-prop(t,rs)
        if(!is.null(bad))return(bad)
        n<-sl_c4_values(rs[[1L]]$out)
        sl_c4_req(rs[[1L]]$exact&&length(n)==1L&&n==d&&n%%2==0,'BLOCK_EXTENT','resolved even extent required')
        return(value(t,as.list(rep(unlist(lapply(rs[2:3],function(r)sl_c4_values(r$out))),each=n/2)),
            rep(vapply(rs[2:3],function(r)all(r$exact),logical(1)),each=n/2)))
      }
      if(isTRUE(p$special)){r<-sl_e4_core(text,profile,env,store,id,x,rc2=rc2,dimensions=dimensions);emit('statistical_subexpression',x,list(result=r));return(wrap(r$outcome,unlist(r$element_exactness,use.names=FALSE)))}
      if(tag %in% c('number','boolean')){emit('literal',x);o<-sl_a4_realize(t,list(x$value),'literal',id);return(wrap(o,o$status=='Available'&&o$payload$items[[1L]]$relation=='exact'))}
      if(tag=='name'){
        r<-sl_e4_lookup(x$name,t,store)
        details<-list(name=x$name,source=r$outcome$provenance,element_exactness=r$element_exactness)
        if(is.list(r$proof)&&identical(r$proof$kind,'rc2s_call'))details$proof<-r$proof
        emit('lookup',x,details)
        return(wrap(r$outcome,unlist(r$element_exactness,use.names=FALSE)))
      }
      if(form=='binary'&&op %in% c('and','or')){
        a<-run(p$children[[1L]]);r<-prop(t,list(a));if(!is.null(r))return(r);b<-sl_c4_items(a$out)[[1L]]
        if(!all(a$exact))return(absent(t,'UNRESOLVED_COMPARISON','guard evidence insufficient'))
        if((op=='and'&&!b)||(op=='or'&&b)){emit('short_circuit',x,list(key=p$key));return(value(t,list(b),TRUE))}
        emit('guard_selected',x,list(key=p$key));a<-run(p$children[[2L]]);r<-prop(t,list(a));if(!is.null(r))return(r);return(value(t,sl_c4_items(a$out),a$exact))
      }
      rs<-lapply(p$children,run);if(op=='index')rs<-c(rs,lapply(Filter(Negate(is.null),p$selectors),run));r<-prop(t,rs);if(!is.null(r))return(r)
      if(p$violation)sl_c4_fail('MATHEMATICAL_DOMAIN',paste('exact source violates',op))
      vs<-lapply(rs,function(r)sl_c4_items(r$out));es<-lapply(rs,function(r)r$exact);ds<-lapply(rs,function(r)sl_c4_shape(r$out$type))
      emit('invoke',x,list(key=p$key,backend='R-array-binary64-r1',operands=lapply(rs,function(r)r$out$provenance)))
      if(domain_trace&&identical(op,"log")&&!length(d)){
        guard<-sl_c2_primitive_guard(form,op,vs[[1L]],es[[1L]])
        if(!is.null(guard)&&guard$diagnostic)
          emit("proved_domain_failure",x,list(key=p$key,bits=sl_a4_hex(vs[[1L]][[1L]]),
              source=rs[[1L]]$out$provenance,code=guard$code))
      }
      make<-function(z){for(j in seq_along(z))if(!is.null(z[[j]]$code))return(absent(t,z[[j]]$code,paste('output element',j)));value(t,lapply(z,function(a)a$value),vapply(z,function(a)a$exact,logical(1)))}
      prim<-sl_c4_primitive
      dot<-function(a,b,ea,eb){z<-list(value=0,exact=TRUE);for(k in seq_along(a)){v<-prim('binary','*',list(a[[k]],b[[k]]),c(ea[k],eb[k]));if(!is.null(v$code))return(v);z<-prim('binary','+',list(z$value,v$value),c(z$exact,v$exact));if(!is.null(z$code))return(z)};z}
      if(op %in% c('vector','matrix')&&form=='call')return(value(t,lapply(vs,`[[`,1L),vapply(es,function(e)e[1L],logical(1))))
      if(op=='identity')return(sl_c4_identity_local(t,vs[[1L]][[1L]],es[[1L]][1L],value,absent))
      if(op=='zero'){a<-vs[[1L]][[1L]];if(!es[[1L]][1L]||a!=d[1L])return(absent(t,'UNRESOLVED_DIMENSIONS','zero extent not exact'));return(value(t,rep(list(0),d[1L]),rep(TRUE,d[1L])))}
      if(op=='index'){
        sd<-ds[[1L]];fixed<-list();k<-2L
        for(j in seq_along(sd)){if(is.null(p$selectors[[j]]))fixed[j]<-list(NULL)else{a<-vs[[k]][[1L]];if(!es[[k]][1L])return(absent(t,'UNRESOLVED_INDEX','index must be exact'));sl_c4_req(a==trunc(a)&&a>=1&&a<=sd[j],'MATHEMATICAL_DOMAIN','index outside extent');fixed[j]<-list(as.integer(a));k<-k+1L}}
        ix<-vapply(sl_c4_coords(d),function(coord){full<-integer(length(sd));k<-1L;for(j in seq_along(sd)){if(is.null(fixed[[j]])){full[j]<-coord[k];k<-k+1L}else full[j]<-fixed[[j]]};sl_c4_offset(full,sd)},numeric(1));return(value(t,vs[[1L]][ix],es[[1L]][ix]))
      }
      if(op=='transpose'){ix<-vapply(sl_c4_coords(d),function(a)sl_c4_offset(rev(a),ds[[1L]]),numeric(1));return(value(t,vs[[1L]][ix],es[[1L]][ix]))}
      if(op=='@'){
        a<-ds[[1L]];b<-ds[[2L]];k<-a[length(a)];sl_c4_req(k==b[1L],'SHAPE','inner extents differ');z<-lapply(sl_c4_coords(d),function(coord){i<-if(length(a)==2L)coord[1L]else 1L;j<-if(length(b)==2L)coord[length(coord)]else 1L;ia<-if(length(a)==2L)(i-1L)*k+seq_len(k)else seq_len(k);ib<-if(length(b)==2L)(seq_len(k)-1L)*b[2L]+j else seq_len(k);dot(vs[[1L]][ia],vs[[2L]][ib],es[[1L]][ia],es[[2L]][ib])});return(make(z))
      }
      if(form=='call'&&op %in% c('sum','product','mean','norm','trace')){
        a<-vs[[1L]];e<-es[[1L]]
        if(op=='trace'){n<-ds[[1L]][1L];ix<-(seq_len(n)-1L)*(n+1L)+1L;a<-a[ix];e<-e[ix]}
        if(op=='norm'){z<-dot(a,a,e,e);if(!is.null(z$code))return(absent(t,z$code,'norm squared'));return(make(list(prim('call','sqrt',list(z$value),z$exact))))}
        z<-sl_c2_reduce(if(op=='mean')'sum'else op,a,e)
        if(!is.null(z$code))return(absent(t,z$code,'reduction'))
        if(op=='mean'){sl_c4_req(length(a)>0L,'MATHEMATICAL_DOMAIN','empty mean');z<-prim('binary','/',list(z$value,as.double(length(a))),c(z$exact,TRUE))};return(make(list(z)))
      }
      if(form=='call'&&op %in% c('det','inverse')){
        a<-unlist(vs[[1L]],use.names=FALSE);dd<-ds[[1L]]
        if(!all(es[[1L]])||!sl_c4_small_matrix(a,dd)){
          if(!rc2)return(absent(t,'UNRESOLVED_NONSINGULARITY','exact small-integer determinant profile required'))
          q<-sl_rc2_linear_local(sl_c4_matrix(a,dd),op)
          if(q$status=='Diagnostic')sl_c4_fail(q$code,'invalid linear algebra operands')
          if(q$status!='Available')return(absent(t,q$code,'bounded numerical matrix realization unavailable'))
          emit('bounded_matrix_realization',x,list(algorithm=q$algorithm,
            rcond_bits=if(is.null(q$rcond))NULL else sl_a4_hex(q$rcond),
            residual_bits=if(is.null(q$residual))NULL else sl_a4_hex(q$residual),
            residual_limit_bits=if(is.null(q$residual_limit))NULL else sl_a4_hex(q$residual_limit)))
          return(value(t,as.list(if(op=='inverse')as.double(t(q$value))else q$value),rep(FALSE,length(q$value))))
        }
        m<-sl_c4_matrix(a,dd);den<-sl_b_det(m);if(op=='det')return(value(t,list(den),TRUE));sl_c4_req(den!=0,'MATHEMATICAL_DOMAIN','singular matrix')
        n<-dd[1L];co<-lapply(sl_c4_coords(dd),function(ij){i<-ij[1L];j<-ij[2L];v<-if(n==1L)1 else (-1)^(i+j)*sl_b_det(m[-j,-i,drop=FALSE]);prim('binary','/',list(v,den),c(TRUE,TRUE))});return(make(co))
      }
      # ordinary elementwise scalar expansion, no recycling. Array-array shapes
      # must agree exactly; scalar comparison and Boolean operations stay scalar.
      n<-sl_c4_count(d);for(j in seq_along(ds))sl_c4_req(!length(ds[[j]])||identical(ds[[j]],d),'SHAPE','elementwise extent mismatch')
      z<-lapply(seq_len(n),function(i){ix<-lapply(ds,function(s)if(length(s))i else 1L);a<-lapply(seq_along(vs),function(j)vs[[j]][[ix[[j]]]]);e<-vapply(seq_along(es),function(j)es[[j]][ix[[j]]],logical(1));prim(form,op,a,e)});make(z)
    }
    run(plan)
  }
  r<-tryCatch(main(),error=function(e)wrap(sl_c4_diag(if(is.null(e$code))'INTERNAL_ERROR'else e$code,conditionMessage(e))))
  sl_i3_canonical(list(schema='SimLang-I4C-evaluation-v0.1',status=r$out$status,outcome=r$out,element_exactness=if(r$out$status=='Available')as.list(r$exact)else list(),static=static,trace=trace,backend='R-array-binary64-r1',scientific_admission='not_established',dispatch_authorized=FALSE))
}
