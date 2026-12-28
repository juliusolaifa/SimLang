# I4C: restricted pure array evaluator. Frozen I3C signatures and I4A payloads.
# No host eval, arbitrary adapter, RNG, clipping, jitter or scientific admission.
sl_c4_req <- sl_a4_require
sl_c4_fail <- sl_a4_fail
sl_c4_struct <- function(t) t$domain %in% c('Symmetric','PSD','PD')
sl_c4_shape <- function(t) vapply(t$dimensions,function(d){sl_c4_req(identical(d$status,'satisfied'),'UNRESOLVED_DIMENSIONS','resolved extent required');d$value},integer(1),USE.NAMES=FALSE)
sl_c4_type <- function(t){
  sl_c4_req(identical(t,sl_i3_canonical(t)),'TYPE','canonical carrier required')
  sl_c4_req(is.list(t)&&t$kind %in% c('scalar','array'),'UNSUPPORTED_CARRIER','no scientific-role erasure or implicit collection conversion')
  p<-sl_a4_profile(t);sl_c4_req(p!='unresolved','UNRESOLVED_DIMENSIONS','resolved extent required');sl_c4_req(p=='supported'||(sl_c4_struct(t)&&t$kind=='array'),'UNSUPPORTED_CARRIER','ordinary arrays or scoped structured matrices required')
  d<-sl_c4_shape(t);if(sl_c4_struct(t))sl_c4_req(length(d)==2L&&d[1L]==d[2L]&&d[1L]>0L,'SHAPE','nonempty square structured matrix required')
  invisible(TRUE)
}
sl_c4_binding <- function(t,authorized=FALSE,capability=NULL){sl_c4_type(t);sl_c_binding(t,authorized=authorized,capability=capability)}
sl_c4_count <- function(d) if(any(d==0L))0 else prod(as.double(d))
sl_c4_values <- function(o) unname(vapply(o$payload$items,function(a)if(a$kind=='boolean')as.numeric(a$value)else sl_a4_unhex(a$bits),numeric(1)))
sl_c4_items <- function(o) lapply(o$payload$items,function(a)if(a$kind=='boolean')a$value else sl_a4_unhex(a$bits))
sl_c4_diag <- function(code,msg)sl_a4_guard(function()sl_c4_fail(code,msg))
sl_c4_unavailable <- function(t,id,code,msg)sl_a4_unavailable(t,code,sl_a4_provenance(id,'array_operation'),msg)
# Reuse frozen exact small-integer determinant. Bounds concern proof scope only.
sl_c4_small_matrix <- function(v,d)length(d)==2L&&d[1L]==d[2L]&&d[1L]>=1L&&d[1L]<=4L&&all(is.finite(v)&v==trunc(v)&abs(v)<=1000)
sl_c4_matrix <- function(v,d)matrix(v,nrow=d[1L],ncol=d[2L],byrow=TRUE)
sl_c4_membership <- function(t,v){
  d<-sl_c4_shape(t);a<-sl_c4_matrix(v,d);q<-d[1L]
  if(any(a!=t(a)))return('violated')
  if(t$domain=='Symmetric')return('satisfied')
  if(any(diag(a)<0)||(t$domain=='PD'&&any(diag(a)==0)))return('violated')
  if(!sl_c4_small_matrix(v,d))return('unresolved')
  if(t$domain=='PD'){
    for(k in seq_len(q))if(sl_b_det(a[seq_len(k),seq_len(k),drop=FALSE])<=0)return('violated')
  }else for(k in seq_len(q))for(ix in combn(q,k,simplify=FALSE))if(sl_b_det(a[ix,ix,drop=FALSE])<0)return('violated')
  'satisfied'
}
# Structured native values have an explicit replayable wrapper, never I4A native
# origin masquerading as a qualified structured input. Computed outputs are not
# admissible as store inputs. Structured literals with rounding are deferred.
sl_c4_realize <- function(t,items,origin='native',id='slot',shape=NULL)sl_a4_guard(function(){
  sl_c4_type(t);d<-sl_c4_shape(t)
  if(!sl_c4_struct(t))return(sl_a4_realize(t,items,origin,id,shape))
  plain<-sl_c_type('Real',t$dimensions);o<-sl_a4_realize(plain,items,origin,id,shape)
  if(o$status!='Available'){if(o$status=='Unavailable')o$type<-t;return(o)}
  if(any(vapply(o$payload$items,function(a)a$relation=='rounded_unbounded',logical(1))))return(sl_c4_unavailable(t,id,'UNRESOLVED_MEMBERSHIP','rounded structured literal'))
  s<-sl_c4_membership(t,sl_c4_values(o))
  if(s=='violated')sl_c4_fail('MATHEMATICAL_DOMAIN','structured membership violated')
  if(s!='satisfied')return(sl_c4_unavailable(t,id,'UNRESOLVED_MEMBERSHIP','outside exact structured proof scope'))
  o$type<-t;o$provenance$origin<-paste0('structured_',origin);sl_i3_canonical(o)
})
sl_c4_check <- function(o,t)sl_a4_guard(function(){
  sl_c4_req(is.list(o)&&identical(o$type,t),'TYPE_MISMATCH','exact store carrier required')
  if(!sl_c4_struct(t))return(sl_a4_check_available(o,t))
  sl_c4_req(o$provenance$origin %in% c('structured_native','structured_literal'),'ORIGIN','structured store origin required')
  origin<-sub('structured_','',o$provenance$origin,fixed=TRUE)
  items<-if(origin=='literal')lapply(o$payload$items,function(a)a$source)else sl_c4_items(o)
  y<-sl_c4_realize(t,items,origin,o$provenance$id,sl_c4_shape(t))
  sl_c4_req(identical(y,o),'INTEGRITY','structured input replay failed');o
})
sl_c4_catalog <- function(c0=sl_c_catalog()){
  ans<-sl_b4_catalog(c0)
  for(id in c('@','index','vector','matrix','zero','transpose','sum','product','mean','norm','trace','det','inverse')){
    f<-if(id=='@')'binary'else if(id=='index')'postfix'else'call';s<-sl_c_lookup(c0,f,id);k<-sl_i3_path(f,id)
    ans[[k]]<-sl_i3_canonical(list(key=sl_key('operation',k,s$revision),signature=s,backend='R-array-binary64-r1'))
  };ans
}
# A scalar leaf operation, using the frozen exactness witnesses. All represented
# inputs are finite; domain evidence and finite-result checks precede admission.
sl_c4_primitive <- function(form,op,x,exact){
  a<-x[[1L]];b<-if(length(x)==2L)x[[2L]]else NULL
  cmp<-form=='binary'&&op %in% c('<','<=','>','>=','==','!=')
  if(cmp&&!all(exact))return(list(code='UNRESOLVED_COMPARISON'))
  invalid<-(form=='binary'&&op=='/'&&b==0)||(form=='binary'&&op=='^'&&((a==0&&b<=0)||(a<0&&b!=trunc(b))))||(form=='call'&&op=='sqrt'&&a<0)||(form=='call'&&op=='log'&&a<=0)
  if(invalid){if(all(exact))sl_c4_fail('MATHEMATICAL_DOMAIN',paste('undefined',op));return(list(code='UNRESOLVED_DOMAIN'))}
  if(form=='binary'&&op=='^'&&a<=0&&!exact[2L])return(list(code='UNRESOLVED_DOMAIN'))
  z<-suppressWarnings(if(form=='unary')switch(op,'+'=+a,'-'= -a,'not'=!a)else if(form=='call')switch(op,sqrt=sqrt(a),log=log(a),exp=exp(a),abs=abs(a))else switch(op,'+'=a+b,'-'=a-b,'*'=a*b,'/'=a/b,'^'=a^b,'<'=a<b,'<='=a<=b,'>'=a>b,'>='=a>=b,'=='=a==b,'!='=a!=b))
  if(!is.finite(z))return(list(code='NONFINITE_REPRESENTATION'))
  if(!is.logical(z)&&z==0&&((form=='call'&&op=='exp')||(form=='binary'&&op %in% c('*','/')&&a!=0&&b!=0)||(form=='binary'&&op=='^'&&a!=0)))return(list(code='NONZERO_UNDERFLOW'))
  if(!is.logical(z)&&z==0)z<-0 # canonical computed mathematical zero
  list(value=z,exact=cmp||is.logical(z)||sl_b4_exact_result(form,op,x,z,exact))
}
# Explicit row-major coordinates. Empty output has no coordinates.
sl_c4_coords <- function(d){n<-sl_c4_count(d);if(n==0)return(list());if(!length(d))return(list(integer()));lapply(seq_len(n)-1,function(k){ix<-integer(length(d));for(j in rev(seq_along(d))){ix[j]<-as.integer(k%%d[j]+1);k<-floor(k/d[j])};ix})}
sl_c4_offset <- function(ix,d){k<-0;for(j in seq_along(d))k<-k*d[j]+ix[j]-1;k+1}
sl_c4_evaluate <- function(text,profile,env=list(),store=list(),id='expression'){
  static<-NULL;trace<-list();wrap<-function(o,exact=FALSE)list(out=o,exact=exact)
  emit<-function(event,x,details=list())trace[[length(trace)+1L]]<<-list(event=event,span=x$span,details=details)
  absent<-function(t,code,msg)wrap(sl_c4_unavailable(t,id,code,msg))
  main<-function(){
    sl_i3_id(id);sl_i3_text(text);sl_b4_map(env);sl_b4_map(store)
    for(b in env){sl_i3_fields(b,c('type','value','authorized','capability'));sl_c4_type(b$type);sl_c4_req(is.null(b$value),'STATIC_VALUE','no caller supplied value premise');sl_c4_binding(b$type,b$authorized,b$capability)}
    sl_c4_req(all(names(store)%in%names(env)),'STORE','undeclared slot')
    ast<-sl_parse(charToRaw(enc2utf8(text)),profile,'expression')$tree;c0<-sl_c_catalog();cat0<-sl_c4_catalog(c0)
    static<<-sl_c_infer(ast,env,c0)
    # Compile every branch before evaluation. Sequences are only syntax for
    # constructors, not general runtime carriers. Unresolved dimensions refused.
    build<-function(x){
      x<-sl_b_ungroup(x);s<-sl_c_infer(x,env,c0);t<-s$type;sl_c4_type(t);tag<-x$tag;ch<-list();key<-NULL;selectors<-NULL;op<-NULL;form<-NULL
      if(tag %in% c('number','boolean','name')){}
      else if(tag=='unary'){form<-'unary';op<-x$operator;ch<-list(build(x$operand))}
      else if(tag=='binary'){form<-'binary';op<-x$operator;ch<-list(build(x$left),build(x$right))}
      else if(tag=='superscript_power'){form<-'binary';op<-'^';ch<-list(build(x$base),list(x=list(tag='number',value=x$exponent,span=x$span),type=sl_c_type('Integer'),children=list(),op=NULL,form=NULL,selectors=NULL,violation=FALSE,key=NULL))}
      else if(tag=='index'){form<-'postfix';op<-'index';ch<-list(build(x$object));selectors<-lapply(x$selectors,function(a)if(a$tag=='all')NULL else build(a));sl_c4_req(ch[[1]]$type$kind=='array','UNSUPPORTED_CARRIER','array indexing only')}
      else if(tag=='call'){
        form<-'call';op<-sl_b_ungroup(x$callee)$name
        sl_c4_req(!any(vapply(x$arguments,function(a)identical(a$name,'over'),logical(1))),'UNSUPPORTED_OPERATION','binder realization deferred')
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
      if(tag %in% c('number','boolean')){emit('literal',x);o<-sl_a4_realize(t,list(x$value),'literal',id);return(wrap(o,o$status=='Available'&&o$payload$items[[1L]]$relation=='exact'))}
      if(tag=='name'){
        emit('lookup',x,list(name=x$name));sl_c4_req(x$name %in% names(store),'STORE_MISSING',x$name);o<-store[[x$name]]
        if(identical(o$status,'Available')){o<-sl_c4_check(o,t);return(wrap(o,if(o$status=='Available')vapply(o$payload$items,function(a)a$relation %in% c('exact','native_only'),logical(1))else FALSE))}
        if(identical(o$status,'Unavailable')&&length(o$reasons)==1L&&identical(o,sl_a4_absent(t,o$provenance$id,o$reasons[[1L]]$code)))return(wrap(o))
        sl_c4_fail('STORE_INTEGRITY','unadmitted store outcome')
      }
      if(form=='binary'&&op %in% c('and','or')){
        a<-run(p$children[[1L]]);r<-prop(t,list(a));if(!is.null(r))return(r);b<-sl_c4_items(a$out)[[1L]]
        if((op=='and'&&!b)||(op=='or'&&b)){emit('short_circuit',x,list(key=p$key));return(value(t,list(b),TRUE))}
        emit('guard_selected',x,list(key=p$key));a<-run(p$children[[2L]]);r<-prop(t,list(a));if(!is.null(r))return(r);return(value(t,sl_c4_items(a$out),a$exact))
      }
      rs<-lapply(p$children,run);if(op=='index')rs<-c(rs,lapply(Filter(Negate(is.null),p$selectors),run));r<-prop(t,rs);if(!is.null(r))return(r)
      if(p$violation)sl_c4_fail('MATHEMATICAL_DOMAIN',paste('exact source violates',op))
      vs<-lapply(rs,function(r)sl_c4_items(r$out));es<-lapply(rs,function(r)r$exact);ds<-lapply(rs,function(r)sl_c4_shape(r$out$type))
      emit('invoke',x,list(key=p$key,backend='R-array-binary64-r1',operands=lapply(rs,function(r)r$out$provenance)))
      make<-function(z){for(j in seq_along(z))if(!is.null(z[[j]]$code))return(absent(t,z[[j]]$code,paste('output element',j)));value(t,lapply(z,function(a)a$value),vapply(z,function(a)a$exact,logical(1)))}
      prim<-sl_c4_primitive
      dot<-function(a,b,ea,eb){z<-list(value=0,exact=TRUE);for(k in seq_along(a)){v<-prim('binary','*',list(a[[k]],b[[k]]),c(ea[k],eb[k]));if(!is.null(v$code))return(v);z<-prim('binary','+',list(z$value,v$value),c(z$exact,v$exact));if(!is.null(z$code))return(z)};z}
      if(op %in% c('vector','matrix')&&form=='call')return(value(t,lapply(vs,`[[`,1L),vapply(es,function(e)e[1L],logical(1))))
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
        z<-list(value=if(op=='product')1 else 0,exact=TRUE)
        for(j in seq_along(a)){z<-prim('binary',if(op=='product')'*'else'+',list(z$value,a[[j]]),c(z$exact,e[j]));if(!is.null(z$code))return(absent(t,z$code,'reduction'))}
        if(op=='mean'){sl_c4_req(length(a)>0L,'MATHEMATICAL_DOMAIN','empty mean');z<-prim('binary','/',list(z$value,as.double(length(a))),c(z$exact,TRUE))};return(make(list(z)))
      }
      if(form=='call'&&op %in% c('det','inverse')){
        a<-unlist(vs[[1L]],use.names=FALSE);dd<-ds[[1L]]
        if(!all(es[[1L]])||!sl_c4_small_matrix(a,dd))return(absent(t,'UNRESOLVED_NONSINGULARITY','exact small-integer determinant profile required'))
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
