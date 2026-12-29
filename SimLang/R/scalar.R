# I4B: scoped pure scalar interpreter. No host eval, RNG, adapters or study dispatch.
# The I4A outcome remains the payload authority. I4B additionally records
# operation identities, ordered realization trace and exactness on declared inputs.
sl_b4_fail <- function(code,msg) sl_a4_fail(code,msg)
sl_b4_require <- function(ok,code,msg) sl_a4_require(ok,code,msg)
sl_b4_map <- function(x){
  sl_b4_require(is.list(x)&&(!length(x)||(!is.null(names(x))&&all(nzchar(names(x)))&&!anyNA(names(x))&&!anyDuplicated(names(x)))),'ENV','unique named bindings required')
  if(length(x))invisible(lapply(names(x),sl_i3_id));invisible(TRUE)
}
sl_b4_scalar_type <- function(t) {
  sl_b4_require(is.list(t)&&identical(t$kind,'scalar')&&identical(t$carrier,'scalar')&&identical(t,sl_c_type(t$domain))&&t$domain %in% sl_b_domains,'UNSUPPORTED_SCALAR_TYPE','only computational scalar carriers admitted; no role erasure')
  invisible(TRUE)
}
sl_b4_binding <- function(type,authorized=FALSE,capability=NULL) {
  sl_b4_scalar_type(type);sl_c_binding(type,authorized=authorized,capability=capability)
}
# Each supported backend entry binds an exact frozen mathematical signature.
sl_b4_catalog <- function(c0=sl_c_catalog()){
  out<-list()
  for(form in c('unary','binary','call')){
    ids<-switch(form,unary=c('+','-','not'),binary=c('+','-','*','/','^','<','<=','>','>=','==','!=','and','or'),call=c('sqrt','log','exp','abs'))
    for(id in ids){c<-sl_c_lookup(c0,form,id);k<-sl_i3_path(form,id);out[[k]]<-sl_i3_canonical(list(key=sl_key('operation',k,c$revision),signature=c,backend='R-scalar-binary64-r1',domain_failure='Diagnostic',representation_failure='Unavailable',uncertain_comparison='Unavailable',scientific_admission='not_established'))}
  };out
}
sl_b4_compile <- function(ast,env){
  c0<-sl_c_catalog();catalog<-sl_b4_catalog(c0)
  # I3C checks all subexpressions, including both short-circuit branches.
  # A second restricted walk checks numerical capability without running code.
  build<-function(x,s=NULL){
    x<-sl_b_ungroup(x);if(is.null(s))s<-sl_c_infer(x,env,c0);sl_b4_scalar_type(s$type)
    tag<-x$tag;children<-list();op<-NULL;literal<-NULL;name<-NULL
    # A violated exact-source obligation local to this operation remains a
    # mathematical diagnostic if the operation is reached. Do not inspect
    # inactive descendants here, and do not discharge unresolved obligations.
    local_violation<-any(vapply(s$obligations,function(o)o$status=='violated'&&!length(o$guards)&&identical(o$span,sl_i3_canonical(x$span))&&o$code %in% c('DOMAIN_PositiveReal','DOMAIN_NonnegativeReal','NONZERO','REAL_POWER_DOMAIN'),logical(1)))
    if(tag %in% c('number','boolean'))literal<-x$value else if(tag=='name')name<-x$name else {
      if(tag=='unary'){form<-'unary';id<-x$operator;children<-list(build(x$operand))} else if(tag=='binary'){form<-'binary';id<-x$operator;children<-list(build(x$left),build(x$right))} else if(tag=='superscript_power'){
        form<-'binary';id<-'^';children<-list(build(x$base),list(tag='number',type=sl_c_type('Integer'),span=x$span,literal=x$exponent,name=NULL,op=NULL,children=list(),local_violation=FALSE))
      }else if(tag=='call'){
        form<-'call';id<-sl_b_ungroup(x$callee)$name;children<-lapply(x$arguments,function(a)build(a$expression))
      }else sl_b4_fail('UNSUPPORTED_EXPRESSION',paste('no scalar realization for',tag))
      k<-sl_i3_path(form,id);sl_b4_require(k %in% names(catalog),'UNSUPPORTED_OPERATION',paste(form,id))
      op<-catalog[[k]];sl_b4_require(identical(op$signature,sl_c_lookup(c0,form,id)),'CONTRACT_REVISION','backend signature mismatch')
      tag<-'operation'
    }
    list(tag=tag,type=s$type,span=x$span,literal=literal,name=name,op=op,children=children,local_violation=local_violation)
  }
  s<-sl_c_infer(ast,env,c0);list(static=s,plan=build(ast,s))
}
# Sufficient, not necessary, exactness witness for bounded dyadic operands.
# n,d <= 2^26, d a power of two. Cross products <= 2^52, sums <= 2^53.
# This never promotes a rounded operand into an exact-source value.
sl_b4_small_dyadic <- function(x){
  if(!is.finite(x))return(NULL)
  d<-1;z<-x
  for(i in 0:26){
    if(abs(z)>2^26)return(NULL)
    if(z==trunc(z))return(c(z,d))
    z<-z*2;d<-d*2
  };NULL
}
sl_b4_power_two <- function(d){if(d<1||d!=trunc(d))return(FALSE);while(d>1&&d%%2==0)d<-d/2;d==1}
sl_b4_exact_arithmetic <- function(op,x,y,z){
  a<-sl_b4_small_dyadic(x);b<-sl_b4_small_dyadic(y)
  if(is.null(a)||is.null(b)||!is.finite(z))return(FALSE)
  if(op=='+'){n<-a[1]*b[2]+b[1]*a[2];d<-a[2]*b[2]}
  else if(op=='-'){n<-a[1]*b[2]-b[1]*a[2];d<-a[2]*b[2]}
  else if(op=='*'){n<-a[1]*b[1];d<-a[2]*b[2]}
  else if(op=='/'){
    if(b[1]==0)return(FALSE);n<-a[1]*b[2]*sign(b[1]);d<-a[2]*abs(b[1])
  }else return(FALSE)
  if(sl_b4_power_two(d))return(z==n/d)
  # Integer quotient proof: z*d bounded by 2^52, hence exact if integral.
  if(z==trunc(z)&&abs(z)<=2^52/d)return(z*d==n)
  FALSE
}
sl_b4_exact_power <- function(x,y,z){
  if(y!=trunc(y)||abs(y)>32||!is.finite(z))return(FALSE)
  w<-1
  for(i in seq_len(as.integer(abs(y)))){v<-w*x;if(!sl_b4_exact_arithmetic('*',w,x,v))return(FALSE);w<-v}
  if(y<0)return(sl_b4_exact_arithmetic('/',1,w,z));w==z
}
# All primitive outputs are I4A native payloads. 'exact_on_inputs' is an
# additional sufficient witness relative to admitted input values, not truth.
sl_b4_exact_result <- function(form,id,x,z,exact){
  if(!all(exact))return(FALSE)
  if(form=='unary'||(form=='call'&&id=='abs'))return(TRUE)
  if(form=='binary'&&id %in% c('+','-','*','/'))return(sl_b4_exact_arithmetic(id,x[[1]],x[[2]],z))
  if(form=='binary'&&id=='^')return(sl_b4_exact_power(x[[1]],x[[2]],z))
  if(form=='call'&&id=='sqrt')return(sl_b4_exact_arithmetic('*',z,z,x[[1]]))
  if(form=='call'&&id=='log')return(x[[1]]==1&&z==0)
  if(form=='call'&&id=='exp')return(x[[1]]==0&&z==1)
  FALSE
}
# C2.2: shared primitive guard and arithmetic; callers retain their trace,
# carrier, provenance, and signed-zero conventions. Exactness remains sufficient,
# not a general certified error bound. No registry or applicability expansion.
sl_c2_primitive_guard <- function(form,op,x,exact){
  a<-x[[1L]];b<-if(length(x)==2L)x[[2L]]else NULL
  comparison<-form=='binary'&&op %in% c('<','<=','>','>=','==','!=')
  if(comparison&&!all(exact))return(list(code='UNRESOLVED_COMPARISON',detail='no exact-on-inputs comparison witness',diagnostic=FALSE))
  invalid<-(form=='binary'&&op=='/'&&b==0)||(form=='binary'&&op=='^'&&((a==0&&b<=0)||(a<0&&b!=trunc(b))))||(form=='call'&&op=='sqrt'&&a<0)||(form=='call'&&op=='log'&&a<=0)
  if(invalid){
    if(all(exact))return(list(code='MATHEMATICAL_DOMAIN',detail=paste('undefined',op),diagnostic=TRUE))
    return(list(code='UNRESOLVED_DOMAIN',detail='represented operand violates domain; source-exactness not established',diagnostic=FALSE))
  }
  if(form=='binary'&&op=='^'&&a<=0&&!exact[2L])return(list(code='UNRESOLVED_DOMAIN',detail='nonpositive base requires exact exponent evidence',diagnostic=FALSE))
  NULL
}
sl_c2_primitive_value <- function(form,op,x,exact,canonical_zero=FALSE){
  a<-x[[1L]];b<-if(length(x)==2L)x[[2L]]else NULL
  z<-suppressWarnings(if(form=='unary')switch(op,'+'=+a,'-'= -a,'not'=!a)else if(form=='call')switch(op,sqrt=sqrt(a),log=log(a),exp=exp(a),abs=abs(a))else switch(op,'+'=a+b,'-'=a-b,'*'=a*b,'/'=a/b,'^'=a^b,'<'=a<b,'<='=a<=b,'>'=a>b,'>='=a>=b,'=='=a==b,'!='=a!=b))
  if(!is.finite(z))return(list(code='NONFINITE_REPRESENTATION',detail='primitive produced nonfinite payload'))
  if(!is.logical(z)&&z==0&&((form=='call'&&op=='exp')||(form=='binary'&&op %in% c('*','/')&&a!=0&&b!=0)||(form=='binary'&&op=='^'&&a!=0)))return(list(code='NONZERO_UNDERFLOW',detail='nonzero represented-input result rounded to zero'))
  if(canonical_zero&&!is.logical(z)&&z==0)z<-0
  comparison<-form=='binary'&&op %in% c('<','<=','>','>=','==','!=')
  list(value=z,exact=comparison||is.logical(z)||sl_b4_exact_result(form,op,x,z,exact))
}
sl_b4_result <- function(out,evidence='none') list(out=out,evidence=evidence)
sl_b4_decode <- function(r){a<-r$out$payload$items[[1L]];if(a$kind=='boolean')a$value else sl_a4_unhex(a$bits)}
sl_b4_evaluate <- function(text,profile,env=list(),store=list(),id='expression'){
  trace<-list();static<-NULL
  emit<-function(event,node,details=list())trace[[length(trace)+1L]]<<-list(event=event,span=node$span,details=details)
  diag<-function(code,msg) sl_a4_guard(function()sl_b4_fail(code,msg))
  absent<-function(t,code,detail)sl_a4_unavailable(t,code,sl_a4_provenance(id,'scalar_operation'),detail)
  wrap<-function(out,evidence='none')sl_b4_result(out,if(out$status=='Available')evidence else 'none')
  finish<-function(r)sl_i3_canonical(list(schema='SimLang-I4B-evaluation-v0.1',status=r$out$status,outcome=r$out,evidence=r$evidence,static=static,trace=trace,backend='R-scalar-binary64-r1',scientific_admission='not_established',dispatch_authorized=FALSE))
  main<-function(){
    id<-sl_i3_id(id);text<-sl_i3_text(text);sl_b4_map(env);sl_b4_map(store)
    for(b in env){sl_i3_fields(b,c('type','value','authorized','capability'));sl_b4_scalar_type(b$type);sl_b4_require(is.null(b$value),'STATIC_VALUE','no caller-supplied static value premises');sl_b4_binding(b$type,b$authorized,b$capability)}
    sl_b4_require(all(names(store) %in% names(env)),'STORE','undeclared store slot')
    ast<-sl_parse(charToRaw(enc2utf8(text)),profile,'expression')$tree
    plan<-sl_b4_compile(ast,env);static<<-plan$static
    propagate<-function(node,rs){
      for(r in rs)if(r$out$status=='Diagnostic')return(r)
      bad<-which(vapply(rs,function(r)r$out$status=='Unavailable',logical(1)))
      if(!length(bad))return(NULL)
      reasons<-list();for(j in bad)for(reason in rs[[j]]$out$reasons)reasons[[length(reasons)+1L]]<-list(code=reason$code,detail=reason$detail,operand=as.integer(j),source=rs[[j]]$out$provenance,prior=reason)
      z<-sl_i3_canonical(list(schema='SimLang-I4A-outcome-v0.1',status='Unavailable',type=node$type,reasons=reasons,provenance=sl_a4_provenance(id,'scalar_operation')))
      wrap(z)
    }
    value<-function(node,z,evidence){
      v<-sl_a4_realize(node$type,list(z),'native',id)
      # Computed payloads must not be passed back as I4A native inputs and
      # accidentally regain exact-on-inputs evidence. Rebinding is deferred.
      if(v$status=='Available')v$provenance$origin<-'scalar_operation'
      wrap(v,evidence)
    }
    run<-function(node){
      t<-node$type;tag<-node$tag
      if(tag %in% c('number','boolean')){
        emit('literal',node);z<-sl_a4_realize(t,list(node$literal),'literal',id)
        return(wrap(z,if(z$status=='Available'&&z$payload$items[[1L]]$relation=='exact')'exact_on_inputs'else'rounded_unbounded'))
      }
      if(tag=='name'){
        n<-node$name;emit('lookup',node,list(name=n));if(!n %in% names(store))return(wrap(diag('STORE_MISSING',paste('no recorded result for',n))))
        z<-store[[n]]
        if(!is.list(z))return(wrap(diag('STORE_INTEGRITY','outcome record required')))
        if(identical(z$status,'Available')){
          z<-sl_a4_check_available(z,t);return(wrap(z,if(z$status=='Available'&&z$payload$items[[1L]]$relation %in% c('exact','native_only'))'exact_on_inputs'else'rounded_unbounded'))
        }
        # Only explicit typed absence records from frozen I4A are admitted as
        # unavailable store inputs in this profile. Other origins are refused.
        if(identical(z$status,'Unavailable')&&length(z$reasons)==1L){
          q<-sl_a4_absent(t,z$provenance$id,z$reasons[[1L]]$code)
          if(identical(z,q))return(wrap(z))
        }
        return(wrap(diag('STORE_INTEGRITY',paste('unadmitted store outcome',n))))
      }
      form<-node$op$signature$form;op<-node$op$signature$id;key<-node$op$key
      if(op %in% c('and','or')&&form=='binary'){
        a<-run(node$children[[1L]]);p<-propagate(node,list(a));if(!is.null(p)){emit('guard_blocked',node,list(key=key));return(p)}
        x<-sl_b4_decode(a);sl_b4_require(is.logical(x),'BOOLEAN_TYPE','Boolean guard required')
        if((op=='and'&&!x)||(op=='or'&&x)){emit('short_circuit',node,list(key=key,skipped=node$children[[2L]]$span));return(value(node,x,'exact_on_inputs'))}
        emit('guard_selected',node,list(key=key));b<-run(node$children[[2L]]);p<-propagate(node,list(b));if(!is.null(p))return(p)
        return(value(node,sl_b4_decode(b),'exact_on_inputs'))
      }
      rs<-lapply(node$children,run);p<-propagate(node,rs);if(!is.null(p)){emit('not_invoked',node,list(key=key));return(p)}
      x<-lapply(rs,sl_b4_decode);exact<-vapply(rs,function(r)r$evidence=='exact_on_inputs',logical(1));a<-x[[1L]];b<-if(length(x)==2L)x[[2L]]else NULL
      emit('operation_check',node,list(key=key,exact_source_violation=node$local_violation))
      if(node$local_violation)return(wrap(diag('MATHEMATICAL_DOMAIN',paste('exact source violates domain of',op))))
      guard<-sl_c2_primitive_guard(form,op,x,exact)
      if(!is.null(guard)){
        if(guard$diagnostic)return(wrap(diag(guard$code,guard$detail)))
        return(wrap(absent(t,guard$code,guard$detail)))
      }
      emit('invoke',node,list(key=key,backend=node$op$backend))
      result<-sl_c2_primitive_value(form,op,x,exact)
      if(!is.null(result$code))return(wrap(absent(t,result$code,result$detail)))
      z<-result$value
      if(!sl_a4_native_domain(t$domain,z))return(wrap(absent(t,'REALIZED_DOMAIN','primitive payload outside inferred result carrier')))
      proof<-result$exact
      value(node,z,if(proof)'exact_on_inputs'else'rounded_unbounded')
    }
    run(plan$plan)
  }
  r<-tryCatch(main(),error=function(e)wrap(diag(if(is.null(e$code))'INTERNAL_ERROR'else e$code,conditionMessage(e))))
  finish(r)
}
