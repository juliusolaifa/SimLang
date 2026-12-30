# I5C: fixed-consumption scalar-law sampling. No ambient RNG, scientific
# admission, unrestricted descriptor ingestion, or mutable stream ownership.
sl_5c_profile <- function()sl_installed_profile()
sl_5c_algorithms <- c(Normal='normal-box-muller-cos-two-uniform-r1',Bernoulli='bernoulli-strict-grid-threshold-r1',PointMass='point-mass-scalar-zero-step-r1')
sl_5c_backend <- 'R-scalar-law-sampling-r1'
sl_5c_need <- sl_5a_need
# C2.5: internal sampler profile registry, separate from mathematical laws.
# Algorithm strings and consumption rules are the frozen existing contracts.
# A profile record is not an allocation, parameter check, or dispatch grant.
sl_c2_sampler_registry <- function(){
  entry<-function(law,algorithm,scope,steps,route){
    sig<-sl_c2_lookup('call',law,'r1','I3C')
    list(key=sl_key('operation',sl_i3_path('call',law),sig$revision),
      algorithm=algorithm,scope=scope,steps=steps,route=route,
      dispatch_authorized=FALSE,scientific_admission=FALSE)
  }
  list(
    scalar_normal=entry('Normal',unname(sl_5c_algorithms[['Normal']]),'scalar_exact_parameter_descriptor',2L,'I5C'),
    scalar_bernoulli=entry('Bernoulli',unname(sl_5c_algorithms[['Bernoulli']]),'scalar_exact_parameter_descriptor','zero_at_endpoints_else_one','I5C'),
    scalar_point_mass=entry('PointMass',unname(sl_5c_algorithms[['PointMass']]),'scalar_exact_parameter_descriptor',0L,'I5C'),
    standard_normal=entry('Normal','standard-normal-scalar-r1','standard_scalar',2L,'W3C2'),
    identity_mvnormal=entry('MVNormal','identity-mvnormal-independent-components-row-major-r1','zero_mean_identity_covariance',2L,'W3C2'),
    student_t3=entry('StudentT','student-t3-four-independent-normal-ratio-r1','df_exactly_three',8L,'W3D2'),
    empirical_indices=list(key=NULL,algorithm='W4B2-empirical-index-v0.1',
      scope='registered_W4B_procedure_only',steps=4L,route='W4B2',
      dispatch_authorized=FALSE,scientific_admission=FALSE))
}
sl_c2_sampler_profile <- function(id){
  r<-sl_c2_sampler_registry()
  sl_5c_need(is.character(id)&&length(id)==1L&&!is.na(id)&&id %in% names(r),
    'UNSUPPORTED_SAMPLER_PROFILE','exact registered sampler profile required')
  r[[id]]
}
sl_c2_scalar_sampler <- function(law){
  id<-switch(law,Normal='scalar_normal',Bernoulli='scalar_bernoulli',PointMass='scalar_point_mass',NULL)
  sl_5c_need(!is.null(id),'UNSUPPORTED_LAW','no registered sampler for this law')
  sl_c2_sampler_profile(id)
}
sl_c2_scalar_steps <- function(law,p=NULL){
  s<-sl_c2_scalar_sampler(law)
  if(law=='Bernoulli')return(if(p==0||p==1)0L else 1L)
  s$steps
}
# k/(m1+1) < p iff k <= ceil(p*(m1+1))-1. Compute the cutoff
# exactly from p's dyadic significand and exponent, without rounding p*D.
# Digit multiply by D < 2^32: temporary integer < 10*D < 2^36;
# division by ten cannot cross an integer (distance >= .1, error < 2^-20).
sl_5c_cutoff <- function(p){
  sl_5c_need(is.double(p)&&sl_a4_native_domain('Probability',p),'PARAMETER','finite binary64 probability required')
  if(p==0)return(0.0)
  q<-sl_a4_components(p)
  z<-sl_a4_scaled_digits(sl_a4_mul_digits(sl_a4_significand_digits(q$m),sl_5b_m[[1L]]+1),q$e)
  n<-nchar(z$digits,type='bytes')+z$exponent
  if(n<=0L)return(0.0)
  s<-substr(z$digits,1L,n);k<-0.0
  for(d in as.integer(charToRaw(s))-48L)k<-10*k+d
  if(n>nchar(z$digits,type='bytes'))k<-k*10^(n-nchar(z$digits,type='bytes'))
  # Canonical digits have no trailing zeros: negative exponent means fractional.
  if(z$exponent>=0L)k<-k-1
  sl_5c_need(k>=0&&k<=sl_5b_m[[1L]]&&k==floor(k),'INTERNAL_ERROR','cutoff outside grid')
  k
}
# Reconstruct the law from source and checked I4E session; never trust a raw
# descriptor or external dispatch/admission flag. Source-level types may include
# parameter ASTs; sampling contract uses the law key and exact represented values.
sl_5c_plan <- function(session,source,profile=sl_5c_profile()){
  source<-sl_i3_text(source)
  r<-sl_e4_evaluate(session,source,profile,id='sampling-law')
  sl_5c_plan_result_local(session,source,r)
}
# Internal common law validation. Call only on fresh source evaluation
# inside a replay-checked interpreter, never on caller-supplied results.
sl_5c_plan_result_local <- function(session,source,r){
  if(r$status!='Available'){
    code<-if(r$status=='Diagnostic')r$outcome$code else r$outcome$reasons[[1L]]$code
    stop(structure(list(message='law realization is not Available; no random steps taken',call=NULL,code=code,law_result=r),class=c('simlang_i5c_law_error','error','condition')))
  }
  t<-r$outcome$type;l<-r$outcome$payload
  sl_5c_need(identical(t$kind,'distribution')&&identical(l$kind,'law_descriptor'),'NOT_LAW','distribution descriptor required')
  sl_5c_need(t$law %in% names(sl_5c_algorithms),'UNSUPPORTED_LAW','no registered sampler for this law')
  sl_5c_need(identical(r$scientific_admission,'not_established')&&identical(r$dispatch_authorized,FALSE)&&identical(l$sampling_authorized,FALSE)&&sl_d4_exact(r),'LAW_EVIDENCE','replayed exact-on-inputs law descriptor required')
  sig<-sl_c_lookup(sl_c_catalog(),'call',t$law)
  sl_5c_need(identical(l$signature,sl_i3_canonical(sig))&&identical(l$key,sl_i3_canonical(sl_key('operation',sl_i3_path('call',t$law),sig$revision)))&&identical(l$sample,t$sample)&&identical(l$support,t$support)&&identical(l$dependence,t$dependence),'LAW_CONTRACT','frozen law signature required')
  sl_5c_need(identical(t$sample$kind,'scalar'),'UNSUPPORTED_CARRIER','scalar sample carrier only')
  sl_c4_type(t$sample)
  names0<-unlist(sig$parameters,use.names=FALSE)
  sl_5c_need(setequal(names0,names(l$parameters)),'LAW_CONTRACT','parameter inventory differs')
  parts<-list('SimLang-I5C-sampler-contract-v0.1',sl_5c_backend,sl_5b_backend,unname(sl_5c_algorithms[[t$law]]),sl_key_token(l$key),t$sample$domain)
  for(j in seq_along(names0)){
    nm<-names0[[j]];o<-l$parameters[[nm]];d<-sig$domains[[j]]
    sl_5c_need(o$status=='Available'&&o$type$kind=='scalar'&&length(o$payload$items)==1L,'LAW_PARAMETER','scalar parameter required')
    x<-sl_c4_items(o)[[1L]];d0<-if(d=='AdmittedCarrier')o$type$domain else d
    sl_5c_need(sl_a4_native_domain(d0,x),'LAW_PARAMETER','represented parameter outside domain')
    parts<-c(parts,list(nm,o$type$domain,if(is.logical(x))if(x)'true'else'false'else sl_a4_hex(x)))
  }
  p<-if(t$law=='Bernoulli')sl_c4_items(l$parameters$p)[[1L]]else NULL
  steps<-sl_c2_scalar_steps(t$law,p)
  sl_i3_canonical(list(schema='SimLang-I5C-plan-v0.1',backend=sl_5c_backend,session=session,source=source,law=r,algorithm=unname(sl_5c_algorithms[[t$law]]),contract=do.call(sl_i3_path,parts),steps_per_sample=steps,scientific_admission='not_established'))
}
sl_5c_check_plan <- function(plan,profile=sl_5c_profile()){
  sl_i3_fields(plan,c('schema','backend','session','source','law','algorithm','contract','steps_per_sample','scientific_admission'))
  q<-sl_5c_plan(plan$session,plan$source,profile)
  sl_5c_need(identical(plan,q),'PLAN_INTEGRITY','plan differs from source replay');q
}
# A fixed two-uniform transform per output; no second variate cache. Finite
# floating-point computation only. Not a certified error bound or exact law.
sl_5c_normal <- function(mu,var,u,v){
  sl_5c_need(sl_a4_native_domain('Real',mu)&&sl_a4_native_domain('PositiveReal',var)&&is.finite(u)&&is.finite(v)&&u>0&&u<1&&v>0&&v<1,'PARAMETER','valid Normal parameters and open uniforms required')
  z<-sqrt(-2*log(u))*cos((2*pi)*v);shift<-sqrt(var)*z
  if(!is.finite(shift))return(list(code='NONFINITE_REPRESENTATION'))
  if(shift==0&&z!=0)return(list(code='NONZERO_UNDERFLOW'))
  x<-mu+shift
  if(!is.finite(x))return(list(code='NONFINITE_REPRESENTATION'))
  list(value=if(x==0)0.0 else x)
}
# New sample record deliberately not an I4A native input. Output is atomic:
# the full fixed batch of primitive steps is consumed before transformation;
# if transformation fails no partial sample escapes, successor is retained.
sl_5c_sample <- function(reg,cursor,plan,n,profile=sl_5c_profile()){
  n<-sl_5a_int(n,0L,50000L);plan<-sl_5c_check_plan(plan,profile)
  cursor<-sl_5b_check(reg,cursor)
  sl_5c_need(identical(cursor$record$request$contract,plan$contract),'CONTRACT','sampling plan differs from allocation contract')
  k<-as.integer(n*plan$steps_per_sample)
  sl_5c_need(k<=cursor$record$request$budget-cursor$used,'BUDGET','primitive-step budget exhausted before sampling')
  b<-sl_5b_draw(reg,cursor,k)
  sl_5c_sample_local(cursor,plan,n,k,b)
}
# Internal only: source-validated law and locally generated exact cursor batch.
sl_5c_sample_local <- function(cursor,plan,n,k,b){
  l<-plan$law$outcome$payload;t<-l$sample;law<-plan$law$outcome$type$law
  param<-function(nm)sl_c4_items(l$parameters[[nm]])[[1L]]
  items<-vector('list',n);code<-NULL;failed<-NULL
  if(law=='Normal'){mu<-param('mean');var<-param('variance')}
  if(law=='Bernoulli'){p<-param('p');cut<-sl_5c_cutoff(p)}
  if(law=='PointMass')x0<-param('x')
  for(i in seq_len(n)){
    if(law=='Normal'){
      z<-sl_5c_normal(mu,var,b$uniforms[[2L*i-1L]],b$uniforms[[2L*i]])
      if(!is.null(z$code)){code<-z$code;failed<-i;break};x<-z$value
    }else if(law=='Bernoulli'){x<-if(p==0||p==1)p else as.double(b$numerators[[i]]<=cut)}else{x<-x0}
    if(!sl_a4_native_domain(t$domain,x)){code<-'REALIZED_DOMAIN';failed<-i;break}
    items[[i]]<-if(is.logical(x))list(kind='boolean',value=x)else list(kind='binary64',bits=sl_a4_hex(x))
  }
  status<-if(is.null(code))'Available'else'Unavailable'
  # An ordered batch has a leading draw axis, including length zero or one.
  # Mathematical carrier and represented-law evidence do not grant admission.
  type<-sl_c_type(t$domain,list(sl_c_dim(n)))
  payload<-if(status=='Available')sl_i3_canonical(list(kind='sample_batch',shape=list(n),order='row-major',items=items))else NULL
  list(schema='SimLang-I5C-sample-v0.1',status=status,code=code,failed_index=failed,backend=sl_5c_backend,numerical_environment=list(R=R.version.string,platform=R.version$platform,arch=R.version$arch),algorithm=plan$algorithm,contract=plan$contract,law=plan$law,type=type,count=n,payload=payload,primitive_steps=k,numerators=b$numerators,start=cursor,cursor=b$cursor,evidence=if(law=='Normal')'binary64_transform_unbounded'else if(law=='Bernoulli')'exact_represented_grid_decision'else 'deterministic_represented_point_mass',scientific_admission='not_established')
}
sl_5c_replay <- function(reg,plan,result,profile=sl_5c_profile()){
  sl_5c_need(is.list(result)&&identical(result$schema,'SimLang-I5C-sample-v0.1'),'SAMPLE_INTEGRITY','sample record required')
  z<-sl_5c_sample(reg,result$start,plan,result$count,profile)
  sl_5c_need(identical(result,z),'SAMPLE_INTEGRITY','sample record differs from deterministic replay');z
}
