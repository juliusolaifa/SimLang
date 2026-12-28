# I4A runtime carriers. No expression evaluation, sampling, or scientific admission.
# Binary64 payloads are endian-independent lowercase hex, not R doubles in the IR.
sl_a4_fail <- function(code,msg) stop(structure(list(message=msg,call=NULL,code=code),class=c('simlang_i4a_error','error','condition')))
sl_a4_require <- function(ok,code,msg) if(!isTRUE(ok))sl_a4_fail(code,msg)
sl_a4_text <- function(x) sl_i3_id(x)
sl_a4_seq <- function(x) is.list(x)&&is.null(attributes(x))
sl_a4_guard <- function(f) tryCatch(f(),error=function(e)sl_i3_canonical(list(schema='SimLang-I4A-outcome-v0.1',status='Diagnostic',code=if(is.null(e$code))'INTERNAL_ERROR'else e$code,context=list(message=conditionMessage(e)))))
sl_a4_platform <- function() identical(.Machine$double.base,2L)||.Machine$double.base==2
sl_a4_binary64 <- function() isTRUE(sl_a4_platform()&&.Machine$double.digits==53&&.Machine$double.max.exp==1024&&.Machine$double.min.exp== -1022&&identical(as.integer(writeBin(1,raw(),size=8,endian='big')),c(63L,240L,0L,0L,0L,0L,0L,0L)))
sl_a4_hex <- function(x) paste(sprintf('%02x',as.integer(writeBin(as.double(x),raw(),size=8,endian='big'))),collapse='')
sl_a4_unhex <- function(s) {
  s<-sl_a4_text(s);sl_a4_require(grepl('^[0-9a-f]{16}$',s),'PAYLOAD','expected canonical 16-digit binary64 hex')
  b<-as.raw(strtoi(substring(s,seq(1,15,2),seq(2,16,2)),16L));readBin(b,'double',n=1L,size=8L,endian='big')
}
# Exact decimal expansion of the stored dyadic. No tolerance or round-trip
# formatting test. Each decimal digit multiply is an exact small integer.
sl_a4_mul_digits <- function(d,k) {
  carry<-0
  for(i in seq_along(d)){a<-d[i]*k+carry;carry<-floor(a/10);d[i]<-as.integer(a-10*carry)}
  while(carry>0){q<-floor(carry/10);d<-c(d,as.integer(carry-10*q));carry<-q};d
}
# Decode a positive finite encoding into its exact integer significand and
# binary exponent. Zero shares the subnormal spacing, 2^-1074.
sl_a4_components <- function(x) {
  b<-as.integer(writeBin(x,raw(),size=8L,endian='big'))
  eb<-(b[1]%%128L)*16L+b[2]%/%16L
  m<-as.double(b[2]%%16L);for(i in 3:8)m<-m*256+b[i]
  if(eb!=0L)m<-m+2^52
  list(m=m,e=if(eb==0L) -1074L else as.integer(eb-1023L-52L))
}
sl_a4_significand_digits <- function(m) rev(as.integer(strsplit(sprintf('%.0f',m),'',fixed=TRUE)[[1L]]))
sl_a4_scaled_digits <- function(d,e,sign=1L) {
  # All digit operations use exact integers below 10^8.
  left<-abs(e);base<-if(e>0L)2 else 5;step<-if(e>0L)20L else 10L
  while(left>0L){k<-min(left,step);d<-sl_a4_mul_digits(d,base^k);left<-left-k}
  p<-min(e,0L);while(length(d)>1L&&d[1L]==0L){d<-d[-1L];p<-p+1L}
  list(sign=sign,digits=paste(rev(d),collapse=''),exponent=as.integer(p))
}
sl_a4_dyadic_decimal <- function(x) {
  sl_a4_require(is.double(x)&&length(x)==1L&&is.finite(x),'PAYLOAD','finite binary64 required')
  if(x==0)return(list(sign=0L,digits='0',exponent=0L))
  q<-sl_a4_components(x)
  sl_a4_scaled_digits(sl_a4_significand_digits(q$m),q$e,if(x<0) -1L else 1L)
}
# Compare nonnegative canonical decimal descriptors without floating conversion,
# locale-sensitive lexical order, or expansion by the source exponent.
sl_a4_decimal_cmp <- function(a,b) {
  if(a$sign==0L||b$sign==0L)return(sign(a$sign-b$sign))
  na<-nchar(a$digits,type='bytes');nb<-nchar(b$digits,type='bytes')
  k<-sign((na+a$exponent)-(nb+b$exponent));if(k!=0)return(k)
  n<-min(na,nb);u<-as.integer(charToRaw(substr(a$digits,1L,n)));v<-as.integer(charToRaw(substr(b$digits,1L,n)))
  j<-which(u!=v);if(length(j))return(sign(u[j[1L]]-v[j[1L]]))
  # Canonical nonzero digits have no trailing zeros. A longer equal-prefix
  # significand is strictly larger when the decimal orders coincide.
  sign(na-nb)
}
sl_a4_pos_bytes <- function(x) as.integer(writeBin(x,raw(),size=8L,endian='big'))
sl_a4_from_bytes <- function(b) readBin(as.raw(b),'double',n=1L,size=8L,endian='big')
sl_a4_neighbor <- function(x,up) {
  b<-sl_a4_pos_bytes(x);delta<-if(up)1L else -1L
  for(i in 8:1){k<-b[i]+delta;if(k>=0L&&k<=255L){b[i]<-k;break};b[i]<-if(up)0L else 255L}
  sl_a4_from_bytes(b)
}
sl_a4_even <- function(x) sl_a4_pos_bytes(x)[8L]%%2L==0L
# Midpoint from a lower finite encoding and its next encoding. The upper
# overflow endpoint is the virtual 2^1024. (2*m+1) is formed as digits,
# never rounded to a binary64 integer when it needs 54 bits.
sl_a4_upper_midpoint <- function(x) {
  q<-sl_a4_components(x);d<-sl_a4_mul_digits(sl_a4_significand_digits(q$m),2)
  d[1L]<-d[1L]+1L # even least-significant digit <= 8
  sl_a4_scaled_digits(d,q$e-1L)
}
# Exact fallback: greedily find the greatest nonnegative finite encoding
# not exceeding the source, using the order of positive IEEE encodings.
sl_a4_floor_exact <- function(z) {
  b<-integer(8L)
  for(i in seq_len(8L))for(k in (if(i==1L)6:0 else 7:0)){
    trial<-b;trial[i]<-trial[i]+as.integer(2^k);x<-sl_a4_from_bytes(trial)
    if(is.finite(x)&&sl_a4_decimal_cmp(z,sl_a4_dyadic_decimal(x))>=0)b<-trial
  }
  sl_a4_from_bytes(b)
}
# Host parsing supplies a seed only, never an accepted rounding decision.
# Check the exact neighboring midpoint and parity. An arbitrarily inaccurate
# seed cannot change the result: bounded local correction falls back to the
# exact monotone encoding search. All comparisons use the original decimal.
sl_a4_round_positive <- function(z,seed=NULL) {
  if(z$sign==0L)return(0.0)
  sl_a4_require(z$sign==1L,'DECIMAL','positive magnitude required')
  if(is.null(seed))seed<-suppressWarnings(as.numeric(paste0(z$digits,'e',z$exponent)))
  x<-if(is.na(seed)||seed<0)0.0 else if(!is.finite(seed)).Machine$double.xmax else as.double(seed)
  for(i in seq_len(4L)){
    c<-sl_a4_decimal_cmp(z,sl_a4_dyadic_decimal(x));if(c==0)return(x)
    if(c>0){
      m<-sl_a4_decimal_cmp(z,sl_a4_upper_midpoint(x))
      if(m<0||(m==0&&sl_a4_even(x)))return(x)
      y<-sl_a4_neighbor(x,TRUE);if(!is.finite(y)||m==0)return(y);x<-y
    }else{
      y<-sl_a4_neighbor(x,FALSE);m<-sl_a4_decimal_cmp(z,sl_a4_upper_midpoint(y))
      if(m>0||(m==0&&sl_a4_even(x)))return(x)
      if(m==0)return(y);x<-y
    }
  }
  x<-sl_a4_floor_exact(z);m<-sl_a4_decimal_cmp(z,sl_a4_upper_midpoint(x))
  if(m<0||(m==0&&sl_a4_even(x)))x else sl_a4_neighbor(x,TRUE)
}
sl_a4_round_decimal <- function(z) {
  s<-z$sign;if(s==0L)return(0.0) # canonical mathematical literal zero
  z$sign<-1L;y<-sl_a4_round_positive(z);if(s<0L) -y else y
}
# Validate canonical scientific descriptors against the exact frozen registry.
# The returned carrier does not grant permission to erase or use a role.
sl_a4_carrier <- function(type,registry=NULL) {
  sl_a4_require(is.list(type)&&identical(type,sl_i3_canonical(type)),'TYPE','canonical type descriptor required')
  if(identical(type$schema,'SimLang-I3D-role-v0.1')){
    sl_a4_require(!is.null(registry),'ROLE_REGISTRY','exact registry required for role');sl_d_role_check(registry,type);return(type$carrier)
  }
  sl_a4_require(is.character(type$kind)&&length(type$kind)==1L&&!is.na(type$kind),'TYPE','missing carrier kind')
  type
}
sl_a4_profile <- function(t) {
  if(!t$kind %in% c('scalar','array'))return('unsupported')
  sl_i3_fields(t,c('kind','carrier','domain','dimensions'))
  sl_a4_require(identical(t$kind,t$carrier)&&sl_a4_seq(t$dimensions),'TYPE','invalid mathematical carrier')
  sl_a4_require(is.character(t$domain)&&length(t$domain)==1L&&!is.na(t$domain)&&t$domain %in% c(sl_b_domains,'PSD','PD','Symmetric','Simplex'),'TYPE','unknown domain')
  if(t$kind=='scalar'){
    sl_a4_require(!length(t$dimensions)&&t$domain %in% sl_b_domains,'TYPE','invalid scalar type');return('supported')
  }
  sl_a4_require(length(t$dimensions)>0L,'TYPE','array rank must be positive')
  for(d in t$dimensions){
    sl_i3_fields(d,c('expression','dependencies','positive','status','value'))
    sl_a4_require(is.logical(d$positive)&&length(d$positive)==1L&&!is.na(d$positive)&&d$status %in% c('satisfied','unresolved'),'TYPE','invalid dimension descriptor')
    if(d$status=='satisfied')sl_a4_require(is.integer(d$value)&&length(d$value)==1L&&!is.na(d$value)&&d$value>=0L&&(!d$positive||d$value>0L),'TYPE','invalid resolved extent') else sl_a4_require(is.null(d$value),'TYPE','unresolved extent must not contain value')
  }
  if(t$domain %in% c('PSD','PD','Symmetric','Simplex','Probability'))return('unsupported')
  if(any(vapply(t$dimensions,function(d)d$status!='satisfied',logical(1))))return('unresolved')
  'supported'
}
sl_a4_provenance <- function(id,origin) sl_i3_canonical(list(id=sl_a4_text(id),origin=origin,backend='R-binary64-r2',scientific_admission='not_established'))
sl_a4_unavailable <- function(type,code,provenance,detail) sl_i3_canonical(list(schema='SimLang-I4A-outcome-v0.1',status='Unavailable',type=type,reasons=list(list(code=code,detail=detail)),provenance=provenance))
sl_a4_available <- function(type,payload,provenance) sl_i3_canonical(list(schema='SimLang-I4A-outcome-v0.1',status='Available',type=type,payload=payload,provenance=provenance))
sl_a4_native_domain <- function(d,x){
  if(d=='Boolean')return(is.logical(x)&&length(x)==1L&&!is.na(x)&&is.null(attributes(x)))
  if(!(is.double(x)||is.integer(x))||length(x)!=1L||!is.null(attributes(x))||!is.finite(x))return(FALSE)
  integer<-x==trunc(x)
  switch(d,Real=TRUE,Rational=TRUE,PositiveReal=x>0,NonnegativeReal=x>=0,Integer=integer,Natural=integer&&x>=0,PositiveInteger=integer&&x>0,Probability=x>=0&&x<=1,FALSE)
}
# Input is an explicit literal or an already realized host scalar. The two
# origins are not interchangeable. Literal domain checks precede conversion.
sl_a4_item <- function(d,x,origin){
  if(origin=='literal'){
    sl_a4_require((is.character(x)||is.logical(x))&&length(x)==1L&&!is.na(x)&&is.null(attributes(x)),'INPUT','literal string or Boolean required')
    v<-sl_b_scalar(x);r<-sl_b_scalar_check(d,v)
    if(r$status=='violated')sl_a4_fail('TYPE_MISMATCH',r$reason)
    if(r$status!='satisfied')return(list(code='EXACT_SOURCE_UNRESOLVED'))
    if(d=='Boolean')return(list(item=list(kind='boolean',value=x,source=x,relation='exact')))
    y<-sl_a4_round_decimal(v$exact)
    if(!is.finite(y))return(list(code='NONFINITE_REPRESENTATION'))
    if(y==0&&v$exact$sign!=0L)return(list(code='NONZERO_UNDERFLOW'))
    exact<-identical(sl_a4_dyadic_decimal(y),v$exact)
    if(d %in% c('Integer','Natural','PositiveInteger')&&!exact)return(list(code='INTEGER_ROUNDING'))
    if(!sl_a4_native_domain(d,y))return(list(code='REALIZED_DOMAIN'))
    return(list(item=list(kind='binary64',bits=sl_a4_hex(y),source=v$literal,relation=if(exact)'exact'else'rounded_unbounded')))
  }
  sl_a4_require((is.double(x)||is.integer(x)||is.logical(x))&&length(x)==1L&&is.null(attributes(x)),'INPUT','attribute-free native scalar required')
  sl_a4_require(if(d=='Boolean')is.logical(x)else !is.logical(x),'TYPE_MISMATCH','native Boolean and numeric carriers differ')
  if(is.na(x)&&!is.nan(x))return(list(code='MISSING_NATIVE_VALUE'))
  if(!is.finite(x))return(list(code='NONFINITE_REPRESENTATION'))
  sl_a4_require(sl_a4_native_domain(d,x),'TYPE_MISMATCH','native value outside declared carrier')
  list(item=if(d=='Boolean')list(kind='boolean',value=x,source=NULL,relation='native_only')else list(kind='binary64',bits=sl_a4_hex(x),source=NULL,relation='native_only'))
}
sl_a4_realize <- function(type,items,origin='literal',id,shape=NULL,registry=NULL) sl_a4_guard(function(){
  sl_a4_require(origin %in% c('literal','native')&&length(origin)==1L,'ORIGIN','explicit literal or native origin required')
  t<-sl_a4_carrier(type,registry);p<-sl_a4_provenance(id,origin);scope<-sl_a4_profile(t)
  if(scope!='supported')return(sl_a4_unavailable(type,if(scope=='unsupported')'UNSUPPORTED_CARRIER'else'UNRESOLVED_DIMENSIONS',p,scope))
  if(!sl_a4_binary64())return(sl_a4_unavailable(type,'UNSUPPORTED_REPRESENTATION',p,'binary64 platform check failed'))
  sl_a4_require(sl_a4_seq(items),'INPUT','ordered list of scalar operands required')
  if(t$kind=='scalar')sl_a4_require(is.null(shape)&&length(items)==1L,'SHAPE','scalar must have exactly one item and no shape') else {
    sl_a4_require(is.integer(shape)&&is.null(attributes(shape))&&length(shape)==length(t$dimensions)&&!anyNA(shape)&&all(shape>=0L),'SHAPE','explicit integer shape required')
    expected<-vapply(t$dimensions,function(d)d$value,integer(1),USE.NAMES=FALSE)
    sl_a4_require(identical(shape,expected),'SHAPE','resolved type and shape disagree')
    count<-if(any(shape==0L))0 else prod(as.double(shape));sl_a4_require(is.finite(count)&&count==length(items),'SHAPE','shape and item count disagree')
  }
  out<-vector('list',length(items));for(i in seq_along(items)){
    z<-sl_a4_item(t$domain,items[[i]],origin)
    if(!is.null(z$code))return(sl_a4_unavailable(type,z$code,p,paste('item',i)))
    out[[i]]<-z$item
  }
  sl_a4_available(type,list(kind=t$kind,shape=as.list(shape),order=if(t$kind=='array')'row-major'else'scalar',items=out),p)
})
# Typed absence is explicit, never an NA placeholder or implicit scientific failure.
sl_a4_absent <- function(type,id,reason='PENDING_OPERAND',registry=NULL) sl_a4_guard(function(){
  t<-sl_a4_carrier(type,registry);sl_a4_profile(t)
  sl_a4_require(reason %in% c('PENDING_OPERAND','ABSENT_REFERENCE','UNRESOLVED_APPLICABILITY','DECLARED_FAILURE')&&length(reason)==1L,'REASON','unknown absence reason')
  sl_a4_unavailable(type,reason,sl_a4_provenance(id,'declared_absence'),'explicit caller disposition; no evidence admission')
})
# Revalidate available records before any future consumer uses them. No role
# extraction or authorization: return the same typed record on success.
sl_a4_check_available <- function(x,expected,registry=NULL) sl_a4_guard(function(){
  sl_i3_fields(x,c('schema','status','type','payload','provenance'))
  sl_a4_require(identical(x,sl_i3_canonical(x))&&identical(x$schema,'SimLang-I4A-outcome-v0.1')&&identical(x$status,'Available'),'OUTCOME','canonical Available required')
  sl_a4_require(identical(x$type,expected),'TYPE_MISMATCH','exact expected type (including role) required')
  t<-sl_a4_carrier(expected,registry);sl_a4_require(sl_a4_profile(t)=='supported','OUTCOME','unsupported available carrier')
  sl_i3_fields(x$provenance,c('id','origin','backend','scientific_admission'))
  sl_a4_require(x$provenance$origin %in% c('native','literal'),'ORIGIN','invalid available origin')
  p<-x$payload;sl_i3_fields(p,c('kind','shape','order','items'));sl_a4_require(sl_a4_seq(p$items)&&sl_a4_seq(p$shape),'PAYLOAD','invalid payload sequence')
  inputs<-lapply(p$items,function(a){
    if(identical(a$kind,'boolean')){sl_i3_fields(a,c('kind','value','source','relation'));v<-a$value} else {sl_a4_require(identical(a$kind,'binary64'),'PAYLOAD','invalid item kind');sl_i3_fields(a,c('kind','bits','source','relation'));v<-sl_a4_unhex(a$bits)}
    if(x$provenance$origin=='literal')a$source else v
  })
  shape<-if(t$kind=='scalar')NULL else unlist(p$shape,use.names=FALSE)
  y<-sl_a4_realize(expected,inputs,x$provenance$origin,x$provenance$id,shape,registry)
  sl_a4_require(identical(x,y),'INTEGRITY','available record does not reproduce');x
})
