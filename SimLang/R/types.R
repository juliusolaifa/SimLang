# I3B restricted mathematical carrier and exact-membership contracts.
# No host evaluation, silent coercion, tolerance-based PSD or scientific admission.
sl_b_fail <- function(code,message) stop(structure(list(message=message,call=NULL,code=code),class=c("simlang_type_error","error","condition")))
sl_b_result <- function(status,reason,basis="none") list(status=status,reason=reason,basis=basis)
sl_b_ok <- function(reason="exact membership") sl_b_result("satisfied",reason,"exact")
sl_b_no <- function(reason) sl_b_result("violated",reason,"exact")
sl_b_wait <- function(reason) sl_b_result("unresolved",reason)
sl_b_domains <- c("Real","PositiveReal","NonnegativeReal","Integer","Natural","PositiveInteger","Rational","Boolean","Probability")
sl_b_roles <- c("Truth","Estimate","StandardError","ConfidenceSet","CredibleSet","Posterior","Prediction","PredictionSet","PredictiveDistribution","PValue","TestDecision","Loss","Error","CoverageIndicator")
# Decimal lexical value = sign * digits * 10^exponent. Exponent is a bounded
# implementation representation, NOT a bound on the mathematical domain.
sl_b_decimal <- function(x) {
  x <- sl_i3_text(x)
  x <- gsub("\u2212","-",x,fixed=TRUE)
  if (!grepl("^[+-]?[0-9]+(\\.[0-9]+)?([eE][+-]?[0-9]+)?$",x,perl=TRUE)) sl_b_fail("DECIMAL","expected finite decimal literal")
  neg <- startsWith(x,"-"); x <- sub("^[+-]","",x)
  p <- strsplit(x,"[eE]")[[1L]]; m <- p[1L]
  e <- if(length(p)==2L) suppressWarnings(as.numeric(p[2L])) else 0
  if (!is.finite(e) || abs(e)>1000000 || nchar(m)>1000000L) return(NULL)
  z <- strsplit(m,".",fixed=TRUE)[[1L]]
  e <- e - if(length(z)==2L) nchar(z[2L]) else 0L
  d <- sub("^0+","",paste0(z,collapse=""))
  if (!nzchar(d)) return(list(sign=0L,digits="0",exponent=0L))
  d2 <- sub("0+$","",d); e <- e+nchar(d)-nchar(d2)
  list(sign=if(neg) -1L else 1L,digits=d2,exponent=as.integer(e))
}
sl_b_scalar <- function(x) {
  if(is.logical(x) && length(x)==1L && !is.na(x) && is.null(attributes(x))) return(list(kind="boolean",value=x))
  # IEEE floating values are intentionally not coerced to exact decimal inputs.
  if(is.integer(x) && length(x)==1L && !is.na(x) && is.null(attributes(x))) x <- as.character(x)
  x <- sl_i3_text(x); z <- sl_b_decimal(x)
  list(kind="decimal",literal=x,exact=z)
}
sl_b_array <- function(shape,items) {
  if(!is.integer(shape) || !length(shape) || anyNA(shape) || any(shape<0L) || !is.null(attributes(shape))) sl_b_fail("SHAPE","explicit nonnegative integer shape required")
  # For zero extents product is exactly zero, irrespective of order.
  count <- if(any(shape==0L)) 0 else prod(as.double(shape))
  if(!is.list(items) || !is.null(names(items)) || !is.finite(count) || count!=length(items)) sl_b_fail("SHAPE","shape and item count disagree")
  list(kind="array",shape=as.list(shape),items=items,order="row-major")
}
sl_b_sequence <- function(items) {if(!is.list(items)||!is.null(names(items))) sl_b_fail("SEQUENCE","expected ordered list"); list(kind="sequence",items=items)}
# Set constructor is deliberately not an automatic duplicate remover. It is a
# claimed finite set representation; membership verifies distinct scalar values.
sl_b_set <- function(items) {if(!is.list(items)||!is.null(names(items))) sl_b_fail("SET","expected list of distinct elements"); list(kind="set",items=items)}
sl_b_domain <- function(d) {if(!is.character(d)||length(d)!=1L||is.na(d)||!d %in% sl_b_domains) sl_b_fail("DOMAIN","unknown scalar domain");d}
# Decimal caches cross the registry as named maps. Verify the literal and
# the complete exact tuple in the registry's canonical order.
sl_b_checked_decimal <- function(v) {
  sl_i3_fields(v,c("kind","literal","exact"))
  z <- sl_i3_canonical(sl_b_decimal(v$literal))
  if(!identical(z,sl_i3_canonical(v$exact))) sl_b_fail("REPRESENTATION","inconsistent decimal descriptor")
  z
}
sl_b_scalar_check <- function(d,v) {
  d <- sl_b_domain(d)
  if(!is.list(v)) return(sl_b_no("not a scalar representation"))
  if(identical(v$kind,"boolean")) {
    if(!is.logical(v$value)||length(v$value)!=1L||is.na(v$value)) return(sl_b_no("malformed Boolean"))
    return(if(d=="Boolean") sl_b_ok() else sl_b_no("Boolean is not a number"))
  }
  if(!identical(v$kind,"decimal")||d=="Boolean") return(sl_b_no("incompatible scalar carrier"))
  z <- sl_b_checked_decimal(v)
  if(is.null(z)) return(sl_b_wait("decimal representation budget"))
  integer <- z$sign==0L || z$exponent>=0L
  yes <- switch(d,Real=TRUE,Rational=TRUE,PositiveReal=z$sign>0L,NonnegativeReal=z$sign>=0L,Integer=integer,Natural=integer&&z$sign>=0L,PositiveInteger=integer&&z$sign>0L,Probability=z$sign>=0L&&(z$sign==0L||nchar(z$digits)+z$exponent<=0L||(z$digits=="1"&&z$exponent==0L)))
  if(yes) sl_b_ok() else sl_b_no(paste("outside",d))
}
# Small exact rational arithmetic, all multiplication/addition below 2^53.
# Values exceeding budget defer rather than round or impose a domain restriction.
sl_b_bound <- 33554432
sl_b_pow10 <- c(1,10,100,1000,10000,100000,1000000,10000000)
sl_b_gcd <- function(a,b) {a<-abs(a);b<-abs(b);while(b!=0){r<-a-floor(a/b)*b;if(r<0)r<-r+b;if(r>=b)r<-r-b;a<-b;b<-r};a}
sl_b_rat <- function(a,b=1) {
  if(b==0) sl_b_fail("DIMENSION_DOMAIN","division by zero")
  if(b<0){a <- -a;b <- -b};g <- sl_b_gcd(a,b);a <- a/g;b <- b/g
  if(abs(a)>sl_b_bound||b>sl_b_bound) return(NULL)
  c(a,b)
}
sl_b_decimal_rat <- function(z) {
  if(is.null(z)) return(NULL)
  if(z$sign==0L) return(c(0,1))
  if(nchar(z$digits)>8L||abs(z$exponent)>7L) return(NULL)
  a <- z$sign*as.numeric(z$digits)
  if(z$exponent>=0L) sl_b_rat(a*sl_b_pow10[z$exponent+1L],1) else sl_b_rat(a,sl_b_pow10[1L-z$exponent])
}
sl_b_dim_binding <- function(domain,value=NULL,authorized=FALSE) {
  domain <- sl_b_domain(domain)
  if(!is.logical(authorized)||length(authorized)!=1L||is.na(authorized)) sl_b_fail("AUTHORIZATION","explicit logical authorization required")
  list(domain=domain,value=value,authorized=authorized)
}
sl_b_ungroup <- function(x) {while(identical(x$tag,"group")) x<-x$expression;x}
# Only names in value positions; callable names are registry refs, not dimensions.
sl_b_dim_names <- function(x) {
  x<-sl_b_ungroup(x)
  if(identical(x$tag,"name")) return(x$name)
  if(identical(x$tag,"call")) return(unique(unlist(lapply(x$arguments,function(a) sl_b_dim_names(a$expression)),use.names=FALSE)))
  if(identical(x$tag,"field")) return(sl_b_dim_names(x$object))
  if(identical(x$tag,"index")) return(unique(c(sl_b_dim_names(x$object),unlist(lapply(x$selectors,sl_b_dim_names),use.names=FALSE))))
  if(identical(x$tag,"binary")) return(unique(c(sl_b_dim_names(x$left),sl_b_dim_names(x$right))))
  if(identical(x$tag,"unary")) return(sl_b_dim_names(x$operand))
  if(identical(x$tag,"superscript_power")) return(sl_b_dim_names(x$base))
  if(identical(x$tag,"sequence")) return(unique(unlist(lapply(x$items,sl_b_dim_names),use.names=FALSE)))
  character()
}
sl_b_dimension <- function(ast,env=list(),positive=FALSE) {
  if(!is.logical(positive)||length(positive)!=1L||is.na(positive))sl_b_fail("DIMENSION_DOMAIN","invalid positivity flag")
  if(!is.list(env)||anyDuplicated(names(env))||(length(env)&&is.null(names(env)))) sl_b_fail("DIMENSION_ENV","unique named binding map required")
  deps <- sort(unique(as.character(sl_b_dim_names(ast))),method="radix")
  for(n in deps) {
    if(!n %in% names(env)) sl_b_fail("UNBOUND_DIMENSION",paste("unknown dimension binding",n))
    b <- env[[n]]; if(!isTRUE(b$authorized)) sl_b_fail("UNAUTHORIZED_DIMENSION",paste("dimension not authorized",n))
    sl_b_domain(b$domain)
    if(b$domain=="Boolean") sl_b_fail("DIMENSION_DOMAIN","Boolean dimension")
    if(!is.null(b$value)) {
      s<-sl_b_scalar_check(b$domain,b$value)
      if(s$status=="violated") sl_b_fail("DIMENSION_DOMAIN","invalid dimension binding")
    }
  }
  calc <- function(x) {
    x <- sl_b_ungroup(x); tag<-x$tag
    if(tag=="number") return(sl_b_decimal_rat(sl_b_decimal(x$value)))
    if(tag=="name") {b<-env[[x$name]];if(is.null(b$value))return(NULL);return(sl_b_decimal_rat(sl_b_decimal(b$value$literal)))}
    if(tag %in% c("boolean","string","infinity","sequence","domain")) sl_b_fail("DIMENSION_DOMAIN","not a finite scalar numeric dimension")
    if(tag=="unary" && x$operator %in% c("+","-")) {a<-calc(x$operand);if(is.null(a))return(NULL);if(x$operator=="-")a[1L]<- -a[1L];return(a)}
    if(tag=="binary" && x$operator %in% c("+","-","*","/")) {
      a<-calc(x$left);b<-calc(x$right)
      if(x$operator=="/"&&!is.null(b)&&b[1L]==0)sl_b_fail("DIMENSION_DOMAIN","division by zero")
      if(is.null(a)||is.null(b))return(NULL)
      return(switch(x$operator,"+"=sl_b_rat(a[1]*b[2]+b[1]*a[2],a[2]*b[2]),"-"=sl_b_rat(a[1]*b[2]-b[1]*a[2],a[2]*b[2]),"*"=sl_b_rat(a[1]*b[1],a[2]*b[2]),"/"=sl_b_rat(a[1]*b[2],a[2]*b[1])))
    }
    NULL # General operation contracts are I3C; no host eval.
  }
  # Direct decimal literals (including sign) establish integer/sign even when
  # magnitude exceeds the small rational evaluation budget.
  x<-sl_b_ungroup(ast); sg<-1L
  while(identical(x$tag,"unary")&&x$operator %in% c("+","-")){if(x$operator=="-")sg<- -sg;x<-sl_b_ungroup(x$operand)}
  if(identical(x$tag,"number")) {
    z<-sl_b_decimal(x$value)
    if(!is.null(z) && (z$exponent<0L||z$sign*sg<0L||(positive&&z$sign==0L))) sl_b_fail("DIMENSION_DOMAIN","dimension must be an admissible integer")
  }
  a <- calc(ast)
  if(!is.null(a)&&(a[2]!=1||a[1]<0||(positive&&a[1]==0))) sl_b_fail("DIMENSION_DOMAIN","dimension must be an admissible integer")
  sl_i3_canonical(list(expression=sl_ast_payload(ast),dependencies=as.list(deps),positive=positive,status=if(is.null(a)) "unresolved" else "satisfied",value=if(is.null(a)) NULL else as.integer(a[1])))
}
sl_b_type <- function(ast,env=list(),inventory=FALSE) {
  x<-sl_b_ungroup(ast); tag<-x$tag
  d <- if(tag=="domain") x$value else if(tag=="name") x$name else if(tag=="call") {a<-sl_b_ungroup(x$callee);if(a$tag=="domain")a$value else if(a$tag=="name")a$name else ""} else ""
  args <- if(tag=="call") x$arguments else list()
  if(any(vapply(args,function(a)!is.null(a$name),logical(1)))) sl_b_fail("TYPE_ARGUMENT","named type arguments not admitted in initial profile")
  aa<-lapply(args,function(a)a$expression)
  dim <- function(a,pos=FALSE) {
    if(inventory) return(sl_i3_canonical(list(expression=sl_ast_payload(a),dependencies=as.list(sort(unique(as.character(sl_b_dim_names(a))),method="radix")),positive=pos,status="unresolved",value=NULL)))
    sl_b_dimension(a,env,pos)
  }
  t <- if(d %in% sl_b_domains) {
    if(tag=="call"&&!length(aa))sl_b_fail("TYPE_ARITY","array type needs a dimension")
    if(d=="Probability"&&length(aa))sl_b_fail("TYPE_ARITY","Probability is scalar in this profile")
    list(kind=if(length(aa))"array" else "scalar",domain=d,carrier=if(length(aa))"array" else "scalar",dimensions=lapply(aa,dim))
  } else if(d %in% c("Symmetric","PSD","PD","Simplex")) {
    if(length(aa)!=1L)sl_b_fail("TYPE_ARITY","structured type needs one dimension")
    q<-dim(aa[[1L]],TRUE)
    list(kind="array",domain=d,carrier="array",dimensions=if(d=="Simplex")list(q)else list(q,q))
  } else if(d %in% c("Set","Sequence")) {
    if(length(aa)!=1L)sl_b_fail("TYPE_ARITY","container type needs one element type")
    list(kind=tolower(d),domain=d,carrier=tolower(d),element=sl_b_type(aa[[1L]],env,inventory))
  } else if(d %in% c("Distribution","Hypothesis")) {
    if(tag=="call")sl_b_fail("TYPE_ARITY","bare descriptor expected")
    list(kind="deferred",domain=d,carrier="descriptor",syntax=sl_ast_payload(x))
  } else if(d %in% sl_b_roles) {
    if(length(aa)!=1L)sl_b_fail("TYPE_ARITY","scientific role requires target reference")
    list(kind="role_pending",domain=d,carrier="unresolved",syntax=sl_ast_payload(x))
  } else sl_b_fail("UNKNOWN_TYPE",paste("unregistered type",d))
  sl_i3_canonical(t)
}
# Equality of resolved mathematical types only; unknown shapes are not a pass.
# No general subtyping or scientific equivalence is claimed here.
sl_b_type_same <- function(a,b) {
  ready<-function(x) if(x$kind %in% c("deferred","role_pending"))FALSE else if(x$kind %in% c("set","sequence"))ready(x$element) else all(vapply(x$dimensions,function(y)y$status=="satisfied",logical(1)))
  strip<-function(x) if(x$kind %in% c("set","sequence"))list(kind=x$kind,element=strip(x$element))else list(kind=x$kind,domain=x$domain,shape=lapply(x$dimensions,function(y)y$value))
  if(!ready(a)||!ready(b))return(sl_b_wait("type or dimension unresolved"))
  if(identical(strip(a),strip(b)))sl_b_ok("same resolved mathematical type")else sl_b_no("different mathematical types; no coercion implied")
}
# Exact small integer determinant by Laplace expansion. q<=4, |entry|<=1000
# implies every intermediate integer has magnitude <=4!*1000^4<2^53.
sl_b_det <- function(a) {
  q<-nrow(a);if(q==1L)return(a[1,1]);s<-0
  for(j in seq_len(q)) s<-s+(if(j%%2L==1L)1 else -1)*a[1,j]*sl_b_det(a[-1L,-j,drop=FALSE]);s
}
sl_b_merge <- function(rs) {for(r in rs)if(r$status=="violated")return(r);for(r in rs)if(r$status=="unresolved")return(r);sl_b_ok()}
sl_b_membership <- function(t,v) {
  if(t$kind %in% c("role_pending","deferred"))return(sl_b_wait("scientific or descriptor contract deferred"))
  if(is.null(v))return(sl_b_wait("required value unavailable"))
  if(t$kind=="scalar")return(sl_b_scalar_check(t$domain,v))
  if(!is.list(v)||!identical(t$kind,v$kind))return(sl_b_no("carrier mismatch"))
  if(!is.list(v$items)||!is.null(names(v$items)))return(sl_b_no("malformed item sequence"))
  if(t$kind %in% c("set","sequence")) {
    r<-sl_b_merge(lapply(v$items,function(i)sl_b_membership(t$element,i)));if(r$status!="satisfied"||t$kind=="sequence")return(r)
    if(length(v$items)<=1L)return(sl_b_ok())
    if(!identical(t$element$kind,"scalar"))return(sl_b_wait("structured set equality unqualified"))
    exact<-lapply(v$items,function(i)if(i$kind=="boolean")list(kind="boolean",value=i$value)else sl_i3_canonical(i$exact))
    if(anyDuplicated(exact))return(sl_b_no("duplicate elements in claimed set representation"));return(sl_b_ok())
  }
  if(t$kind!="array")return(sl_b_wait("unsupported carrier"))
  if(!is.list(v$shape)||!is.null(names(v$shape)))return(sl_b_no("invalid shape record"))
  if(!identical(v$order,"row-major"))return(sl_b_no("unsupported array layout"))
  shape<-unlist(v$shape,use.names=FALSE); if(!is.integer(shape)||anyNA(shape)||any(shape<0L)||length(shape)!=length(t$dimensions)|| (if(any(shape==0L))0 else prod(as.double(shape)))!=length(v$items))return(sl_b_no("array shape invalid"))
  unresolved<-FALSE
  for(i in seq_along(shape)) {d<-t$dimensions[[i]];if(d$status!="satisfied")unresolved<-TRUE else if(shape[i]!=d$value)return(sl_b_no("array shape mismatch"));if(isTRUE(d$positive)&&shape[i]==0L)return(sl_b_no("positive extent required"))}
  domain<-if(t$domain %in% c("Symmetric","PSD","PD"))"Real" else if(t$domain=="Simplex")"Probability" else t$domain
  r<-sl_b_merge(lapply(v$items,function(i)sl_b_scalar_check(domain,i)));if(r$status!="satisfied")return(r)
  if(t$domain %in% c("Symmetric","PSD","PD")) {
    q<-shape[1L];if(shape[2L]!=q)return(sl_b_no("square matrix required"))
    z<-lapply(v$items,function(i)sl_i3_canonical(i$exact))
    for(i in seq_len(q))for(j in seq_len(q))if(!identical(z[[(i-1)*q+j]],z[[(j-1)*q+i]]))return(sl_b_no("matrix not exactly symmetric"))
    if(t$domain!="Symmetric") {
      for(i in seq_len(q)) {sg<-z[[(i-1)*q+i]]$sign;if(sg<0L||(t$domain=="PD"&&sg==0L))return(sl_b_no("diagonal violates cone membership"))}
      if(q>4L)return(sl_b_wait("exact cone check outside registered size"))
      rr<-lapply(z,sl_b_decimal_rat)
      if(any(vapply(rr,function(a)is.null(a)||a[2]!=1||abs(a[1])>1000,logical(1))))return(sl_b_wait("exact cone check outside small-integer profile"))
      a<-matrix(vapply(rr,function(x)x[1],numeric(1)),q,q,byrow=TRUE)
      if(t$domain=="PD") {for(k in seq_len(q))if(sl_b_det(a[seq_len(k),seq_len(k),drop=FALSE])<=0)return(sl_b_no("nonpositive leading principal minor"))}
      else for(k in seq_len(q))for(ix in combn(q,k,simplify=FALSE))if(sl_b_det(a[ix,ix,drop=FALSE])<0)return(sl_b_no("negative principal minor"))
    }
  }
  if(t$domain=="Simplex") {
    # Probability checks above bound each term. Fixed exact decimal scale 10^6.
    z<-lapply(v$items,function(i)i$exact)
    if(any(vapply(z,function(a)a$exponent< -6L,logical(1))))return(sl_b_wait("simplex sum outside exact decimal scale profile"))
    s<-0
    for(a in z) {s<-s+if(a$sign==0L)0 else as.numeric(a$digits)*sl_b_pow10[a$exponent+7L];if(s>1000000)return(sl_b_no("simplex sum exceeds one"))}
    if(s!=1000000)return(sl_b_no("simplex sum is not one"))
  }
  if(unresolved)return(sl_b_wait("declared shape unresolved"))
  sl_b_ok()
}
# Separate syntax inventory: no global dimension environment, no role admission.
sl_i3b_inventory <- function(ast) {
  out<-list()
  walk<-function(x){if(!is.list(x))return(invisible(NULL));if(!is.null(x$tag)&&!is.null(x$type)){out[[length(out)+1L]]<<-list(name=x$name,span=x$type$span,type=sl_b_type(x$type,inventory=TRUE))};for(y in x)if(is.list(y))walk(y);invisible(NULL)}
  walk(ast$tree);list(schema="SimLang-I3B-type-inventory-v0.1",status="unelaborated",runnable=FALSE,annotations=out)
}
