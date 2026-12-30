# I6C opt-in registered procedure for the admitted scalar Normal mean profile.
# No fallback, no new point metrics, no dispatch or arbitrary callbacks.
sl_6c_profile<-function()sl_installed_profile()
sl_6c_need<-sl_6a_need
sl_6c_contract<-function(id){
  sl_6c_need(identical(id,'fixed_iid_normal_mean_delta_v1'),'UNCERTAINTY_CONTRACT','explicit registered I6C procedure required')
  list(id=id,replication='fixed_iid_conditional_on_scenario_mathematical_model',reference='exact_fixed',moment_assumption='finite_fourth_error_moment_under_normal_sample_mean_model',procedure='first_order_delta',covariance_denominator='R-1',mc_denominator='R',fallback=FALSE,guarantee='model_based_plugin_not_certified_exact_or_finite_sample')
}
# Internal numerical kernel. Normalize before squaring; retain factored units.
# H=(a*x,a^2*x^2); delta influences in original units are a times
# (x-mean(x),(x^2-mean(x^2))/(2 sqrt(mean(x^2)))).
sl_6c_moments<-function(e){
  sl_6c_need(is.numeric(e)&&is.null(dim(e))&&length(e)>0L,'MOMENT_DOMAIN','nonempty error vector required')
  n<-length(e); lab<-c('bias','rmse'); empty<-function(reason)list(n=n,status=setNames(rep(reason,2L),lab),mcse=setNames(rep(NA_real_,2L),lab),moments=NULL,covariance=NULL)
  if(any(!is.finite(e)))return(empty('NumericalUnavailable'))
  if(n<2L)return(empty('InsufficientReplications'))
  a<-max(abs(e)); x<-if(a==0)rep(0,n)else e/a
  h<-cbind(error=x,squared_error=x*x); q<-sl_c4_centered_covariance(h); m<-q$mean; S<-q$sample_covariance
  # Squared contributions normalized by a^2. No raw fourth powers formed.
  J<-matrix(c(1,0,0,if(a==0)0 else 1/(2*sqrt(m[2L]))),2L,2L,byrow=TRUE)
  V<-J%*%S%*%t(J)/n; dimnames(V)<-list(lab,lab)
  se<-a*sqrt(diag(V)); status<-setNames(rep('Available',2L),lab)
  if(a==0){status['rmse']<-'NonregularObservedZeroRMSE';se['rmse']<-NA_real_;V[2L,]<-NA_real_;V[,2L]<-NA_real_}
  for(i in seq_along(se))if(status[i]=='Available'&&(!is.finite(se[i])||(se[i]==0&&V[i,i]>0&&a>0))){status[i]<-'NumericalUnavailable';se[i]<-NA_real_}
  # Preserve scaled covariance even when physical squared units cannot be represented.
  physical<-a*(a*V); lost<-!is.na(V)&(!is.finite(physical)|(physical==0&V!=0&a>0));physical[lost]<-NA_real_
  list(n=n,status=status,mcse=se,moments=list(scale=a,normalized_mean=m,normalized_sample_covariance=S,units=c('a','a^2')),covariance=list(scale=a,normalized=V,physical=physical,physical_unrepresentable=lost,units='a^2'),zero_sample_variation=setNames(!is.na(diag(V))&diag(V)==0,lab))
}
sl_6c_evaluate<-function(result,ledger,procedure,profile=sl_6c_profile()){
  k<-sl_6c_contract(procedure);b<-sl_6b_check(result,ledger,profile);a<-b$admission
  q<-sl_6a_contract(a$header,profile);ir<-q$ir$ir;rho<-ir$rho
  g<-sl_reg_get(rho,ir$B$G[[1L]],'generator')$payload
  r<-sl_reg_get(rho,ir$B$R[[1L]],'replication')$payload
  sl_6c_need(identical(g$contract,'iid_conditional_on_scenario')&&identical(r$policy,'fixed')&&identical(r$scope,'per_scenario'),'UNCERTAINTY_APPLICABILITY','fixed independent scenario model required')
  groups<-lapply(a$cohort,function(c){
    z<-Filter(function(x)identical(x$scenario,c$scenario),b$results)
    sl_6c_need(length(z)>0L&&all(vapply(z,function(x)identical(x$contract$uncertainty$status,'unsupported_pending_registered_uncertainty_contract')&&identical(x$contract$uncertainty$fallback,FALSE),logical(1))),'UNCERTAINTY_APPLICABILITY','expected frozen evaluation contract')
    rr<-Filter(function(x)identical(x$selector$scenario,c$scenario)&&identical(x$status,'Admitted'),a$rows)
    complete<-isTRUE(q$supported)&&length(rr)==c$declared&&c$registered==c$declared&&c$unregistered==0L&&all(vapply(z,function(x)identical(x$status,'Available'),logical(1)))
    keys<-if(complete)vapply(rr,function(x)x$key,character(1),USE.NAMES=FALSE)else NULL
    if(complete){
      sl_6c_need(!anyDuplicated(keys)&&all(vapply(z,function(x)identical(x$contribution_keys,keys)&&x$denominator==c$declared,logical(1))),'PAIR_ALIGNMENT','identical complete contribution roster required')
      e<-vapply(rr,function(x)sl_c4_values(x$estimate$outcome)[[1L]]-sl_c4_values(x$reference$outcome)[[1L]],numeric(1),USE.NAMES=FALSE)
      w<-sl_6c_moments(e)
    }else w<-NULL
    values<-lapply(z,function(x){m<-x$contract$metric;list(evaluation=x$evaluation,metric=m,point_status=x$status,point=x$value,status=if(is.null(w))'Withheld'else unname(w$status[m]),mcse=if(is.null(w)||w$status[m]!='Available')NULL else unname(w$mcse[m]),denominator=if(complete)c$declared else NULL)})
    # Map joint covariance to declared evaluation identities only, including aliases.
    metrics<-vapply(z,function(x)x$contract$metric,character(1),USE.NAMES=FALSE)
    joint<-if(is.null(w)||is.null(w$covariance))NULL else list(evaluations=lapply(z,function(x)x$evaluation),scale=w$covariance$scale,normalized=w$covariance$normalized[metrics,metrics,drop=FALSE],physical=w$covariance$physical[metrics,metrics,drop=FALSE],physical_unrepresentable=w$covariance$physical_unrepresentable[metrics,metrics,drop=FALSE])
    list(scenario=c$scenario,declared=c$declared,registered=c$registered,admitted=length(rr),counts=c$counts,contribution_keys=keys,results=values,moments=if(is.null(w))NULL else w$moments,joint=joint,zero_sample_variation=if(is.null(w))NULL else w$zero_sample_variation)
  })
  list(schema='SimLang-I6C-uncertainty-v0.1',performance=b,contract=k,groups=groups,scope='explicit_opt_in_declared_normal_mean_bias_rmse',dispatch_authorized=FALSE)
}
sl_6c_check<-function(view,ledger,profile=sl_6c_profile()){
  z<-sl_6c_evaluate(view$performance,ledger,view$contract$id,profile)
  sl_6c_need(identical(view,z),'UNCERTAINTY_INTEGRITY','stale or modified uncertainty view');z
}

# C4.7 L03: centered numerical sample covariance. No iid assertion.
# Retain the historical centering order for already normalized I6C columns.
sl_c4_centered_covariance <- function(h){
    sl_w1b_need(is.matrix(h)&&is.numeric(h)&&nrow(h)>=2L&&ncol(h)>=1L&&all(is.finite(h)),
        'MOMENT_DOMAIN','complete finite contribution matrix required')
    m<-colMeans(h);d<-sweep(h,2L,m,'-');S<-crossprod(d)/(nrow(h)-1)
    list(mean=m,sample_covariance=S)
}
# General numerical block candidate: each covariance column has its own
# centered scale. Preserve small differences at a large common offset.
# The input is revalidated against independently supplied ordered keys.
# This is not a public admission, scientific MCSE or portable wire format.
sl_c4_joint_moments <- function(values,unit_keys,expected_units,columns,expected_columns,recorded){
    q<-sl_c4_contribution_block(values,unit_keys,expected_units,columns,expected_columns,recorded)
    B<-q$declared;d<-length(columns)
    out<-list(status='Withheld',reason='incomplete_joint_cohort',denominator=NULL,
        units=q$units,columns=q$columns,declared=B,recorded=recorded,joint_available=q$joint_available,
        mean=NULL,scale=NULL,normalized_covariance=NULL,physical_covariance=NULL,
        physical_unrepresentable=NULL,observed_zero_variation=NULL,
        covariance_denominator='R-1',population_zero_variance_established=FALSE,
        scientific_admission=FALSE,uncertainty_authorized=FALSE)
    if(!q$complete)return(out)
    if(B<2L){out$status<-'InsufficientReplications';out$reason<-'sample_covariance_requires_two_units';return(out)}
    mu<-vapply(values,mean,numeric(1));a<-numeric(d);z<-matrix(0.0,B,d)
    eq<-vapply(values,function(v)all(v==v[[1L]]),logical(1))
    for(j in seq_len(d)){
        v<-values[[j]];w<-v-v[[1L]]
        if(any(!is.finite(w))){a[j]<-max(abs(v));w<-v/a[j];w<-w-w[[1L]]}
        else {a[j]<-max(abs(w));if(a[j]>0)w<-w/a[j]}
        z[,j]<-w
    }
    colnames(z)<-columns
    S<-sl_c4_centered_covariance(z)$sample_covariance
    if(any(!is.finite(mu))||any(!is.finite(S))||any(!eq&diag(S)==0)){
        out$status<-'NumericalUnavailable';out$reason<-'normalized_moments_unavailable';return(out)
    }
    P<-matrix(0.0,d,d,dimnames=list(columns,columns));lost<-matrix(FALSE,d,d,dimnames=list(columns,columns))
    for(i in seq_len(d))for(j in i:d){
        # Multiply by smaller physical scale first unless it would lose a
        # nonzero intermediate; try the other order only for representation.
        x<-S[i,j];s<-min(a[i],a[j]);t<-max(a[i],a[j])
        v<-(x*s)*t
        if(x!=0&&s>0&&t>0&&(!is.finite(v)||v==0))v<-(x*t)*s
        bad<-x!=0&&s>0&&t>0&&(!is.finite(v)||v==0)
        P[i,j]<-P[j,i]<-if(bad)NA_real_ else v
        lost[i,j]<-lost[j,i]<-bad
    }
    out$status<-'MomentsAvailable';out$reason<-NULL;out$denominator<-B
    out$mean<-setNames(mu,columns);out$scale<-setNames(a,columns)
    out$normalized_covariance<-S;out$physical_covariance<-P;out$physical_unrepresentable<-lost
    out$observed_zero_variation<-setNames(eq,columns);out
}
# Exact bounded binary count representation remains distinct from a general
# centered binary64 matrix: preserve its exact count numerators and schema.
sl_c4_binary_count_moments <- function(counts) {
    need <- sl_w1b_need
    labels <- c('n00','n01','n10','n11')
    need(is.list(counts)&&identical(names(counts),labels)&&
         all(vapply(counts,function(x)is.numeric(x)&&is.null(attributes(x))&&length(x)==1L&&
             is.finite(x)&&x>=0&&x==floor(x)&&x<=24,logical(1))),
         'MOMENT_COUNTS','four bounded nonnegative integer joint counts required')
    n <- as.double(unlist(counts,use.names=FALSE)); B <- sum(n)
    need(B>=2&&B<=24,'MOMENT_SCOPE','complete bounded roster of two to 24 units required')
    a <- n[3]+n[4]; b <- n[2]+n[4]
    den <- B*(B-1)
    cross <- n[1]*n[4]-n[2]*n[3]
    # All products and differences of counts are exact within this bounded scope.
    # Floating point division is a represented numerical result, not exact rational arithmetic.
    S <- matrix(c(a*(B-a),cross,cross,b*(B-b)),2L,2L)/den
    dimnames(S) <- list(c('left','right'),c('left','right'))
    list(n=as.integer(B),joint_counts=as.list(setNames(as.integer(n),labels)),
         mean=setNames(c(a/B,b/B),c('left','right')),
         sample_covariance=S,covariance_denominator='B-1',
         observed_zero_variation=setNames(c(a==0||a==B,b==0||b==B),c('left','right')),
         representation='bounded_exact_count_numerators_binary64_division',
         population_zero_variance_established=FALSE)
}
