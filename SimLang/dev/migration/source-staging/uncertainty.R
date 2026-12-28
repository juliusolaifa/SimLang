# I6C opt-in registered procedure for the admitted scalar Normal mean profile.
# No fallback, no new point metrics, no dispatch or arbitrary callbacks.
sl_6c_profile<-function()sl_profile('I6B/I6A/I5E/I5D/I5C/I5B/I5A/I4E/I4D/I4C/I4B/I4A/I3F/I3E/I3D/I3C/I3B/I3A/I2/I1/unicode')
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
  h<-cbind(error=x,squared_error=x*x); m<-colMeans(h); d<-sweep(h,2L,m,'-'); S<-crossprod(d)/(n-1)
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
