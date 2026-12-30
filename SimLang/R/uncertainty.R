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
  V<-sl_c4_delta_covariance(J,S,n); dimnames(V)<-list(lab,lab)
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

# C4.8 L03: numerical first-order delta covariance on already compatible
# represented coordinates. Neither this algebra nor a supplied Jacobian
# proves differentiability, iid sampling, finite moments or admission.
sl_c4_delta_covariance <- function(J,S,R){
    sl_w1b_need(is.matrix(J)&&is.numeric(J)&&nrow(J)>=1L&&ncol(J)>=1L&&all(is.finite(J))&&
        is.matrix(S)&&is.numeric(S)&&all(is.finite(S))&&nrow(S)==ncol(S)&&ncol(J)==nrow(S)&&
        is.numeric(R)&&length(R)==1L&&is.finite(R)&&R>=2&&R==floor(R),
        'DELTA_DOMAIN','compatible finite Jacobian and covariance with at least two replications required')
    J%*%S%*%t(J)/R
}
# Exact-count profiles keep their established arithmetic ordering.
sl_c4_binary_rate_mcse <- function(K,B){
    sl_w1b_need(is.numeric(B)&&length(B)==1L&&is.finite(B)&&B>=2&&B==floor(B)&&
        is.numeric(K)&&length(K)==1L&&is.finite(K)&&K>=0&&K<=B&&K==floor(K),
        'MCSE_COUNTS','valid complete binary counts required')
    K<-as.double(K);B<-as.double(B)
    sqrt(K*(B-K)/(B*B*(B-1)))
}
# Explicit internal numerical preview. Only named, existing mathematical
# transforms are considered; no arbitrary callbacks or new public syntax.
# Premises are caller-declared conditions for a hypothetical model, NOT
# authenticated evidence. Even when all are TRUE, scientific admission
# and uncertainty authorization remain FALSE.
sl_c4_regular_delta <- function(values,unit_keys,expected_units,columns,expected_columns,recorded,
                                 transform,premises){
    need<-sl_w1b_need
    need(is.character(transform)&&length(transform)==1L&&!is.na(transform)&&
        transform %in% c('identity','sqrt_expectation','conditional_ratio'),
        'DELTA_PROFILE','explicit internal regular transform required')
    labels<-c('fixed_iid_outer','finite_second_moment','population_regular','reference_compatible')
    need(is.logical(premises)&&identical(names(premises),labels)&&length(premises)==4L,
        'DELTA_PREMISES','explicit model-premise dispositions required')
    q<-sl_c4_joint_moments(values,unit_keys,expected_units,columns,expected_columns,recorded)
    out<-list(status='Withheld',reason=q$reason,transform=transform,premises=premises,
        denominator=NULL,point=NULL,jacobian=NULL,mcse=NULL,covariance=NULL,moments=q,
        population_zero_variance_established=FALSE,observed_zero_variation=NULL,
        scientific_admission=FALSE,uncertainty_authorized=FALSE,
        scope='conditional_numerical_delta_preview_not_scientific_mcse')
    d<-length(columns)
    if(transform=='sqrt_expectation')need(d==1L&&all(is.na(values[[1L]])|values[[1L]]>=0),
        'DELTA_PROFILE','one nonnegative contribution column required')
    if(transform=='conditional_ratio')need(d==2L&&all(is.na(values[[2L]])|values[[2L]] %in% 0:1)&&
        all(is.na(values[[1L]])|is.na(values[[2L]])|values[[2L]]==1|values[[1L]]==0),
        'DELTA_PROFILE','aligned numerator and binary eligibility contribution required')
    if(q$status!='MomentsAvailable'){out$status<-q$status;return(out)}
    m<-unname(q$mean);R<-q$denominator
    if(transform=='sqrt_expectation'&&m[1L]<=0){out$status<-'NonregularObservedZeroRisk';out$reason<-'positive_represented_risk_required';return(out)}
    if(transform=='conditional_ratio'&&m[2L]<=0){out$status<-'UndefinedObservedDenominator';out$reason<-'positive_represented_denominator_required';return(out)}
    if(anyNA(premises)||!all(premises)){out$reason<-'model_premises_unestablished';return(out)}
    J<-switch(transform,identity=diag(d),sqrt_expectation=matrix(1/(2*sqrt(m[1L])),1L,1L),
        conditional_ratio=matrix(c(1/m[2L],-(m[1L]/m[2L])/m[2L]),1L,2L))
    point<-switch(transform,identity=m,sqrt_expectation=sqrt(m[1L]),conditional_ratio=m[1L]/m[2L])
    # Keep normalized covariance as the numerical authority for the preview.
    # Refuse a nonfinite/underflowed scaled Jacobian or covariance instead
    # of silently giving a zero standard error.
    A<-sweep(J,2L,unname(q$scale),'*')
    if(any(!is.finite(J))||any(!is.finite(point))||any(!is.finite(A))||
        any(A==0&J!=0&matrix(rep(q$scale,each=nrow(J)),nrow(J))!=0)){
        out$status<-'NumericalUnavailable';out$reason<-'unrepresentable_scaled_jacobian';return(out)}
    # Normalize each output influence row before the quadratic form.
    a<-apply(abs(A),1L,max);N<-A
    for(i in seq_len(nrow(A)))if(a[i]>0)N[i,]<-A[i,]/a[i]
    V<-sl_c4_delta_covariance(N,q$normalized_covariance,R)
    if(any(!is.finite(V))||any(diag(V)<0)){
        out$status<-'NumericalUnavailable';out$reason<-'unavailable_delta_covariance';return(out)}
    se<-a*sqrt(diag(V))
    if(any(!is.finite(se))||any(se==0&a>0&diag(V)>0)){
        out$status<-'NumericalUnavailable';out$reason<-'unrepresentable_delta_mcse';return(out)}
    out$status<-'ConditionalNumericalPreviewAvailable';out$reason<-NULL;out$denominator<-R
    out$point<-point;out$jacobian<-J;out$mcse<-se
    out$covariance<-list(scale=a,normalized=V,representation='factored_binary64_delta_covariance')
    out$observed_zero_variation<-diag(V)==0;out
}
# Canonical registered numerical kernels, preserving predecessor arithmetic.
sl_c4_paired_binary_mcse <- function(counts) {
    m <- sl_c4_binary_count_moments(counts)
    B <- as.double(m$n)
    d <- as.double(m$joint_counts$n10)-as.double(m$joint_counts$n01)
    k <- as.double(m$joint_counts$n10)+as.double(m$joint_counts$n01)
    numerator <- B*k-d*d
    denominator <- B*B*(B-1)
    sl_w1b_need(numerator>=0&&denominator>0,'MCSE_VARIANCE','nonnegative exact count numerator and positive denominator required')
    v <- numerator/denominator
    s <- sqrt(v)
    sl_w1b_need(is.finite(v)&&is.finite(s)&&(numerator==0||s>0),'MCSE_NUMERICAL','finite represented MCSE required')
    list(n=m$n,joint_counts=m$joint_counts,difference_mean=d/B,
         variance_numerator=numerator,variance_denominator=denominator,
         estimated_mean_variance=v,mcse=s,observed_zero_variation=numerator==0,
         population_zero_variance_established=FALSE,
         representation='bounded_exact_count_numerator_denominator_binary64_division_sqrt',
         variance_convention='sample_variance_over_replication_count')
}

sl_c4_root_expectation_delta <- function(v,B,recorded){
    point<-sl_w2e3_reduce_local(v,B,recorded)
    out<-list(status='Withheld',reason=point$reason,point=point$value,denominator=NULL,
        mcse=NULL,scaled_sd=NULL,observed_zero_variation=NULL,population_zero_variance_established=FALSE,
        representation='binary64_scaled_delta_plugin_not_certified_exact')
    if(point$status!='Available')return(out)
    if(B<2L){out$status<-'InsufficientReplications';out$reason<-'sample_variance_requires_two_units';return(out)}
    if(point$mean_squared_error==0){out$status<-'NonregularZeroRisk';out$reason<-'sqrt_derivative_not_defined_at_zero';return(out)}
    a<-max(v);w<-v/a;m<-mean(w)
    # Scale centered differences before squaring; no raw fourth powers.
    # Subtract the first original contribution before scaling so that a
    # small representable difference is not erased by normalization.
    d<-(v-v[[1L]])/a;d<-d-mean(d);s<-max(abs(d))
    sd0<-if(s==0)0.0 else s*sqrt(sum((d/s)^2)/(B-1L))
    equal<-all(v==v[[1L]])
    if(!is.finite(sd0)||(!equal&&sd0==0)||!is.finite(m)||m<=0){
        out$status<-'NumericalUnavailable';out$reason<-'scaled_moments_unavailable';return(out)
    }
    z<-(sqrt(a)/(2*sqrt(as.double(B))*sqrt(m)))*sd0
    if(!is.finite(z)||(!equal&&z==0)){
        out$status<-'NumericalUnavailable';out$reason<-'represented_delta_mcse_unavailable';return(out)
    }
    out$status<-'ModelBasedMCSEAvailable';out$reason<-NULL;out$denominator<-B
    out$mcse<-z;out$scaled_sd<-sd0;out$observed_zero_variation<-equal
    out
}

# C4.9 L03: common paired arithmetic. The caller owns the scientific
# identity, population and custody checks; no implicit marginal fallback.
sl_c4_binary_pair_counts <- function(a,b){
    sl_w1b_need(is.numeric(a)&&is.numeric(b)&&is.null(attributes(a))&&is.null(attributes(b))&&
        length(a)==length(b)&&length(a)>0L&&all(a %in% 0:1)&&all(b %in% 0:1),
        'PAIR_OPERAND','complete aligned binary contributions required')
    list(n00=sum(a==0&b==0),n01=sum(a==0&b==1),n10=sum(a==1&b==0),n11=sum(a==1&b==1))
}
# Internal numerical candidate for a declared same-scenario joint cohort.
# Identities and classification are supplied by source-reconstructed callers.
# This does not establish scientific admission, conditional-law moments,
# cross-scenario coupling, or independence from matching identifiers.
sl_c4_comparison <- function(values,unit_keys,expected_units,columns,expected_columns,recorded,
                              membership,population,contrast,transform,premises,scenario,expected_scenario){
    need<-sl_w1b_need
    need(is.character(scenario)&&length(scenario)==1L&&!is.na(scenario)&&nzchar(scenario)&&
        identical(scenario,expected_scenario),'COMPARISON_SCENARIO','same source scenario required; cross-scenario comparison unsupported')
    q<-sl_c4_contribution_block(values,unit_keys,expected_units,columns,expected_columns,recorded)
    B<-q$declared;d<-length(columns)
    need(is.character(population)&&length(population)==1L&&!is.na(population)&&
        population %in% c('complete_eligible','jointly_available')&&
        is.list(membership)&&is.null(attributes(membership))&&length(membership)==d&&
        all(vapply(membership,function(v)is.logical(v)&&is.null(attributes(v))&&length(v)==B,logical(1))),
        'COMPARISON_POPULATION','explicit ordered population memberships required')
    need(is.matrix(contrast)&&is.double(contrast)&&ncol(contrast)==d&&nrow(contrast)>=1L&&
        all(is.finite(contrast))&&identical(colnames(contrast),columns)&&
        !is.null(rownames(contrast))&&!anyNA(rownames(contrast))&&all(nzchar(rownames(contrast)))&&
        !anyDuplicated(rownames(contrast)),'COMPARISON_CONTRAST','finite ordered contrast with explicit output identities required')
    need(is.character(transform)&&length(transform)==1L&&!is.na(transform)&&
        transform %in% c('identity','sqrt_expectation'),'COMPARISON_TRANSFORM','registered numerical comparison transform required')
    labs<-c('fixed_iid_outer','finite_second_moment','population_regular','reference_compatible','joint_dependence_compatible','conditional_population_model')
    need(is.logical(premises)&&identical(names(premises),labs)&&length(premises)==length(labs),
        'COMPARISON_PREMISES','explicit model premise dispositions required')
    if(transform=='sqrt_expectation')need(all(vapply(values,function(v)all(is.na(v)|v>=0),logical(1))),
        'COMPARISON_TRANSFORM','nonnegative represented risk contributions required')
    # Membership and operand availability are distinct. A true membership
    # does not manufacture a contribution; false membership never means zero.
    joint<-Reduce(sl_c4_population_intersection,membership)
    pop<-sl_c4_population_summary(joint)
    out<-list(status='Withheld',reason='unknown_joint_membership',population=population,scenario=scenario,
        declared=B,recorded=recorded,population_summary=pop,units=NULL,columns=columns,denominator=NULL,
        point=NULL,method_values=NULL,moments=NULL,jacobian=NULL,mcse=NULL,covariance=NULL,
        uncertainty_status='Withheld',uncertainty_reason='point_unavailable',
        population_zero_variance_established=FALSE,scientific_admission=FALSE,uncertainty_authorized=FALSE,
        scope='same_scenario_conditional_numerical_comparison_preview')
    if(!pop$classification_complete)return(out)
    if(pop$included==0L){out$status<-'UndefinedEmptyCohort';out$reason<-'empty_joint_population';return(out)}
    if(population=='complete_eligible'&&(pop$included!=B||recorded!=B)){
        out$reason<-'incomplete_declared_eligible_population';return(out)}
    # Require complete roster recording even for selected cohorts in this
    # conservative profile; no inference from an unrecorded unit's mask.
    if(recorded!=B){out$reason<-'incomplete_declared_roster';return(out)}
    keep<-which(joint);v<-lapply(values,function(x)x[keep]);N<-length(keep)
    if(any(vapply(v,anyNA,logical(1)))){out$reason<-'missing_joint_contributions';return(out)}
    means<-vapply(v,mean,numeric(1))
    m<-if(transform=='identity')means else sqrt(means)
    point<-drop(contrast%*%m)
    if(any(!is.finite(m))||any(!is.finite(point))){out$status<-'NumericalUnavailable';out$reason<-'unrepresentable_comparison';return(out)}
    out$status<-'Available';out$reason<-NULL;out$denominator<-N;out$units<-unit_keys[keep]
    out$method_values<-setNames(m,columns);out$point<-setNames(point,rownames(contrast))
    if(N<2L){out$uncertainty_status<-'InsufficientReplications';out$uncertainty_reason<-'sample_covariance_requires_two_units';return(out)}
    if(transform=='sqrt_expectation'&&any(means<=0)){
        out$uncertainty_status<-'NonregularObservedZeroRisk';out$uncertainty_reason<-'positive_represented_risks_required';return(out)}
    # A selected-population uncertainty calculation requires a separate
    # conditional sampling premise; a complete eligible comparison does not.
    required<-if(population=='jointly_available')premises else premises[seq_len(5L)]
    if(anyNA(required)||!all(required)){out$uncertainty_reason<-'model_premises_unestablished';return(out)}
    z<-sl_c4_joint_moments(v,out$units,out$units,columns,columns,as.integer(N));out$moments<-z
    if(z$status!='MomentsAvailable'){out$uncertainty_status<-z$status;out$uncertainty_reason<-z$reason;return(out)}
    J<-if(transform=='identity')contrast else sweep(contrast,2L,2*sqrt(means),'/')
    A<-sweep(J,2L,unname(z$scale),'*')
    if(any(!is.finite(J))||any(!is.finite(A))||
        any(A==0&J!=0&matrix(rep(z$scale,each=nrow(J)),nrow(J))!=0)){
        out$uncertainty_status<-'NumericalUnavailable';out$uncertainty_reason<-'unrepresentable_scaled_jacobian';return(out)}
    a<-apply(abs(A),1L,max);M<-A
    for(i in seq_len(nrow(M)))if(a[i]>0)M[i,]<-A[i,]/a[i]
    V<-sl_c4_delta_covariance(M,z$normalized_covariance,N);se<-a*sqrt(pmax(0,diag(V)))
    if(any(!is.finite(V))||any(diag(V)<0)||any(!is.finite(se))||any(se==0&a>0&diag(V)>0)){
        out$uncertainty_status<-'NumericalUnavailable';out$uncertainty_reason<-'unrepresentable_comparison_uncertainty';return(out)}
    out$jacobian<-J;out$mcse<-setNames(se,rownames(contrast));out$covariance<-list(scale=a,normalized=V)
    out$uncertainty_status<-'ConditionalNumericalPreviewAvailable';out$uncertainty_reason<-NULL;out
}
# Preserve registered bounded full-cohort exact count arithmetic.
sl_c4_full_binary_joint <- function(a,b) {
    need <- sl_w1b_need
    B <- length(a)
    need(is.numeric(a)&&is.numeric(b)&&is.null(attributes(a))&&is.null(attributes(b))&&
         B>=1L&&B<=12000L&&length(b)==B&&all(a %in% 0:1)&&all(b %in% 0:1),
         'FULL_JOINT_SCOPE','complete aligned bounded binary vectors required')
    c0 <- sl_c4_binary_pair_counts(a,b)
    n <- as.double(unlist(c0,use.names=FALSE)); N <- as.double(B)
    need(sum(n)==N,'FULL_JOINT_ACCOUNTING','complete joint count required')
    d <- n[3]-n[2]; k <- n[3]+n[2]; u <- n[3]+n[4]; v <- n[2]+n[4]
    S <- NULL; mcse <- NULL; numerator <- NULL; denominator <- NULL; zero <- NULL
    if(B>=2L) {
        cross <- n[1]*n[4]-n[2]*n[3]
        S <- matrix(c(u*(N-u),cross,cross,v*(N-v)),2L,2L)/(N*(N-1))
        dimnames(S) <- list(c('left','right'),c('left','right'))
        numerator <- N*k-d*d;denominator <- N*N*(N-1)
        need(numerator>=0&&denominator>0&&denominator<2^53,
             'FULL_JOINT_VARIANCE','nonnegative exact count numerator and bounded denominator required')
        mcse <- sqrt(numerator/denominator);zero <- numerator==0
    }
    list(n=B,joint_counts=c0,mean=setNames(c(u/N,v/N),c('left','right')),
         difference=d/N,sample_covariance=S,variance_numerator=numerator,
         variance_denominator=denominator,mcse=mcse,observed_zero_variation=zero,
         population_zero_variance_established=FALSE,
         representation='exact_bounded_count_arithmetic_binary64_division_sqrt')
}

# Preserve the existing W3D numerical preview and its external moment gate.
sl_c4_paired_root_delta <- function(left,right,B,recorded){
    R<-sl_w2e3_reduce_local(left,B,recorded);S<-sl_w2e3_reduce_local(right,B,recorded)
    out<-list(status='Withheld',reason='incomplete_paired_eligible_cohort',denominator=NULL,value=NULL,point=NULL,
        observed_zero_variation=NULL,population_zero_variance_established=FALSE,
        representation='binary64_joint_delta_numerical_preview_not_scientific_mcse')
    if(R$status!='Available'||S$status!='Available')return(out)
    out$point<-R$value-S$value
    if(B<2L){out$status<-'InsufficientReplications';out$reason<-'sample_variance_requires_two_units';return(out)}
    if(R$mean_squared_error==0||S$mean_squared_error==0){
        out$status<-'NonregularZeroRisk';out$reason<-'sqrt_derivative_requires_positive_risks';return(out)
    }
    centered<-function(v){
        a<-max(v);w<-(v-v[[1L]])/a;d<-w-mean(w)
        d*(sqrt(a)/(2*sqrt(mean(v/a))))
    }
    l<-centered(left);r<-centered(right);z<-l-r
    if(any(!is.finite(z))){out$status<-'NumericalUnavailable';out$reason<-'nonfinite_influence';return(out)}
    z<-z-mean(z);scale<-max(abs(z))
    v<-if(scale==0)0.0 else scale*sqrt(sum((z/scale)^2)/(B-1L))/sqrt(as.double(B))
    if(!is.finite(v)||(scale>0&&v==0)){
        out$status<-'NumericalUnavailable';out$reason<-'unavailable_represented_delta';return(out)
    }
    out$status<-'NumericalPreviewAvailable';out$reason<-NULL;out$denominator<-B;out$value<-v
    out$observed_zero_variation<-scale==0;out
}

# C4.10 L03: reference discovery retains the C3 evidence vocabulary.
# Even an Exact descriptor is not exact admitted source evidence.
sl_c4_reference_uncertainty <- function(reg,reference,identity){
    q<-sl_c3_reference_discovery(reg,reference,identity)
    list(descriptor=q$descriptor,form=q$descriptor$form,
        disposition=if(q$descriptor$form=='Exact')'ExactCandidateNeedsSourceEvidence'else'Withheld',
        reason=switch(q$descriptor$form,Exact='source_exactness_and_compatible_use_required',
            Bounded='validated_enclosure_propagation_required',
            Approximate='numerical_error_propagation_required',
            Estimated='reference_uncertainty_and_joint_dependence_required',
            Unknown='reference_evidence_unavailable'),
        shared_reference_uncertainty_admitted=FALSE,scientific_admission=FALSE,uncertainty_authorized=FALSE)
}
# One linear covariance identity for supplied model covariance factors,
# including fixed weighted averages, correlated variables, balanced nested
# averages and shared references. No covariance is estimated here.
# Rows identify variables, columns identify supplied factor coordinates.
# The caller-declared premises are not evidence or scientific authorization.
# No implicit iid, random weights, independent reference or 1/R adjustment.
sl_c4_linear_covariance_preview <- function(factor,contrast,variables,expected_variables,premises){
    need<-sl_w1b_need
    keys<-function(x)is.character(x)&&is.null(attributes(x))&&length(x)>0L&&!anyNA(x)&&all(nzchar(x))&&!anyDuplicated(x)
    need(keys(variables)&&identical(variables,expected_variables)&&
        is.matrix(factor)&&is.double(factor)&&all(is.finite(factor))&&
        identical(rownames(factor),variables)&&keys(colnames(factor))&&
        is.matrix(contrast)&&is.double(contrast)&&all(is.finite(contrast))&&
        identical(colnames(contrast),variables)&&keys(rownames(contrast)),
        'LINEAR_COVARIANCE_ALIGNMENT','finite explicitly ordered model factor and contrast required')
    labs<-c('fixed_linear_map','joint_covariance_model','reference_compatible','replication_structure_compatible')
    need(is.logical(premises)&&identical(names(premises),labs)&&length(premises)==length(labs),
        'LINEAR_COVARIANCE_PREMISES','explicit model premise dispositions required')
    out<-list(status='Withheld',reason='model_premises_unestablished',variables=variables,
        contrast=contrast,premises=premises,covariance=NULL,standard_deviation=NULL,
        physical_unrepresentable=NULL,scientific_admission=FALSE,uncertainty_authorized=FALSE,
        covariance_estimated=FALSE,scope='supplied_model_linear_covariance_identity_only')
    if(anyNA(premises)||!all(premises))return(out)
    # Normalize each output loading row for the final Gram matrix. The
    # represented matrix product is not an outward error certificate.
    A<-contrast%*%factor
    if(any(!is.finite(A))){out$status<-'NumericalUnavailable';out$reason<-'unrepresentable_linear_loading';return(out)}
    a<-apply(abs(A),1L,max);N<-A
    for(i in seq_len(nrow(N)))if(a[i]>0)N[i,]<-N[i,]/a[i]
    V<-tcrossprod(N);sd<-a*sqrt(diag(V))
    if(any(!is.finite(V))||any(!is.finite(sd))||any(sd==0&a>0)){
        out$status<-'NumericalUnavailable';out$reason<-'unrepresentable_standard_deviation';return(out)}
    P<-matrix(0.0,nrow(V),ncol(V),dimnames=dimnames(V));lost<-matrix(FALSE,nrow(V),ncol(V),dimnames=dimnames(V))
    for(i in seq_len(nrow(V)))for(j in i:ncol(V)){
        x<-V[i,j];s<-min(a[i],a[j]);t<-max(a[i],a[j])
        v<-(x*s)*t
        if(x!=0&&s>0&&t>0&&(!is.finite(v)||v==0))v<-(x*t)*s
        bad<-x!=0&&s>0&&t>0&&(!is.finite(v)||v==0)
        P[i,j]<-P[j,i]<-if(bad)NA_real_ else v
        lost[i,j]<-lost[j,i]<-bad
    }
    out$status<-'ConditionalNumericalPreviewAvailable';out$reason<-NULL
    out$covariance<-list(scale=a,normalized=V,physical=P)
    out$standard_deviation<-sd;out$physical_unrepresentable<-lost;out
}
# Registered finite nested bootstrap evaluates one binary contribution per
# outer unit. Inner resamples are part of its procedure, not MCSE units.
# Preserve the existing W4B3 schema and exact arithmetic.
sl_c4_nested_outer_binary_reduce <- function(states,B){
    z<-sl_w2f3_reduce_local(states,B);R<-z$results[[1L]];F<-z$results[[4L]]
    U<-list(status='Withheld',denominator=NULL,value=NULL,reason=R$reason,observed_zero_variation=NULL,
        population_zero_variance_established=FALSE,applicability='ConditionalOnIdealIIDCompleteOuterBinaryContributions',
        representation='sample_variance_over_outer_count_binary64',uncertainty_admitted=FALSE)
    if(R$status=='Available'){
        if(B<2L){U$status<-'InsufficientReplications';U$reason<-'sample_variance_requires_two_outer_units'}
        else{
            K<-as.double(z$covered);N<-as.double(B)
            U$status<-'NumericalMCSEAvailable';U$denominator<-B
            U$value<-sl_c4_binary_rate_mcse(K,N);U$reason<-NULL;U$observed_zero_variation<-K==0||K==N
        }
    }
    list(declared=B,recorded=z$recorded,counts=z$counts,results=list(R=R,F=F,U=U),
        population='complete_declared_eligible_outer_cohort',inner_replicates=999L,scientific_mcse_authorized=FALSE)
}

# C4.11 L03: existing registered conditional sequential uncertainty.
# The finite schedule and exact grid arithmetic are preserved verbatim.
# No new sequential procedure, optional stopping guarantee for ordinary
# MCSE, or scientific authority from supplied counts.
sl_c4_sequence_procedure <- function(){
    list(schema='SimLang-W4C2-finite-look-Bernstein-v0.1',looks=as.list(seq.int(1000L,100000L,1000L)),
        level=list(numerator=95L,denominator=100L),tail_budget=list(numerator=1L,denominator=4000L),
        exponent=9L,grid_denominator=10000L,width_goal_ticks=100L,
        inequality='N*(K/N-p)^2<=18*p*(1-p)+6*abs(K/N-p)',
        endpoint_policy='outward_adjacent_grid_points_or_domain_boundary',
        scope='simultaneous_at_100_declared_looks_per_scenario',
        assumption='complete_ordered_iid_Bernoulli_outer_contributions_same_probability',
        backend_iid_established=FALSE,scientific_admission=FALSE)
}
# N=1000*m and p=j/10000. Let d=10*K-m*j.
# Multiplication by positive denominators gives exact comparison below.
# All integer intermediates <= 10^15+10^11 < 2^53; no transcendental calls.
sl_c4_sequence_accept <- function(N,K,j){
    m<-as.double(N)/1000;d<-10*as.double(K)-m*as.double(j)
    1000*d*d <= 18*m*as.double(j)*(10000-as.double(j))+60000*abs(d)
}
sl_c4_sequence_counts <- function(N,K){
    need<-sl_w1b_need
    N<-sl_5a_int(N,1000L,100000L);K<-sl_5a_int(K,0L,N)
    need(N%%1000L==0L,'PREC_CS_LOOK','one of the exact registered looks required')
    m<-as.double(N)/1000;D<-10000L
    # Nearest grid point to K/N. Within 1/(2D), so N*distance<=5<6.
    # Hence acceptance even at boundary, including K=0 or K=N.
    mid<-as.integer(floor((20*as.double(K)+m)/(2*m)))
    accept<-function(j)sl_c4_sequence_accept(N,K,j)
    need(accept(mid),'PREC_CS_ANCHOR','accepted grid anchor required')
    # On each side of K/N the inversion inequality is a convex quadratic
    # nonpositive at K/N. The accepted grid points form one interval.
    if(accept(0L)){L<-0L;first<-0L}else{
        a<-0L;b<-mid
        while(b-a>1L){c0<-a+(b-a)%/%2L;if(accept(c0))b<-c0 else a<-c0}
        L<-a;first<-b
    }
    if(accept(D)){U<-D;last<-D}else{
        a<-mid;b<-D
        while(b-a>1L){c0<-a+(b-a)%/%2L;if(accept(c0))a<-c0 else b<-c0}
        U<-b;last<-a
    }
    need(0L<=L&&L<=first&&first<=mid&&mid<=last&&last<=U&&U<=D&&
        accept(first)&&accept(last)&&(L==first||!accept(L))&&(U==last||!accept(U)),
        'PREC_CS_BRACKET','exact accepted/rejected boundary bracket required')
    width<-U-L
    list(schema='SimLang-W4C2-grid-confidence-set-v0.1',N=N,K=K,denominator=D,
        lower_tick=L,upper_tick=U,first_accepted_tick=first,last_accepted_tick=last,anchor_tick=mid,
        width_ticks=width,width_goal_ticks=100L,attained=width<=100L,
        lower_preview=L/D,upper_preview=U/D,width_preview=width/D,
        representation='exact_rational_grid_authoritative_binary64_previews_only',
        status='ConditionalModelConfidenceSet',scientific_admission=FALSE)
}

sl_c4_sequence_decision <- function(N,K){
    z<-sl_c4_sequence_counts(N,K)
    status<-if(z$attained)'PrecisionAchieved'else if(N==100000L)'BudgetExhausted'else'AwaitingLook'
    list(set=z,status=status,next_look=if(status=='AwaitingLook')N+1000L else NULL)
}


# Internal applicability/decision view for the exact registered procedure.
# Model premise flags do not certify the prefix or confer admission.
# Require an ordered complete prefix and compatible source/reference
# evidence as explicit hypothetical conditions; runtime custody is C5.
sl_c4_sequence_preview <- function(procedure,N,K,premises){
    need<-sl_w1b_need
    need(identical(procedure,sl_c4_sequence_procedure()),'PREC_CS_CONTRACT','exact registered finite-look procedure required')
    labs<-c('complete_ordered_prefix','iid_binary_outer','common_probability','reference_compatible','registered_monitoring')
    need(is.logical(premises)&&identical(names(premises),labs)&&length(premises)==length(labs),
        'PREC_CS_PREMISES','explicit sequential model premises required')
    # Validate look/count even when the scientific premises are absent.
    N<-sl_5a_int(N,1000L,100000L);K<-sl_5a_int(K,0L,N)
    need(N%%1000L==0L,'PREC_CS_LOOK','one of the exact registered looks required')
    out<-list(status='Withheld',reason='model_premises_unestablished',N=N,K=K,premises=premises,
        decision=NULL,point=NULL,mcse=NULL,stopped_mean_unbiasedness_established=FALSE,
        stopped_fixed_time_mcse_is_valid=FALSE,scientific_admission=FALSE,
        uncertainty_authorized=FALSE,stopping_authorized=FALSE,
        scope='conditional_registered_finite_look_numerical_preview_not_scientific_stop')
    if(anyNA(premises)||!all(premises))return(out)
    d<-sl_c4_sequence_decision(N,K)
    out$status<-'ConditionalNumericalPreviewAvailable';out$reason<-NULL;out$decision<-d
    # Terminal count arithmetic is only a preview, not proof of an
    # admissible earlier path or the first qualifying stopping time.
    if(d$status!='AwaitingLook')out$point<-K/N
    out
}
