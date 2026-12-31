# I6B: declared scenario-specific complete-cohort plug-in estimates only.
sl_6b_profile<-function()sl_installed_profile()
sl_6b_need<-sl_6a_need
# Internal reducer, not a scientific admission API. Shared scaling avoids
# overflow/underflow from directly forming squared errors or a raw sum.
sl_6b_reduce<-function(e,contract){
  sl_6b_need(is.numeric(e)&&is.null(dim(e))&&length(e)>0L,'REDUCTION_DOMAIN','nonempty error vector required')
  valid<-identical(contract$metric,'bias')&&identical(contract$contribution,'error')&&identical(contract$transform,'identity') || identical(contract$metric,'rmse')&&identical(contract$contribution,'squared_error')&&identical(contract$transform,'sqrt')
  sl_6b_need(valid,'REDUCTION_CONTRACT','unsupported contribution or transform')
  if(any(!is.finite(e)))return(list(status='NumericalUnavailable',value=NULL,reason='nonfinite_represented_error'))
  a<-max(abs(e))
  if(a==0)return(list(status='Available',value=0,reason=NULL))
  z<-sl_c4_scalar_functional(e,if(contract$metric=='bias')'error_mean'else'error_root_mean_square')
  if(z$status!='Available')return(list(status='NumericalUnavailable',value=NULL,reason='nonfinite_reduction'))
  list(status='Available',value=z$value,reason=NULL)
}
sl_6b_scenario<-function(c,rows,evaluations){
  rr<-Filter(function(r)identical(r$selector$scenario,c$scenario),rows)
  n<-length(rr);admitted<-Filter(function(r)identical(r$status,'Admitted'),rr)
  sl_6b_need(n==c$registered&&length(admitted)==c$counts$Admitted&&sum(unlist(c$counts))==n,'COHORT_ACCOUNTING','inconsistent replayed cohort')
  complete<-sl_c4_population_complete(c$declared,c$registered,length(admitted),c$unregistered==0L)
  # Canonical row order is inherited from I6A. No available-case estimates.
  errors<-if(complete)vapply(admitted,function(r){
    sl_6b_need(identical(r$estimate$role$identity,r$reference$truth_role$identity),'OPERAND_IDENTITY','target mismatch')
    sl_c4_values(r$estimate$outcome)[[1L]]-sl_c4_values(r$reference$outcome)[[1L]]
  },numeric(1),USE.NAMES=FALSE)else NULL
  lapply(evaluations,function(ev){
    k<-ev$contract
    sl_6b_need(identical(k$population,'eligible')&&identical(k$eligibility,'all_registered_outer_units_in_scenario')&&identical(k$missing_operands,'withhold_point_estimate'),'EVALUATION_CONTRACT','unsupported denominator contract')
    z<-if(complete)sl_6b_reduce(errors,k)else list(status='Withheld',value=NULL,reason=if(c$unregistered>0L)'incomplete_declared_roster'else'incomplete_admitted_operands')
    list(scenario=c$scenario,evaluation=ev$key,contract=k,declared=c$declared,registered=c$registered,unregistered=c$unregistered,admitted=length(admitted),counts=c$counts,denominator=if(complete)c$declared else NULL,contribution_keys=if(complete)vapply(admitted,function(r)r$key,character(1),USE.NAMES=FALSE)else NULL,status=z$status,value=z$value,reason=z$reason,representation='binary64_plugin_not_certified_exact',uncertainty=list(status='NotQualified',value=NULL))
  })
}
# The caller cannot supply a denominator, metric, error vector, or eligibility.
# Admission must be replay-verified against the current ledger on each use.
sl_6b_evaluate<-function(view,ledger,profile=sl_6b_profile()){
  a<-sl_6a_check(view,ledger,profile)
  results<-unlist(lapply(a$cohort,sl_6b_scenario,rows=a$rows,evaluations=a$evaluations),recursive=FALSE,use.names=FALSE)
  list(schema='SimLang-I6B-performance-v0.1',admission=a,results=results,scope='declared_bias_rmse_complete_scenario',uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_6b_check<-function(result,ledger,profile=sl_6b_profile()){
  z<-sl_6b_evaluate(result$admission,ledger,profile)
  sl_6b_need(identical(result,z),'PERFORMANCE_INTEGRITY','stale or modified performance view');z
}

# C4.1 (L03): pure cohort arithmetic over already reconstructed evidence.
# No eligibility predicate or scientific admission is established here.
sl_c4_population_complete <- function(declared,registered,available,roster_complete){
  count<-function(x)is.numeric(x)&&length(x)==1L&&is.null(attributes(x))&&is.finite(x)&&x>=0&&x==floor(x)
  sl_w1b_need(all(vapply(list(declared,registered,available),count,logical(1)))&&
      available<=registered&&registered<=declared&&is.logical(roster_complete)&&
      length(roster_complete)==1L&&!is.na(roster_complete),
      'EVALUATION_POPULATION','valid nested cohort counts required')
  roster_complete&&declared>0L&&registered==declared&&available==declared
}
sl_c4_population_summary <- function(membership){
  sl_w1b_need(is.logical(membership)&&is.null(attributes(membership)),
      'EVALUATION_POPULATION','plain logical membership vector required')
  n<-as.integer(sum(membership,na.rm=TRUE));u<-as.integer(sum(is.na(membership)))
  list(included=n,excluded=as.integer(length(membership)-n-u),unknown=u,
       classification_complete=u==0L,denominator=if(u==0L&&n>0L)n else NULL,
       status=if(u>0L)'UnknownMembership'else if(n==0L)'EmptyPopulation'else'ClassifiedPopulation',
       scientific_admission=FALSE)
}
# Existing fixed eligible W2F state profile, not general failure semantics.
sl_c4_population_states <- function(states,B,code='FAIL_POPULATION',message='complete fixed eligible state vector required'){
  labels<-c('Pending','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable','Covered','Uncovered')
  sl_w1b_need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&is.character(states)&&
       is.null(attributes(states))&&length(states)==B&&!anyNA(states)&&all(states %in% labels),code,message)
  unknown<-states %in% c('Pending','Unresolved')
  successful<-states %in% c('ValidReferenceUnavailable','Covered','Uncovered')
  available<-states %in% c('Covered','Uncovered')
  successful[unknown]<-NA;available[unknown]<-NA
  list(counts=setNames(lapply(labels,function(s)as.integer(sum(states==s))),labels),
       eligible=rep(TRUE,B),successful=successful,available=available)
}
# Roster identity/alignment belongs to the source-reconstructed caller.
sl_c4_population_intersection <- function(left,right){
  sl_w1b_need(is.logical(left)&&is.logical(right)&&is.null(attributes(left))&&
       is.null(attributes(right))&&length(left)==length(right),
       'EVALUATION_POPULATION','aligned plain population masks required')
  left&right
}

# C4.2 (L03): failure-aware fixed-eligible arithmetic, not admission.
# The roster and the required scientific port must already be reconstructed.
# Pending/unresolved are not terminal failures; reference availability is
# irrelevant to a method-failure indicator.
sl_fixed_terminal_failure_local <- function(B,P,U,F){
    sl_w1b_need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
        all(vapply(list(P,U,F),function(x)is.integer(x)&&length(x)==1L&&!is.na(x)&&x>=0L,logical(1)))&&
        as.double(P)+U+F<=B,'FAIL_POPULATION','valid fixed eligible failure counts required')
    if(P+U==0L)list(status='Available',denominator=B,value=F/B,reason=NULL)
    else list(status='Withheld',denominator=NULL,value=NULL,reason=if(P>0L)'incomplete_declared_roster'else'unresolved_method_outcomes')
}

# Existing fixed-eligible binary coverage profile only. This explicit joint
# event has zero contribution on known scientific failure, unlike coverage.
# Never use a failure zero as a missing coverage membership.
sl_c4_joint_success_coverage <- function(B,K,L,F){
    sl_w1b_need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
        all(vapply(list(K,L,F),function(x)is.integer(x)&&length(x)==1L&&!is.na(x)&&x>=0L,logical(1)))&&
        as.double(K)+L+F<=B,'FAIL_POPULATION','valid fixed eligible binary joint counts required')
    if(as.double(K)+L+F==B)list(status='Available',denominator=B,value=K/B,reason=NULL)
    else list(status='Withheld',denominator=NULL,value=NULL,reason=NULL)
}
# Full hypothetical binary completion cube, not a sampling confidence set
# or proof of existence of a valid counterfactual scientific outcome.
sl_c4_binary_completion_bounds <- function(B,K,L){
    sl_w1b_need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
        all(vapply(list(K,L),function(x)is.integer(x)&&length(x)==1L&&!is.na(x)&&x>=0L,logical(1)))&&
        as.double(K)+L<=B,'FAIL_POPULATION','valid fixed eligible binary completion counts required')
    A<-K+L
    list(status='CompletionBoundsAvailable',denominator=B,
        value=list(lower=K/B,upper=(as.double(K)+B-A)/B),reason=NULL,
        resolved_favorable=K,resolved_unfavorable=L,unresolved=B-A,
        scope='hypothetical_binary_outer_completion_not_sampling_confidence_interval')
}

# C4.3 (L03): represented, complete-eligible contribution contracts.
# A source-reconstructed caller binds exact evaluation, target, port and roster.
# Neither a raw numerical vector nor this descriptor establishes admission.
sl_c4_contribution_profiles <- function(){
    list(error_mean=list(carrier='Real',representation='error_factor',functional='identity_expectation'),
         error_root_mean_square=list(carrier='Real',representation='error_factor_square_implicit',functional='root_mean_square'),
         nonnegative_mean=list(carrier='NonnegativeReal',representation='represented_contribution',functional='identity_expectation'),
         squared_error_root_mean=list(carrier='NonnegativeReal',representation='represented_squared_error',functional='sqrt_expectation'),
         binary_mean=list(carrier='Probability',representation='represented_binary_indicator',functional='identity_expectation'))
}
# Column identity and ordering are not inferred from shape. The caller must
# supply its verified source-derived keys and exact required roster.
# This pure numerical boundary is not a new language type or admission API.
sl_c4_contribution_block <- function(values,unit_keys,expected_units,columns,expected_columns,recorded){
    need<-sl_w1b_need
    keys<-function(k)is.character(k)&&is.null(attributes(k))&&!anyNA(k)&&all(nzchar(k))&&!anyDuplicated(k)
    need(keys(unit_keys)&&keys(expected_units)&&identical(unit_keys,expected_units)&&
        keys(columns)&&keys(expected_columns)&&identical(columns,expected_columns)&&length(columns)>0L,
        'CONTRIBUTION_ALIGNMENT','exact ordered unit and contribution identities required')
    need(is.list(values)&&is.null(attributes(values))&&length(values)==length(columns)&&
        is.integer(recorded)&&length(recorded)==1L&&!is.na(recorded)&&recorded>=0L&&recorded<=length(unit_keys),
        'CONTRIBUTION_SHAPE','ordered contribution columns and valid recorded count required')
    B<-length(unit_keys)
    need(all(vapply(values,function(v)is.double(v)&&is.null(attributes(v))&&length(v)==B&&!any(is.nan(v))&&
        all(is.na(v)|is.finite(v))&&sum(!is.na(v))<=recorded,logical(1))),
        'CONTRIBUTION_VALUES','finite represented contributions or explicit absence required')
    present<-lapply(values,function(v)!is.na(v))
    need(sum(Reduce('|',present))<=recorded,'CONTRIBUTION_VALUES','distinct units with any contribution cannot exceed recorded count')
    joint<-Reduce(sl_c4_population_intersection,present)
    list(units=unit_keys,columns=columns,values=values,declared=B,recorded=recorded,
         joint_available=sum(joint),complete=sl_c4_population_complete(B,recorded,sum(joint),recorded==B),
         scientific_admission=FALSE,uncertainty_authorized=FALSE)
}
# Shared vector validation for the existing represented nonnegative profiles.
# The shape is a declared cohort vector, not a newly inferred scientific type.
sl_c4_nonnegative_contributions <- function(v,B,recorded,code,message){
    sl_w1b_need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
         is.integer(recorded)&&length(recorded)==1L&&!is.na(recorded)&&recorded>=0L&&recorded<=B&&
         is.double(v)&&is.null(attributes(v))&&length(v)==B&&!any(is.nan(v))&&
         all(is.na(v)|is.finite(v)&v>=0)&&sum(!is.na(v))<=recorded,code,message)
    available<-as.integer(sum(!is.na(v)))
    list(available=available,complete=sl_c4_population_complete(B,recorded,available,recorded==B))
}
# Shared finite scalar numerical transforms. Keep different representations:
# error factors are not interchangeable with already rounded squares.
sl_c4_scalar_functional <- function(v,profile){
    need<-sl_w1b_need
    need(is.character(profile)&&length(profile)==1L&&!is.na(profile)&&
        profile %in% names(sl_c4_contribution_profiles()),'CONTRIBUTION_PROFILE','registered scalar functional required')
    need(is.numeric(v)&&is.null(dim(v))&&length(v)>0L,
        'CONTRIBUTION_VALUES','nonempty numerical vector required')
    if(any(!is.finite(v)))return(list(status='NumericalUnavailable',value=NULL,moment=NULL,reason='nonfinite_contribution'))
    if(profile %in% c('nonnegative_mean','squared_error_root_mean'))
        need(all(v>=0),'CONTRIBUTION_DOMAIN','nonnegative contributions required')
    if(profile=='binary_mean')need(all(v %in% 0:1),'CONTRIBUTION_DOMAIN','binary indicators required')
    a<-max(abs(v))
    if(profile=='error_root_mean_square'){
        z<-if(a==0)0 else a*sqrt(mean((v/a)^2))
        return(list(status=if(is.finite(z))'Available'else'NumericalUnavailable',value=if(is.finite(z))unname(z)else NULL,moment=NULL,
                    reason=if(is.finite(z))NULL else'nonfinite_reduction'))
    }
    if(profile=='squared_error_root_mean'){
        m<-if(a==0)0.0 else a*mean(v/a)
        if(!is.finite(m)||(m==0&&a>0))return(list(status='NumericalUnavailable',value=NULL,moment=NULL,reason='unavailable_represented_mean_squared_error'))
        z<-sqrt(m)
        if(!is.finite(z)||(z==0&&m>0))return(list(status='NumericalUnavailable',value=NULL,moment=NULL,reason='unavailable_represented_root'))
        return(list(status='Available',value=z,moment=m,reason=NULL))
    }
    z<-mean(v)
    ok<-is.finite(z)&&!(profile=='nonnegative_mean'&&z==0&&any(v>0))
    list(status=if(ok)'Available'else'NumericalUnavailable',value=if(ok)unname(z)else NULL,
         moment=if(ok)unname(z)else NULL,reason=if(ok)NULL else'unavailable_represented_mean')
}

sl_fixed_nonnegative_mean_local <- function(losses,B,recorded,operation,code){
    q<-sl_c4_nonnegative_contributions(losses,B,recorded,code,'aligned nonnegative represented losses required')
    available<-q$available
    out <- list(operation=operation,declared=B,recorded=recorded,available=available,
         denominator=NULL,value=NULL,status='Withheld',reason=if(recorded<B)'incomplete_declared_cohort'else'incomplete_admitted_operands',
         mcse=NULL,representation='binary64_plugin_not_certified_exact')
    if(!q$complete)return(out)
    z<-sl_c4_scalar_functional(losses,'nonnegative_mean')
    if(z$status!='Available'){out$reason<-z$reason;return(out)}
    v<-z$value
    out$denominator <- B;out$value <- v;out$status <- 'Available';out$reason <- NULL
    out
}

sl_c4_squared_error_root_reduce <- function(v,B,recorded){
    q<-sl_c4_nonnegative_contributions(v,B,recorded,'METRIC_REDUCTION','aligned finite nonnegative squares required')
    available<-q$available
    out<-list(operation='sqrt_expectation',contribution='squared_error',declared=B,recorded=recorded,available=available,
        denominator=NULL,mean_squared_error=NULL,value=NULL,status='Withheld',
        reason=if(recorded<B)'incomplete_declared_cohort'else'incomplete_admitted_operands',
        representation='binary64_plugin_not_certified_exact',mcse=NULL)
    if(!q$complete)return(out)
    z<-sl_c4_scalar_functional(v,'squared_error_root_mean')
    if(z$status!='Available'){out$status<-z$status;out$reason<-z$reason;return(out)}
    m<-z$moment;val<-z$value
    out$denominator<-B;out$mean_squared_error<-m;out$value<-val;out$status<-'Available';out$reason<-NULL
    out
}

# C4.4: internal fixed-reference scalar point-performance profile.
# The new functionals are numerical candidates, not registered public syntax.
# Explicitly distinguish empirical distribution variability (divisor R) from
# sample SD (R-1), which is a different estimator and not selected here.
# No MCSE, ideal-law exactness, or general reference admission is implied.
sl_c4_point_profiles <- function(){
    list(bias=list(contribution='error',functional='identity_expectation',units='target'),
         rmse=list(contribution='error_factor',functional='root_mean_square',units='target'),
         mse=list(contribution='error_factor',functional='mean_square',units='target_squared'),
         mae=list(contribution='absolute_error',functional='identity_expectation',units='target'),
         absolute_bias=list(contribution='error',functional='absolute_expectation',units='target'),
         empirical_estimator_sd=list(contribution='estimate',functional='empirical_centered_root_second_moment',units='target',divisor='R',sample_sd=FALSE),
         empirical_estimator_variance=list(contribution='estimate',functional='empirical_centered_second_moment',units='target_squared',divisor='R',sample_variance=FALSE))
}
# Stable physical squared units, with explicit represented underflow/overflow
# refusal. Scale before squaring, do not square the final rounded RMSE.
sl_c4_point_scaled_square <- function(a,m){
    if(a==0||m==0)return(0.0)
    if(a>=1){v<-(a*m)*a}else{v<-(a*a)*m}
    if(!is.finite(v)||v==0)NULL else v
}
sl_c4_point_functional <- function(estimates,truth,metric,B,recorded){
    need<-sl_w1b_need
    need(is.character(metric)&&length(metric)==1L&&!is.na(metric)&&metric %in% names(sl_c4_point_profiles()),
        'POINT_PROFILE','explicit registered internal point profile required')
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=0L&&
        is.integer(recorded)&&length(recorded)==1L&&!is.na(recorded)&&recorded>=0L&&recorded<=B&&
        is.double(estimates)&&is.null(attributes(estimates))&&length(estimates)==B&&!any(is.nan(estimates))&&
        sum(!is.na(estimates))<=recorded&&is.double(truth)&&length(truth)==1L&&is.null(attributes(truth))&&is.finite(truth),
        'POINT_CONTRIBUTIONS','aligned fixed-reference scalar contribution profile required')
    n<-as.integer(sum(!is.na(estimates)))
    out<-list(metric=metric,profile=sl_c4_point_profiles()[[metric]],declared=B,recorded=recorded,available=n,
        denominator=NULL,value=NULL,status='Withheld',reason=if(recorded<B)'incomplete_declared_cohort'else'incomplete_admitted_operands',
        representation='binary64_plugin_not_certified_exact',scientific_admission=FALSE,uncertainty_authorized=FALSE)
    if(B==0L){out$status<-'UndefinedEmptyCohort';out$reason<-'empty_declared_cohort';return(out)}
    if(!sl_c4_population_complete(B,recorded,n,recorded==B))return(out)
    unavailable<-function(reason){z<-out;z$status<-'NumericalUnavailable';z$reason<-reason;z}
    if(any(!is.finite(estimates)))return(unavailable('nonfinite_estimate'))
    if(metric %in% c('empirical_estimator_sd','empirical_estimator_variance')){
        # Use a direct centered difference from a retained estimate whenever
        # finite, avoiding catastrophic cancellation for large common offsets.
        d<-estimates-estimates[[1L]]
        if(any(!is.finite(d))){
            a<-max(abs(estimates));x<-estimates/a;d<-x-x[[1L]]
        }else{
            a<-max(abs(d));if(a>0)d<-d/a
        }
        m<-mean((d-mean(d))^2)
        if(m==0&&any(estimates!=estimates[[1L]]))return(unavailable('unavailable_represented_variability'))
        v<-if(metric=='empirical_estimator_sd')a*sqrt(m)else sl_c4_point_scaled_square(a,m)
        if(is.null(v)||!is.finite(v)||(m>0&&v==0))return(unavailable('unavailable_represented_variability'))
    }else{
        e<-estimates-truth
        if(any(!is.finite(e)))return(unavailable('nonfinite_represented_error'))
        if(metric %in% c('bias','rmse')){
            z<-sl_c4_scalar_functional(e,if(metric=='bias')'error_mean'else'error_root_mean_square')
            if(z$status!='Available')return(unavailable(z$reason))
            v<-z$value
        }else if(metric=='absolute_bias'){
            z<-sl_c4_scalar_functional(e,'error_mean')
            if(z$status!='Available')return(unavailable(z$reason))
            v<-abs(z$value)
        }else if(metric=='mae'){
            z<-sl_c4_scalar_functional(abs(e),'nonnegative_mean')
            if(z$status!='Available')return(unavailable(z$reason))
            v<-z$value
        }else{
            a<-max(abs(e));m<-if(a==0)0.0 else mean((e/a)^2)
            v<-sl_c4_point_scaled_square(a,m)
            if(is.null(v))return(unavailable('unavailable_represented_mean_squared_error'))
        }
    }
    out$denominator<-B;out$value<-unname(v);out$status<-'Available';out$reason<-NULL;out
}

# C4.5: internal represented inferential and structured contribution profiles.
# Truth comes from the source-bound caller, never the observed decision.
# These routines do not create procedure roles, authorize operands or certify
# coverage/calibration. No new source syntax or operation registration.
sl_c4_hypothesis_eligibility <- function(population,truth){
    sl_w1b_need(is.character(population)&&length(population)==1L&&!is.na(population)&&
        population %in% c('eligible','null','alternative')&&is.logical(truth)&&length(truth)==1L,
        'TEST_ELIGIBILITY','registered population and source Boolean truth required')
    switch(population,eligible=TRUE,null=truth,alternative=!truth)
}
# Binary rate over the explicitly selected complete eligible population.
# NA is absence of a membership or decision, not a zero.
sl_c4_inferential_binary <- function(values,B,recorded,metric,truth=NA){
    need<-sl_w1b_need
    need(is.character(metric)&&length(metric)==1L&&!is.na(metric)&&
        metric %in% c('coverage','noncoverage','rejection_rate','size','power'),
        'INFERENTIAL_PROFILE','registered internal binary metric required')
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=0L&&is.integer(recorded)&&
        length(recorded)==1L&&!is.na(recorded)&&recorded>=0L&&recorded<=B&&
        (is.numeric(values)||is.logical(values))&&is.null(attributes(values))&&
        length(values)==B&&!any(is.nan(values))&&all(is.na(values)|values %in% 0:1)&&
        sum(!is.na(values))<=recorded,
        'INFERENTIAL_CONTRIBUTIONS','aligned binary contributions or explicit absence required')
    eligible<-sl_c4_hypothesis_eligibility(switch(metric,size='null',power='alternative','eligible'),truth)
    out<-list(status='Withheld',denominator=NULL,value=NULL,reason='incomplete_admitted_operands')
    if(is.na(eligible)){out$reason<-'unknown_eligibility';return(out)}
    if(!eligible||B==0L){out$status<-'EmptyEligibleCohort';out$reason<-'no_eligible_units';return(out)}
    if(!sl_c4_population_complete(B,recorded,sum(!is.na(values)),recorded==B))return(out)
    # Retain sum/B convention of the registered rejection reducer.
    # Complement indicators before aggregation, not a failure imputation.
    v<-if(metric=='noncoverage')1-values else values
    out$status<-'Available';out$denominator<-B;out$value<-sum(v)/B;out$reason<-NULL;out
}
# Length of a finite represented closed scalar interval. A reference is not
# required for this operation; no coverage membership is manufactured.
sl_c4_interval_length <- function(lower_bits,upper_bits){
    a<-sl_c3_represented_scalar(lower_bits,'INTERVAL_LENGTH_BITS','finite canonical represented endpoint required')
    b<-sl_c3_represented_scalar(upper_bits,'INTERVAL_LENGTH_BITS','finite canonical represented endpoint required')
    sl_w1b_need(a<=b,'INTERVAL_LENGTH_ORDER','ordered closed interval required')
    d<-b-a
    if(!is.finite(d))return(list(status='NumericalUnavailable',value=NULL,reason='unrepresentable_interval_length'))
    list(status='Available',value=if(d==0)0.0 else d,reason=NULL)
}
sl_c4_interval_length_reduce <- function(lengths,B,recorded){
    sl_fixed_nonnegative_mean_local(lengths,B,recorded,'mean_interval_length','INTERVAL_LENGTH_REDUCTION')
}

# C4.6 L03 bridge for the existing C1-validated staged metric template.
# The source binder owns syntax and role identity. This boundary accepts
# only the exact reconstructed descriptor, never arbitrary callbacks.
sl_c4_metric_profile <- function(template){
    need<-sl_w1b_need
    need(is.list(template)&&identical(template$contribution,'squared_error')&&
        identical(template$functional,'sqrt_expectation')&&
        identical(template$contribution_stage,'replicate')&&
        identical(template$functional_stage,'population')&&
        identical(sl_i3_canonical(template$contribution_type),sl_i3_canonical(sl_c_type('NonnegativeReal')))&&
        identical(sl_i3_canonical(template$value_type),sl_i3_canonical(sl_c_type('NonnegativeReal'))),
        'METRIC_PROFILE','existing staged squared-error root-expectation contract required')
    list(contribution='represented_squared_error',functional='squared_error_root_mean',
         population='eligible',denominator_policy='complete_declared_eligible_cohort',
         missing_operands='withhold_point_estimate',scientific_admission=FALSE)
}
# Source-reconstructed W2E and C1 descriptors share the numerical contract.
# A descriptor alone does not authorize a contribution or a reduction.
sl_c4_metric_template_reduce <- function(template,v,B,recorded){
    p<-sl_c4_metric_profile(template)
    sl_w1b_need(identical(p$functional,'squared_error_root_mean'),'METRIC_PROFILE','registered functional required')
    sl_c4_squared_error_root_reduce(v,B,recorded)
}
# Existing represented contribution arithmetic, relocated unchanged.
sl_c4_metric_square <- function(estimate_bits,truth_bits){
    need<-sl_w1b_need
    decode<-function(bits){
        v<-sl_a4_unhex(bits);need(is.finite(v)&&identical(sl_a4_hex(v),bits),'METRIC_BITS','canonical finite represented operand required');v
    }
    e<-decode(estimate_bits)-decode(truth_bits);z<-e*e
    if(!is.finite(e)||!is.finite(z)||(z==0&&e!=0))return(list(status='ContributionUnavailable',error_bits=NULL,squared_error_bits=NULL))
    list(status='RegisteredAdmitted',error_bits=sl_a4_hex(if(e==0)0.0 else e),squared_error_bits=sl_a4_hex(if(z==0)0.0 else z))
}

# C5.8 L03: source-bound complete destination cohort projection. Only
# receives locally admitted rows from C04, never caller-supplied operands.
sl_c5_extension_evaluate_local <- function(ctx,a){
    need<-sl_w1b_need;h<-ctx$plan$identity;B<-h$destination_replicates
    need(identical(a$plan_id,ctx$plan$plan_id)&&identical(a$schema,'SimLang-C5-extension-admission-v0.1'),
        'EXT_EVALUATION_CONTEXT','aligned locally admitted destination evidence required')
    p<-ctx$destination
    rows<-lapply(seq_along(p$rows),function(i){
        sc<-p$rows[[i]];rr<-Filter(function(r)identical(r$unit$scenario,sc$scenario),a$rows)
        ids<-vapply(rr,function(r)r$unit$replicate,integer(1),USE.NAMES=FALSE)
        need(!anyDuplicated(ids)&&all(ids>=1L&ids<=B),'EXT_EVALUATION_ROSTER','distinct registered destination units required')
        res<-lapply(sc$evaluations,function(e){
            need(e$operation %in% c('rmse','coverage')&&identical(e$cohort$scenario,sc$scenario)&&
                identical(e$cohort$declared,B)&&length(e$ports)==1L&&length(e$roles)==1L,
                'EXT_EVALUATION_CONTRACT','registered destination marginal contract required')
            values<-lapply(rr,function(r){
                if(!length(r$ports))return(NULL)
                found<-Filter(function(q)identical(q$port,e$ports[[1L]]),unlist(r$ports,recursive=FALSE,use.names=FALSE))
                need(length(found)==1L&&identical(found[[1L]]$role,e$roles[[1L]])&&identical(found[[1L]]$unit,r$unit),
                    'EXT_EVALUATION_PORT','unique aligned destination evaluation port required')
                if(found[[1L]]$status=='ScopedRepresentedAdmitted')found[[1L]]$value else NULL
            })
            n<-sum(!vapply(values,is.null,logical(1)))
            complete<-sl_c4_population_complete(B,length(rr),n,identical(sort(ids),seq_len(B)))
            z<-if(complete){
                v<-vapply(values,as.double,numeric(1))
                if(e$operation=='rmse')sl_6b_reduce(v,list(metric='rmse',contribution='squared_error',transform='sqrt'))
                else sl_c4_scalar_functional(v,'binary_mean')
            }else list(status='Withheld',value=NULL,reason=if(length(rr)!=B)'incomplete_declared_roster'else'incomplete_admitted_operands')
            list(contract=e,declared=B,recorded=as.integer(length(rr)),available=as.integer(n),
                denominator=if(complete)B else NULL,status=z$status,value=z$value,reason=z$reason,
                uncertainty_authorized=FALSE)
        });names(res)<-names(sc$evaluations);res
    });names(rows)<-names(p$rows)
    list(schema='SimLang-C5-extension-evaluation-v0.1',plan_id=a$plan_id,execution_id=a$execution_id,
        results=rows,scope='complete_destination_cohort_represented_plugin_only',
        ideal_law_exactness=FALSE,uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}

# E8A: explicit conditional operational loss contract for registered W2F.
# This is an internal evaluator-side profile, not new source syntax.
# Loss on success = 1 - coverage; on declared terminal refusal = penalty.
# Unknown method or missing valid-port membership is never a failure.
sl_c7_penalty_literal_local <- function(penalty_literal){
    need<-sl_w1b_need
    need(is.character(penalty_literal)&&length(penalty_literal)==1L&&!is.na(penalty_literal),
        'PENALTY_LITERAL','explicit decimal penalty required')
    o<-sl_a4_realize(sl_c_type('NonnegativeReal'),list(penalty_literal),'literal','penalty')
    need(identical(o$status,'Available')&&identical(o$payload$items[[1L]]$relation,'exact'),
        'PENALTY_LITERAL','exact finite nonnegative represented penalty required')
    o$payload$items[[1L]]$bits
}
sl_c7_penalty_contract_local <- function(p,penalty_literal){
    bits <- sl_c7_penalty_literal_local(penalty_literal)
    list(schema='SimLang-C7-penalty-contract-v0.1',source_sha256=p$source_sha256,
        producer=p$restricted,loss='one_minus_resolved_coverage_on_valid_port',
        failure_event='declared_terminal_scientific_port_refusal',
        penalty_literal=penalty_literal,penalty_bits=bits,
        population='complete_declared_eligible_scenario',
        authorization='explicit_evaluator_fixture_contract_not_source_declaration')
}
sl_c7_penalty_contribution_local <- function(state,penalty){
    sl_w1b_need(is.character(state)&&length(state)==1L&&!is.na(state)&&
        state %in% c('Pending','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable','Covered','Uncovered')&&
        is.double(penalty)&&length(penalty)==1L&&is.finite(penalty)&&penalty>=0,
        'PENALTY_OPERAND','known state and finite nonnegative penalty required')
    switch(state,Covered=0.0,Uncovered=1.0,TerminalScientificFailure=penalty,NA_real_)
}
sl_c7_penalty_reduce_local <- function(states,B,penalty){
    p<-sl_c4_population_states(states,B)
    v<-vapply(states,sl_c7_penalty_contribution_local,numeric(1),penalty=penalty,USE.NAMES=FALSE)
    n<-as.integer(sum(states!='Pending'))
    complete<-sl_c4_nonnegative_contributions(v,B,n,'PENALTY_REDUCTION','valid penalty contributions required')$complete
    z<-if(complete)sl_c4_scalar_functional(v,'nonnegative_mean')else list(status='Withheld',value=NULL,reason='incomplete_penalty_contributions')
    list(states=states,counts=p$counts,contributions=v,declared=B,recorded=n,
        denominator=if(all(!is.na(v)))B else NULL,
        status=z$status,value=z$value,reason=z$reason,
        representation='binary64_plugin_not_certified_exact')
}
sl_c7_registered_penalty_local <- function(source,profile,namespace,revision,slots,penalty_literal){
    p<-sl_w2f1_contracts(source,profile,namespace,revision)
    contract<-sl_c7_penalty_contract_local(p,penalty_literal)
    penalty<-sl_c3_represented_scalar(contract$penalty_bits,'PENALTY_LITERAL','finite penalty required')
    plan<-sl_w2f2_plan(source,profile,namespace,revision)
    z<-sl_w2f3_run(plan,source,profile,namespace,revision,slots)
    rows<-lapply(z$rows,function(r){
        q<-sl_c7_penalty_reduce_local(r$states,r$declared,penalty)
        q$scenario<-r$scenario;q$target<-r$target;q
    })
    list(schema='SimLang-C7-registered-penalty-v0.1',contract=contract,
        plan_id=plan$plan_id,base_snapshot_id=z$snapshot_id,slots=slots,rows=rows,
        scope='registered_W2F_explicit_evaluator_penalty_fixture',
        source_penalty_declaration=FALSE,scientific_admission=FALSE,
        uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_c7_registered_penalty_check_local <- function(candidate,source,profile,namespace,revision,slots,penalty_literal){
    z<-sl_c7_registered_penalty_local(source,profile,namespace,revision,slots,penalty_literal)
    sl_w1b_need(identical(candidate,z),'PENALTY_REPLAY','exact source, roster and penalty contract replay required')
    z
}

# E8B: operational runtime, separate from scientific method success.
# One explicit cost scope: warm-process standalone method replay, excluding
# generator, plan, validation outside the method, and other methods.
# Elapsed seconds are schedule/host dependent, not scientific replay identity.
sl_c7_runtime_contract_local <- function(p,method,unit,cost){
    need<-sl_w1b_need
    need(identical(unit,'seconds')&&identical(cost,'standalone_method_replay'),
        'RUNTIME_CONTRACT','explicit seconds and standalone method replay convention required')
    mk<-sl_key_token(method)
    w<-if(identical(mk,sl_key_token(p$regular)))'regular'else
        if(identical(mk,sl_key_token(p$restricted)))'restricted'else NULL
    need(!is.null(w),'RUNTIME_PRODUCER','exact registered method required')
    list(schema='SimLang-C7-runtime-contract-v0.1',source_sha256=p$source_sha256,
        producer=p[[w]],method_slot=w,unit=unit,cost=cost,clock='R_proc_time_elapsed',
        measurement_scope='warm_process_method_call_only',
        interruption_policy='withhold_incomplete_measurement',
        population='complete_declared_eligible_scenario',
        schedule_invariant=FALSE,source_runtime_declaration=FALSE)
}
# Pure measurement projection. A terminal scientific refusal can finish a
# call and incur a valid elapsed cost. An incomplete attempt is not zero.
sl_c7_runtime_duration_local <- function(start,end,attempt){
    need<-sl_w1b_need
    need(is.character(attempt)&&length(attempt)==1L&&!is.na(attempt)&&
        attempt %in% c('Completed','Interrupted','NotStarted','Diagnostic'),
        'RUNTIME_ATTEMPT','known operational attempt disposition required')
    if(attempt!='Completed'){
        need(is.null(start)&&is.null(end),'RUNTIME_CLOCK','incomplete attempt cannot supply completed elapsed endpoints')
        return(list(status='Withheld',value=NULL,reason=attempt))
    }
    valid<-function(x)is.double(x)&&length(x)==1L&&is.null(attributes(x))&&is.finite(x)&&x>=0
    need(valid(start)&&valid(end),'RUNTIME_CLOCK','finite nonnegative elapsed clock readings required')
    if(end<start)return(list(status='Withheld',value=NULL,reason='clock_reversal'))
    list(status='Available',value=end-start,reason=NULL)
}
sl_c7_runtime_reduce_local <- function(v,B,recorded){
    q<-sl_c4_nonnegative_contributions(v,B,recorded,'RUNTIME_REDUCTION','finite nonnegative elapsed contributions required')
    z<-if(q$complete)sl_c4_scalar_functional(v,'nonnegative_mean')else
        list(status='Withheld',value=NULL,reason='incomplete_runtime_measurements')
    list(declared=B,recorded=recorded,available=q$available,contributions=v,
        denominator=if(q$complete)B else NULL,status=z$status,value=z$value,reason=z$reason)
}
sl_c7_registered_runtime_local <- function(source,profile,namespace,revision,slots,method,unit,cost){
    need<-sl_w1b_need
    p<-sl_w2f1_contracts(source,profile,namespace,revision)
    contract<-sl_c7_runtime_contract_local(p,method,unit,cost);w<-contract$method_slot
    plan<-sl_w2f2_plan(source,profile,namespace,revision);h<-plan$identity
    receipts<-sl_w2f2_execute(plan,source,profile,namespace,revision,slots)
    measurements<-lapply(receipts,function(q){
        a<-sl_w2f3_operand_local(q,plan,p);s<-p$scenarios[[q$slot%/%h$replicates+1L]]
        r<-q$receipt
        attempt<-'NotStarted';start<-end<-NULL;method_replay_verified<-FALSE
        if(identical(r$status,'RecordedMethodOutcomes')){
            x<-vapply(r$sample$payload$items,function(t)sl_c3_represented_scalar(t$bits,
                'RUNTIME_SAMPLE','canonical sample required'),numeric(1),USE.NAMES=FALSE)
            # No caller clock, callbacks, or elapsed values enter this route.
            # An interrupted R call propagates and cannot emit a completed
            # record. Scientific method status is independently replayed.
            start<-unname(as.double(proc.time()[['elapsed']]))
            result<-sl_w2f2_method_local(p,s,h,r$unit,x,w,profile)
            end<-unname(as.double(proc.time()[['elapsed']]))
            need(identical(result,r[[w]]),'RUNTIME_METHOD_REPLAY','timed method output differs from reconstructed method')
            attempt<-'Completed';method_replay_verified<-TRUE
        }
        d<-sl_c7_runtime_duration_local(start,end,attempt)
        list(slot=q$slot,unit=a$unit,producer=contract$producer,receipt_sha256=q$receipt_sha256,
            scientific_method_status=a[[paste0(w,'_status')]],attempt=attempt,
            start=start,end=end,measurement=d,method_replay_verified=method_replay_verified)
    })
    rows<-lapply(seq_along(h$scenario_order),function(i){
        sid<-h$scenario_order[[i]];B<-h$replicates
        m<-Filter(function(x)identical(x$unit$scenario,sid),measurements)
        idx<-vapply(m,function(x)x$unit$replicate,integer(1),USE.NAMES=FALSE)
        need(!anyDuplicated(idx)&&all(idx>=1L&idx<=B),'RUNTIME_ROSTER','unique eligible scientific units required')
        v<-rep(NA_real_,B)
        for(j in seq_along(m))if(m[[j]]$measurement$status=='Available')v[idx[j]]<-m[[j]]$measurement$value
        z<-sl_c7_runtime_reduce_local(v,B,as.integer(length(m)));z$scenario<-sid;z
    });names(rows)<-h$scenario_order
    list(schema='SimLang-C7-registered-runtime-v0.1',contract=contract,plan_id=plan$plan_id,
        slots=slots,measurements=measurements,rows=rows,
        scope='bounded_registered_W2F_standalone_method_replay_measurement',
        timing_replayable=FALSE,scientific_admission=FALSE,uncertainty_authorized=FALSE,
        dispatch_authorized=FALSE)
}

# E9A: ordered difference of two scenario-specific functionals, not a
# paired comparison. Reuse the declared W2F failure rate and joint event
# contracts. No cross-scenario stochastic coupling is qualified here.
sl_c7_scenario_difference_local <- function(source,profile,namespace,revision,slots,left,right,metric,comparison='difference'){
    need<-sl_w1b_need
    need(identical(comparison,'difference'),'SCENARIO_COMPARISON',
        'only ordered marginal difference qualified; paired comparisons require a separate coupling contract')
    need(is.character(metric)&&length(metric)==1L&&!is.na(metric)&&
        metric %in% c('failure_rate','joint_success_coverage'),
        'SCENARIO_METRIC','registered common scalar probability functional required')
    p<-sl_w2f1_contracts(source,profile,namespace,revision)
    plan<-sl_w2f2_plan(source,profile,namespace,revision);h<-plan$identity
    valid<-function(x)is.character(x)&&length(x)==1L&&!is.na(x)&&x %in% h$scenario_order
    need(valid(left)&&valid(right)&&!identical(left,right),
        'SCENARIO_SELECTOR','two distinct exact registered scenario identities required')
    z<-sl_w2f3_run(plan,source,profile,namespace,revision,slots)
    idx<-if(metric=='failure_rate')4L else 3L
    getrow<-function(id){
        s<-p$scenarios[[match(id,h$scenario_order)]]
        r<-z$rows[[id]];e<-r$results[[idx]]
        need(identical(r$scenario,id)&&identical(e$contract,s$evaluations[[idx]])&&
            identical(e$contract$operation,metric)&&identical(e$contract$population,'eligible')&&
            identical(e$contract$ports,list(s$restricted$qualifiers$port))&&
            identical(e$contract$target,r$target),
            'SCENARIO_CONTRACT','exact scenario, common evaluation, target and producer required')
        if(e$status=='Available')need(identical(e$denominator,h$replicates)&&
            is.numeric(e$value)&&length(e$value)==1L&&is.finite(e$value)&&e$value>=0&&e$value<=1,
            'SCENARIO_POPULATION','complete eligible scenario probability required')
        list(scenario=id,target=r$target,design=s$design,contract=e$contract,
            declared=r$declared,recorded=r$recorded,counts=r$counts,
            status=e$status,denominator=e$denominator,value=e$value,reason=e$reason)
    }
    a<-getrow(left);b<-getrow(right)
    need(identical(a$contract$key,b$contract$key)&&
        identical(a$contract$ports,b$contract$ports)&&
        identical(a$contract$contribution,b$contract$contribution)&&
        identical(a$contract$denominator_policy,b$contract$denominator_policy),
        'SCENARIO_CONTRACT','compatible functional and population policies required')
    complete<-a$status=='Available'&&b$status=='Available'
    list(schema='SimLang-C7-scenario-difference-v0.1',source_sha256=p$source_sha256,
        plan_id=plan$plan_id,base_snapshot_id=z$snapshot_id,slots=slots,
        metric=metric,comparison=comparison,orientation='left_minus_right',
        left=a,right=b,status=if(complete)'Available'else'Withheld',
        value=if(complete)a$value-b$value else NULL,
        reason=if(complete)NULL else'incomplete_marginal_functionals',
        common_denominator=NULL,paired_contributions=NULL,covariance=NULL,mcse=NULL,
        coupling='not_declared_or_qualified',uncertainty_status='NotQualified',
        scope='registered_W2F_distinct_scenario_marginal_difference_only',
        uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_c7_scenario_difference_check_local <- function(candidate,source,profile,namespace,revision,slots,left,right,metric,comparison='difference'){
    z<-sl_c7_scenario_difference_local(source,profile,namespace,revision,slots,left,right,metric,comparison)
    sl_w1b_need(identical(candidate,z),'SCENARIO_REPLAY','exact ordered scenario, source, functional and roster replay required')
    z
}

# E9B: explicit shared Normal primitive fixture, separate from registered
# execution. The left source stream is replayed, never reassigned; right
# observations are a counterfactual fixture, not an admitted right sample.
sl_c7_coupled_binary_local <- function(a,b,B,recorded){
    need<-sl_w1b_need
    valid<-function(v)is.integer(v)&&is.null(attributes(v))&&length(v)==B&&all(is.na(v)|v %in% 0:1)
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
        is.integer(recorded)&&length(recorded)==1L&&!is.na(recorded)&&recorded>=0L&&recorded<=B&&
        valid(a)&&valid(b)&&sum(!is.na(a)|!is.na(b))<=recorded,
        'COUPLING_ROSTER','aligned binary pair fixture or explicit absence required')
    out<-list(status='Withheld',denominator=NULL,value=NULL,sample_covariance=NULL,
        conditional_variance_preview=NULL,mcse=NULL,uncertainty_authorized=FALSE)
    if(recorded!=B||anyNA(a)||anyNA(b))return(out)
    out$status<-'FixtureDifferenceAvailable';out$denominator<-B;out$value<-mean(a-b)
    if(B>=2L){
        out$sample_covariance<-unname(stats::cov(a,b))
        out$conditional_variance_preview<-unname(stats::var(a-b)/B)
    }
    out
}
sl_c7_shared_normal_fixture_local <- function(source,profile,namespace,revision,left,right,replicates,coupling){
    need<-sl_w1b_need
    need(identical(coupling,'shared_normal_primitives_left_anchor_fixture'),
        'COUPLING_CONTRACT','explicit left-anchor shared Normal primitive fixture required')
    p<-sl_w2f1_contracts(source,profile,namespace,revision)
    plan<-sl_w2f2_plan(source,profile,namespace,revision);h<-plan$identity
    valid<-function(x)is.character(x)&&length(x)==1L&&!is.na(x)&&x %in% h$scenario_order
    need(valid(left)&&valid(right)&&!identical(left,right),'COUPLING_SCENARIO','distinct registered scenarios required')
    i<-match(left,h$scenario_order);j<-match(right,h$scenario_order)
    a<-p$scenarios[[i]];b<-p$scenarios[[j]];la<-h$laws[[i]];lb<-h$laws[[j]]
    need(identical(a$count,b$count)&&identical(la$law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&
        identical(la$law$algorithm,lb$law$algorithm)&&identical(la$law$steps_per_sample,2L)&&
        identical(lb$law$steps_per_sample,2L),
        'COUPLING_LAW','compatible fixed-count Normal primitive consumption required')
    B<-h$replicates
    need(is.integer(replicates)&&is.null(attributes(replicates))&&length(replicates)>=1L&&
        length(replicates)<=24L&&!anyNA(replicates)&&!anyDuplicated(replicates)&&all(replicates>=1L&replicates<=B),
        'COUPLING_ROSTER','distinct declared replicate indices required')
    slots<-as.integer((i-1L)*B+replicates-1L)
    receipts<-sl_w2f2_execute(plan,source,profile,namespace,revision,slots)
    param<-function(l,k)sl_c4_items(l$law$law$outcome$payload$parameters[[k]])[[1L]]
    mu<-param(lb,'mean');variance<-param(lb,'variance')
    event<-function(m)if(m$status %in% c('Valid','TerminalScientificFailure'))as.integer(m$status=='TerminalScientificFailure')else NA_integer_
    rows<-lapply(seq_along(receipts),function(k){
        q<-receipts[[k]];r<-q$receipt
        u<-list(study=p$study,scenario=right,replicate=replicates[k])
        out<-list(replicate=replicates[k],left_unit=r$unit,right_unit=u,
            anchor_receipt_sha256=q$receipt_sha256,anchor_slot=q$slot,
            numerators=NULL,right_observation_bits=NULL,left_event=NA_integer_,right_event=NA_integer_)
        if(r$status!='RecordedMethodOutcomes')return(out)
        z<-sl_5b_draw_local(r$sample$start,r$sample$primitive_steps)
        need(identical(z$numerators,r$sample$numerators)&&identical(z$cursor,r$sample$cursor),
            'COUPLING_ANCHOR','exact left primitive replay required')
        out$numerators<-z$numerators
        x<-lapply(seq_len(b$count),function(t)sl_5c_normal(mu,variance,z$uniforms[[2L*t-1L]],z$uniforms[[2L*t]]))
        out$left_event<-event(r$restricted)
        if(any(vapply(x,function(t)!is.null(t$code),logical(1))))return(out)
        y<-vapply(x,function(t)t$value,numeric(1),USE.NAMES=FALSE)
        m<-sl_w2f2_method_local(p,b,h,u,y,'restricted',profile)
        out$right_observation_bits<-vapply(y,sl_a4_hex,character(1),USE.NAMES=FALSE)
        out$right_event<-event(m)
        out
    })
    av<-bv<-rep(NA_integer_,B)
    for(k in seq_along(rows)){av[replicates[k]]<-rows[[k]]$left_event;bv[replicates[k]]<-rows[[k]]$right_event}
    list(schema='SimLang-C7-shared-normal-fixture-v0.1',plan_id=plan$plan_id,
        source_sha256=p$source_sha256,coupling=coupling,left=left,right=right,
        left_target=a$truth$identity,right_target=b$truth$identity,producer=p$restricted,
        replicates=replicates,rows=rows,comparison=sl_c7_coupled_binary_local(av,bv,B,as.integer(length(rows))),
        right_registered_sample=FALSE,registered_stochastic_admission=FALSE,
        independent_outer_law_established=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_c7_shared_normal_fixture_check_local <- function(candidate,source,profile,namespace,revision,left,right,replicates,coupling){
    z<-sl_c7_shared_normal_fixture_local(source,profile,namespace,revision,left,right,replicates,coupling)
    sl_w1b_need(identical(candidate,z),'COUPLING_REPLAY','exact shared primitive fixture replay required')
    z
}
