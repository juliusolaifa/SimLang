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
  # Bias uses the host mean directly (its extended accumulator avoids a raw
  # binary64 sum on supported R); scaling for RMSE keeps squares bounded.
  value<-if(contract$metric=='bias')mean(e)else a*sqrt(mean((e/a)^2))
  if(!is.finite(value))return(list(status='NumericalUnavailable',value=NULL,reason='nonfinite_reduction'))
  list(status='Available',value=unname(value),reason=NULL)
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
