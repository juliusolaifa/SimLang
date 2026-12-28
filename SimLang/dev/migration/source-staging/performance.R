# I6B: declared scenario-specific complete-cohort plug-in estimates only.
sl_6b_profile<-function()sl_profile('I6A/I5E/I5D/I5C/I5B/I5A/I4E/I4D/I4C/I4B/I4A/I3F/I3E/I3D/I3C/I3B/I3A/I2/I1/unicode')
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
  complete<-c$unregistered==0L&&c$registered==c$declared&&length(admitted)==c$declared&&c$declared>0L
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
