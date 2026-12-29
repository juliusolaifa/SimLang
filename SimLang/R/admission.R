# I6A: read-only admission view over a replay-verified I5E ledger.
# No caller-supplied reference, result, approval flag or evaluation denominator.
sl_6a_profile <- function()sl_installed_profile()
sl_6a_need <- sl_5a_need
sl_6a_contract <- function(h,p){
  ir<-sl_f_elaborate(charToRaw(enc2utf8(h$source)),p,h$namespace,h$revision)
  r<-ir$ir$rho;sl_reg_check(r)
  d<-sl_parse(charToRaw(enc2utf8(h$source)),p,'module')$tree$declarations[[1L]]
  block<-function(tag)d$body[[which(vapply(d$body,function(x)identical(x$tag,tag),logical(1)))]]
  target<-block('targets')$body[[1L]];factor<-target$expression$name
  draw<-block('generate')$body[[1L]];m<-block('inline_method');mb<-m$body;out<-tail(mb,1L)[[1L]]
  # Admit only the initial tested sample-mean method shape, not all possible
  # expressions that the static IR or mathematical interpreter accepts.
  mean_of_draw<-function(x){x<-sl_b_ungroup(x);if(!sl_f_call(x,'mean',1L))return(FALSE);a<-sl_b_ungroup(x$arguments[[1L]]$expression);identical(a$tag,'name')&&identical(a$name,draw$name)}
  supported<-if(length(mb)==2L){x<-sl_b_ungroup(out$expression);mean_of_draw(mb[[1L]]$expression)&&identical(x$tag,'name')&&identical(x$name,mb[[1L]]$name)}else FALSE
  lawmean<-sl_b_ungroup(draw$law$arguments[[1L]]$expression)
  supported<-supported&&identical(lawmean$tag,'name')&&identical(lawmean$name,factor)
  evals<-lapply(ir$ir$B$E,function(k){z<-sl_reg_get(r,k,'evaluation')$payload;sl_6a_need(z$metric %in% c('bias','rmse')&&identical(z$eligibility,'all_registered_outer_units_in_scenario')&&identical(z$missing_operands,'withhold_point_estimate'),'EVALUATION_CONTRACT','unsupported evaluation contract');list(key=k,contract=z)})
  sl_6a_need(length(evals)>0L&&all(vapply(ir$access$evaluations,function(a)identical(a$status,'authorized'),logical(1))),'EVALUATION_ACCESS','evaluation access not authorized')
  list(ir=ir,factor=factor,method=m$name,port=out$name,supported=supported,evaluations=evals)
}
# Source-derived exact reference only. Scientific truth remains outside method
# execution. Exact decimal equality to binary64 is required for this profile.
sl_6a_reference <- function(sc,q){
  r<-q$ir$ir$rho;sl_d_role_check(r,sc$truth);sl_d_role_check(r,sc$estimate)
  rel<-sl_d_relation(r,'error',sc$estimate,sc$truth,sc$reference)
  sl_6a_need(identical(rel,sc$relation)&&identical(sc$truth$role,'Truth')&&identical(sc$estimate$role,'Estimate'),'ROLE_ALIGNMENT','reference and estimate must bind exact same target')
  t<-sc$truth$carrier;v<-sc$design[[q$factor]]
  sl_6a_need(length(sc$truth$identity$context)==1L&&identical(sc$truth$identity$context[[q$factor]],sl_i3_canonical(list(kind='decimal',exact=v$exact))),'REFERENCE_IDENTITY','source factor differs from target context')
  z<-sl_c3_reference_literal(t,v$literal,sc$reference$evidence_id)
  o<-z$outcome;exact<-z$exact
  list(status=if(exact)'AdmittedExactReference'else'ReferenceUnavailable',descriptor=sc$reference,truth_role=sc$truth,source_factor=q$factor,exact_decimal=v$exact,outcome=if(exact)o else NULL,reason=if(exact)NULL else'exact_reference_representation_unavailable')
}
# Derived output is checked against the replayed port and realized carrier.
# Do not mislabel rounded numerical estimates as exact mathematical values.
sl_6a_estimate <- function(receipt,sc,q){
  z<-receipt$method$output;o<-z$outcome;port<-sc$estimate$qualifiers$port
  # The role constructor canonicalizes nested maps, including producer keys.
  # Reconstruct the expected canonical port from the exact registered method.
  expected_port<-sl_i3_canonical(sl_d_port(q$ir$ir$rho,q$ir$ir$B$M[[1L]],q$port))
  sl_c3_output_port_check(q$ir$ir$rho,sc$estimate,receipt$method$role,expected_port,
      'PORT_IDENTITY','estimate port differs from source declaration')
  sl_6a_need(identical(receipt$sample$status,'Available')&&identical(receipt$observation$status,'Available')&&identical(receipt$method$status,'ConditionalPreview')&&identical(z$status,'Available')&&identical(o$status,'Available')&&identical(o$type,sc$estimate$carrier)&&sl_d_numeric_scalar(o$type),'PORT_TYPE','expected replayed available scalar estimate')
  sl_6a_need(length(o$payload$items)==1L&&length(o$payload$shape)==0L&&identical(o$payload$kind,'scalar')&&identical(o$payload$order,'scalar')&&identical(o$payload$items[[1L]]$kind,'binary64'),'PORT_SHAPE','scalar binary64 payload required')
  sl_6a_need(sl_a4_native_domain(o$type$domain,sl_a4_unhex(o$payload$items[[1L]]$bits)),'PORT_DOMAIN','finite realized scalar required')
  last<-tail(receipt$method$steps,1L)[[1L]]
  sl_6a_need(identical(last$name,q$port)&&identical(last$status,'Available')&&identical(last$result,z),'PORT_EVIDENCE','output must match replayed declared port')
  list(role=sc$estimate,outcome=o,evidence=z,representation='replayed_binary64_not_exact_mathematical_estimate')
}
sl_6a_row <- function(u,q){
  ix<-which(vapply(q$ir$scenarios,function(sc)identical(sc$id,u$selector$scenario),logical(1),USE.NAMES=FALSE))
  sl_6a_need(length(ix)==1L,'SCENARIO','unique exact scenario required');sc<-q$ir$scenarios[[ix]]
  ref<-sl_6a_reference(sc,q);conflict<-length(u$conflicts)>0L;r<-u$accepted
  preview<-if(conflict)'Conflict'else sl_5e_disposition(r)
  status<-sl_c3_admission_disposition('registered_scalar_error',preview,q$supported,identical(ref$status,'AdmittedExactReference'))
  sl_6a_need(!is.null(status),'DISPOSITION','unexpected preview disposition')
  # Sampling unavailability is never attributed to the method; diagnostics
  # are not terminal scientific failures. No blanket failure-policy admission.
  estimate<-if(identical(status,'Admitted'))sl_6a_estimate(r,sc,q)else NULL
  list(key=u$key,selector=u$selector,slot=u$slot,task=u$task,eligibility='KnownEligible',preview_status=preview,status=status,estimate=estimate,reference=ref,reason=if(status=='Admitted')NULL else status)
}
# Reconstruct, do not trust cached projections. No attempt metadata is part of
# scientific identity; one row per exact registered unit, never per attempt.
sl_6a_admit <- function(ledger,profile=sl_6a_profile()){
  s<-sl_5e_check(ledger,profile);q<-sl_6a_contract(s$header,profile)
  rows<-lapply(s$units,sl_6a_row,q=q)
  keys<-vapply(rows,function(x)x$key,character(1),USE.NAMES=FALSE)
  sl_6a_need(!anyDuplicated(keys),'DUPLICATE_UNIT','registered unit keys must be unique')
  if(length(rows))rows<-rows[order(keys,method='radix')]
  labels<-c('Admitted','Pending','Disputed','MethodUnavailable','Diagnostic','Blocked','UnsupportedMethod','ReferenceUnavailable')
  count<-function(rs,k)as.integer(sum(vapply(rs,function(x)identical(x$status,k),logical(1),USE.NAMES=FALSE)))
  counts<-function(rs)setNames(lapply(labels,function(k)count(rs,k)),labels)
  cohort<-lapply(q$ir$scenarios,function(sc){rr<-Filter(function(x)identical(x$selector$scenario,sc$id),rows);n<-as.integer(length(rr));list(scenario=sc$id,declared=s$header$replicates,registered=n,unregistered=s$header$replicates-n,known_eligible_registered=n,known_ineligible_registered=0L,unknown_eligibility_registered=0L,counts=counts(rr))})
  declared<-as.double(length(cohort))*s$header$replicates
  list(schema='SimLang-I6A-admission-v0.1',header=s$header,allocation=s$registry,scope='registered_subset_scalar_normal_mean',evaluations=q$evaluations,declared=declared,registered=as.integer(length(rows)),unregistered=declared-length(rows),counts=counts(rows),cohort=cohort,rows=rows,full_cohort_registered=declared==length(rows),aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
# Historical view is a value, not a capability token. Recheck against current
# ledger before any use; conflict/extension changes the applicable snapshot.
sl_6a_check <- function(view,ledger,profile=sl_6a_profile()){
  z<-sl_6a_admit(ledger,profile);sl_6a_need(identical(view,z),'ADMISSION_INTEGRITY','view is stale or differs from current replay');z
}

# C3.6: common disposition policy, NOT an admission token or a replay boundary.
# Only existing source-reconstructed call sites may interpret the returned
# label as scoped admission after their operand/custody checks. No caller
# flag, discovery result, or status string by itself establishes admission.
sl_c3_admission_profiles <- function(){
  list(registered_scalar_error=list(use='error',custody='I5E_replayed_ledger',reference='exact_source',success='Admitted'),
       fixture_error=list(use='error',custody='W1D3_source_fixture',reference='exact_source',success='FixtureAdmitted'),
       fixture_membership=list(use='covers',custody='W1D3_source_fixture',reference='exact_source',success='FixtureAdmitted'),
       registered_fixture_error=list(use='error',custody='W1D4_reconstructed_sampler',reference='exact_source',success='RegisteredAdmitted'),
       registered_fixture_membership=list(use='covers',custody='W1D4_reconstructed_sampler',reference='exact_source',success='RegisteredAdmitted'),
       registered_decision=list(use='decision',custody='W2B3_reconstructed_sampler',reference='source_hypothesis',success='RegisteredAdmitted'))
}
sl_c3_admission_disposition <- function(profile,status,supported,reference_exact){
  profiles<-sl_c3_admission_profiles()
  sl_w1b_need(is.character(profile)&&length(profile)==1L&&!is.na(profile)&&profile %in% names(profiles),
      'ADMISSION_PROFILE','explicit existing scoped admission profile required')
  sl_w1b_need(is.character(status)&&length(status)==1L&&!is.na(status)&&
      is.logical(supported)&&length(supported)==1L&&!is.na(supported)&&
      is.logical(reference_exact)&&length(reference_exact)==1L&&!is.na(reference_exact),
      'ADMISSION_DISPOSITION','scalar local evidence dispositions required')
  p<-profiles[[profile]]
  if(profile=='registered_scalar_error'){
    z<-switch(status,Pending='Pending',Conflict='Disputed',Unavailable='MethodUnavailable',
        Diagnostic='Diagnostic',Blocked='Blocked',
        ConditionalPreview=if(!supported)'UnsupportedMethod'else if(!reference_exact)'ReferenceUnavailable'else p$success,NULL)
  }else if(profile %in% c('registered_fixture_error','registered_fixture_membership')){
    z<-switch(status,FixtureAdmitted=if(supported&&reference_exact)p$success else 'ReferenceUnavailable',
        Unavailable='Unavailable',Blocked='Blocked',Diagnostic='Diagnostic',ReferenceUnavailable='ReferenceUnavailable',NULL)
  }else{
    z<-switch(status,Available=if(!supported)'UnsupportedMethod'else if(!reference_exact)'ReferenceUnavailable'else p$success,
        Unavailable='Unavailable',Blocked='Blocked',Diagnostic='Diagnostic',NULL)
  }
  sl_w1b_need(!is.null(z),'ADMISSION_DISPOSITION','unknown disposition for scoped use')
  z
}
