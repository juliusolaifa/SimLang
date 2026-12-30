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

# Common exact source-reference reconstruction for the registered scalar
# estimate/closed interval profile. Caller supplies locally resolved p/ix.
sl_c5_source_reference_local <- function(p,ix){
    need<-sl_w1b_need;r<-p$static$ir$rho
    sc <- p$static$semantic$scenarios[[ix]]
    identity <- p$static$scenarios[[ix]]$target
    tc <- sl_d_instance_check(r,identity)
    factor <- names(tc$context_schema)
    need(length(factor)==1L,'FIXTURE_REFERENCE','single source factor required')
    v <- sc$design[[factor]]
    need(identical(identity$context[[factor]],sl_i3_canonical(list(kind='decimal',exact=v$exact))),'FIXTURE_REFERENCE','target context mismatch')
    truth <- sl_d_role(r,'Truth',identity,tc$carrier)
    ref <- sl_d_reference(r,identity,'Exact','source_factor','source_design')
    z <- sl_c3_reference_literal(tc$carrier,v$literal,'source_factor')
    o <- z$outcome; exact <- z$exact
    reference <- list(role=truth,descriptor=ref,source_factor=factor,exact_decimal=v$exact,status=if(exact)'FixtureExactReference'else'ReferenceUnavailable',outcome=o)
    reference
}

# C5.8 C04: local extension output evidence checks. Called only on fresh
# W5D1 execution or an origin cache restored with independent producer
# anchor inside the same call. Not an external receipt admission API.
sl_c5_extension_admit_local <- function(ctx,z,restored=FALSE){
    need<-sl_w1b_need;h<-ctx$plan$identity;p<-ctx$destination
    need(identical(z$identity$plan_id,ctx$plan$plan_id)&&
        identical(z$execution_id,sl_w5d1_hash(z$identity))&&
        identical(z$identity$origin_sha256,sl_w5d1_hash(z$origin))&&
        identical(z$identity$destination_sha256,sl_w5d1_hash(z$destination))&&
        identical(names(z$destination),as.character(z$identity$destination_slots))&&
        identical(z$identity$counts,sl_c5_extension_counts_local(z$origin,z$destination,restored)),
        'EXT_ADMISSION_CUSTODY','exact locally produced execution inventory required')
    reg<-p$procedures$static$ir$rho
    refs<-lapply(seq_along(p$rows),function(i)sl_c5_source_reference_local(p$procedures,i))
    names(refs)<-names(p$rows)
    rows<-lapply(seq_along(z$destination),function(i){
        a<-z$destination[[i]];slot<-z$identity$destination_slots[[i]]
        B<-h$destination_replicates;sid<-names(h$rows)[[slot%/%B+1L]];j<-as.integer(slot%%B+1L)
        t<-sl_w5b2_task_local(ctx$plan,sid,j);u<-list(study=p$identity$study,scenario=sid,replicate=j)
        need(identical(a$task,t)&&identical(a$unit,u),'EXT_ADMISSION_UNIT','exact destination unit and task required')
        inherited<-identical(t$identity$allocation_status,'OriginAllocationCandidate')
        rec<-t$identity$allocation_record;cached<-if(inherited)z$origin[[as.character(rec$slot)]]else NULL
        r<-list(slot=slot,unit=u,task_id=t$task_id,data_status=a$data_status,reference=refs[[sid]],ports=list())
        if(is.null(a$observation)){
            need(inherited&&is.null(cached)&&identical(a$status,'Blocked')&&identical(a$data_status,'OriginNotRetained'),
                'EXT_ADMISSION_OBSERVATION','missing origin evidence must block')
            return(r)
        }
        obs<-a$observation
        need(identical(obs$identity$record,rec)&&identical(obs$identity$config,h$config)&&
            identical(obs$identity$data_signature_sha256,p$rows[[sid]]$data_sha256)&&
            identical(obs$sample$cursor$record,rec)&&identical(obs$sample$cursor$used,rec$request$budget)&&
            identical(obs$identity$status,obs$sample$status)&&
            if(inherited)!is.null(cached)&&identical(obs,cached$observation)&&identical(a$data_status,'ReusedOrigin')
            else identical(obs$identity$unit,u)&&identical(obs$identity$owner_contract,p$contract_id)&&identical(a$data_status,'NewObservation'),
            'EXT_ADMISSION_OBSERVATION','aligned available source-owned observation required')
        if(obs$identity$status!='Available'){
            need(identical(a$status,'ObservationUnavailable')&&length(a$methods)==0L,'EXT_ADMISSION_OBSERVATION','unavailable observation blocks methods')
            return(r)
        }
        dm<-p$rows[[sid]]$methods
        need(identical(names(a$methods),names(dm)),'EXT_ADMISSION_METHOD','complete destination method inventory required')
        r$ports<-setNames(lapply(names(dm),function(m){
            b<-a$methods[[m]];spec<-dm[[m]]
            need(identical(b$roles,spec$roles)&&identical(names(b$projection),names(spec$roles)),
                'EXT_ADMISSION_ROLE','destination roles and ports required')
            if(identical(b$status,'ReusedMethod')){
                need(inherited&&!is.null(cached)&&is.null(b$local_candidate),'EXT_ADMISSION_REUSE','locally retained compatible origin required')
                om<-ctx$origin$rows[[obs$identity$unit$scenario]]$methods
                ix<-sl_c5_method_signature_match(om,spec)
                need(length(ix)==1L&&identical(b$origin_method,names(om)[[ix]])&&
                    identical(b$projection,cached$projections[[b$origin_method]])&&
                    identical(b$origin_candidate_sha256,if(restored)sl_w5d1_hash(cached$candidate)else sl_w1e4_hash(cached$candidate)),
                    'EXT_ADMISSION_REUSE','exact compatible origin projection and custody required')
                expected<-sl_w5c2_projection_local(ctx$origin,obs$identity$unit$scenario,b$origin_method,cached$candidate)
                need(identical(b$projection,expected),'EXT_ADMISSION_REUSE','retained producer projection mismatch')
            }else{
                need(identical(b$status,'NewMethod')&&!is.null(b$local_candidate)&&is.null(b$origin_method)&&
                    is.null(b$origin_candidate_sha256),'EXT_ADMISSION_METHOD','fresh destination method required')
                v<-list(unit=u,methods=setNames(list(b$local_candidate),m))
                need(identical(b$projection,sl_w5c2_projection_local(p,sid,m,v)),
                    'EXT_ADMISSION_METHOD','fresh destination projection mismatch')
            }
            setNames(lapply(names(spec$roles),function(n){
                role<-spec$roles[[n]];q<-b$projection[[n]];ref<-r$reference
                sl_d_role_check(reg,role)
                need(identical(role$identity,ref$role$identity)&&identical(q$role,role$role),
                    'EXT_ADMISSION_TARGET','exact destination target and role required')
                relation<-sl_d_relation(reg,if(role$role=='Estimate')'error'else'covers',role,ref$role,ref$descriptor)
                out<-list(unit=u,port=role$qualifiers$port,role=role,relation=relation,
                    source=b$status,status='Withheld',value=NULL,reason=q$status)
                if(q$status!='Available')return(out)
                if(ref$status!='FixtureExactReference'){out$reason<-'ReferenceUnavailable';return(out)}
                truth<-ref$outcome$payload$items[[1L]]$bits
                if(role$role=='Estimate'){
                    x<-sl_c3_represented_scalar(q$value$bits,'EXT_ADMISSION_BITS','finite represented estimate required')
                    v<-x-sl_c3_represented_scalar(truth,'EXT_ADMISSION_BITS','exact represented reference required')
                    if(!is.finite(v)){out$reason<-'NumericalUnavailable';return(out)}
                }else{
                    need(identical(role$role,'ConfidenceSet')&&identical(role$qualifiers$representation,'closed_interval'),
                        'EXT_ADMISSION_ROLE','registered closed interval required')
                    v<-sl_w1d3_membership(q$value$lower_bits,q$value$upper_bits,truth)
                }
                out$status<-'ScopedRepresentedAdmitted';out$value<-v;out['reason']<-list(NULL);out
            }),names(spec$roles))
        }),names(dm))
        r
    });names(rows)<-names(z$destination)
    list(schema='SimLang-C5-extension-admission-v0.1',plan_id=ctx$plan$plan_id,
        execution_id=z$execution_id,rows=rows,custody=if(restored)'trusted_local_independent_anchor'else'fresh_local_execution',
        scope='registered_represented_destination_ports_only',ideal_law_exactness=FALSE,
        general_scientific_admission=FALSE,dispatch_authorized=FALSE)
}
