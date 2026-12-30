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

# Recover original byte spans only from the original source, not from the
# span-free scientific registry. Resolve the exact module method key, then
# check the full normalized declaration before executing any source slice.
sl_c7_method_source_local <- function(source,profile,namespace,revision,reg,definition){
    need<-sl_c12a_need
    definition<-sl_key_check(definition)
    need(identical(definition$kind,'method')&&identical(definition$revision,revision),
        'METHOD_SOURCE','exact module method revision required')
    registered<-sl_reg_get(reg,definition,'method')$payload
    ast<-sl_parse(source,profile,'module')
    ds<-Filter(function(d)identical(d$tag,'method_declaration')&&
        identical(sl_key('method',sl_i3_path(namespace,'module',d$name),revision),definition),
        ast$tree$declarations)
    need(length(ds)==1L&&identical(sl_i3_canonical(sl_ast_payload(ds[[1L]])),registered),
        'METHOD_SOURCE','unique source method with exact normalized registry payload required')
    ds[[1L]]
}

# Common E5/E6 source fixture session, with unchanged E5 input and unit gates.
sl_c7_method_fixture_session_local <- function(q,source,profile,namespace,revision,m,scenario,replicate,observations){
    need<-sl_c12a_need;reg<-q$registry;sk<-q$identity$study
    z<-q$information$ordinary$dependency$elaboration$ports
    st<-z$inputs$structural
    root<-Filter(function(r)identical(r$study,sk),st$declaration$roots)[[1L]]
    need(length(root$B$R)==1L,'INTERVAL_REPLICATION','single fixed replication contract required')
    rb<-sl_reg_get(reg,root$B$R[[1L]],'replication')$payload$body
    rn<-vapply(rb,function(a)if(is.null(a$name))''else a$name,character(1))
    need(length(rb)==2L&&setequal(rn,c('seed','replicates'))&&
        all(vapply(rb,function(a)a$tag=='binding'&&is.null(a$type),logical(1))),
        'INTERVAL_REPLICATION','fixed replication syntax required')
    count<-sl_f_integer(sl_f_literal(rb[[match('replicates',rn)]]$expression))
    replicate<-sl_5a_int(replicate,1L,count)
    unit<-list(study=sk,scenario=scenario,replicate=replicate)
    # Reconstruct only explicitly bound input slots. Validate exact scalar
    # premises, and require a complete named observation projection for this
    # selected method. The source-bound access check above precedes all reads.
    obs<-unique(as.character(unlist(lapply(m$inputs,function(b)
        if(b$actual$source$form=='observed')b$actual$source$name else NULL),use.names=FALSE)))
    need(is.list(observations)&&!anyDuplicated(names(observations))&&setequal(names(observations),obs),
        'INTERVAL_OBSERVATION','exact selected observation names required')
    env<-list();inputs<-list()
    for(n in names(m$inputs)){
        b<-m$inputs[[n]];t<-b$expected;a<-b$actual
        if(a$source$form=='observed'){
            v<-observations[[a$source$name]]
            need(identical(t$kind,'array')&&identical(t$domain,'Real')&&length(t$dimensions)==1L&&
                identical(t$dimensions[[1L]]$status,'satisfied')&&is.double(v)&&is.null(attributes(v))&&
                length(v)==t$dimensions[[1L]]$value&&length(v)<=4096L&&all(is.finite(v)),
                'INTERVAL_OBSERVATION','finite plain Real vector of exact declared extent required')
            o<-sl_a4_realize(t,as.list(v),'native',paste0('fixture:',n),as.integer(length(v)))
        }else{
            need(a$source$form %in% c('context','literal')&&identical(b$status,'satisfied')&&
                sl_d_numeric_scalar(t)&&!is.null(a$value),'INTERVAL_INPUT','resolved numeric scalar premise required')
            o<-sl_a4_realize(t,list(a$value$literal),'literal',paste0('fixture:',n))
            need(identical(o$status,'Available')&&identical(o$payload$items[[1L]]$relation,'exact'),
                'INTERVAL_INPUT','exact scalar representation required')
        }
        need(identical(o$status,'Available'),'INTERVAL_INPUT','available represented input required')
        env[[n]]<-sl_c_binding(t,authorized=TRUE);inputs[[n]]<-o
    }
    base<-sl_e4_start(env,inputs,profile)
    need(identical(base$schema,'SimLang-I4E-session-v0.1'),'INTERVAL_SESSION','valid fixture session required')
    session<-sl_w1c4_start(base,profile)
    text<-rawToChar(source);Encoding(text)<-'UTF-8'
    need(identical(digest::digest(source,algo='sha256',serialize=FALSE),q$identity$source_sha256),
        'METHOD_SOURCE','exact source bytes required')
    body<-sl_c7_method_source_local(source,profile,namespace,revision,reg,m$identity$definition)$body
    list(z=z,unit=unit,base=base,session=session,text=text,body=body)
}

# E5C: source-replayed reusable scalar confidence-set fixture. This
# is not a registered stochastic study, a calibration claim or a
# capability token. Caller observations are represented fixture inputs.
# No external output, truth value, evidence flag or membership accepted.
sl_c7_interval_fixture_local <- function(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,use='covers',max_rows=256L){
    need<-sl_c12a_need
    need(identical(use,'covers')||identical(use,'representation'),'INTERVAL_USE','explicit covers or representation use required')
    q<-sl_c7_estimator_contracts_local(source,profile,namespace,revision,study,metadata,
        max_rows=max_rows,confidence_metadata=confidence_metadata)
    reg<-q$registry;sk<-q$identity$study
    scenario<-sl_i3_id(scenario);output<-sl_i3_id(output);mk<-sl_key_token(method)
    need(scenario %in% names(q$scenarios)&&mk %in% names(q$scenarios[[scenario]]),
        'INTERVAL_SELECTOR','exact registered scenario and method required')
    m<-q$scenarios[[scenario]][[mk]]
    need(identical(sl_key_check(method),sl_key_check(m$identity$invocation))&&output %in% names(m$outputs),
        'INTERVAL_SELECTOR','exact registered producer and output required')
    port<-m$outputs[[output]];role<-port$role
    need(!is.null(role)&&identical(role$role,'ConfidenceSet')&&identical(role$qualifiers$representation,'closed_interval'),
        'INTERVAL_PORT','closed interval scientific port required')
    sl_d_role_check(reg,role)
    need(identical(m$information_status,'ConditionalInterfaceAuthorized'),
        'INTERVAL_ACCESS','method interface has unresolved or denied access')
    ctx<-sl_c7_method_fixture_session_local(q,source,profile,namespace,revision,m,scenario,replicate,observations)
    z<-ctx$z;unit<-ctx$unit;base<-ctx$base;session<-ctx$session;text<-ctx$text;body<-ctx$body
    result<-NULL;blocked<-NULL;selected<-FALSE
    for(stmt in body){
        if(stmt$tag %in% c('input_slot','target_slot'))next
        if(stmt$tag=='binding'){
            if(!is.null(blocked))next
            b<-sl_w1c4_bind(session,stmt$name,sl_5d_text(text,stmt$expression),profile)
            if(identical(b$status,'Committed'))session<-b$session else blocked<-b
        }else if(stmt$tag=='output'&&identical(stmt$name,output)){
            need(identical(sl_i3_canonical(sl_ast_payload(stmt)),port$syntax),
                'INTERVAL_PORT','exact normalized source output syntax required')
            if(is.null(blocked))result<-sl_w1c4_evaluate(session,sl_5d_text(text,stmt$expression),profile,id=paste0('output:',output))
            selected<-TRUE;break
        }
    }
    need(selected,'INTERVAL_PORT','source confidence output not found')
    status<-if(is.null(result))'Blocked'else result$status
    receipt<-list(unit=unit,role=role,port=role$qualifiers$port,status=status,result=result,blocked_by=blocked)
    sl_c3_output_port_view(reg,role,receipt,unit)
    represented<-NULL
    if(status=='Available'){
        o<-result$outcome
        need(identical(o$type,role$carrier)&&identical(o$schema,'SimLang-W1C4-interval-preview-v0.1')&&
            identical(o$payload$kind,'closed_interval'),'INTERVAL_CARRIER','matching represented interval required')
        lo<-sl_c3_represented_scalar(o$payload$lower_bits,'INTERVAL_BITS','finite canonical lower bound required')
        hi<-sl_c3_represented_scalar(o$payload$upper_bits,'INTERVAL_BITS','finite canonical upper bound required')
        need(lo<=hi,'INTERVAL_ORDER','represented interval must be ordered')
        represented<-list(lower_bits=o$payload$lower_bits,upper_bits=o$payload$upper_bits,
            endpoint_exactness=o$payload$endpoint_exactness,order_scope=o$payload$order_scope)
    }
    # Use-specific evidence: representation validity never requires truth,
    # but membership requires exact source reference and exact identity.
    reference<-NULL;relation<-NULL;membership<-NULL
    disposition<-if(status=='Available')'RepresentedInterval'else status
    if(use=='covers'){
        tc<-sl_d_instance_check(reg,role$identity);ctx<-names(tc$context_schema)
        if(length(ctx)==1L){
            v<-z$inputs$design$assignments[[scenario]][[ctx]]
            need(identical(role$identity$context[[ctx]],sl_i3_canonical(list(kind='decimal',exact=v$exact))),
                'INTERVAL_REFERENCE','source factor differs from target context')
        }else{
            need(length(ctx)==0L,'INTERVAL_REFERENCE','literal or direct scalar factor reference required')
            v<-sl_f_literal(tc$definition)
        }
        tr<-sl_d_role(reg,'Truth',role$identity,tc$carrier)
        ref<-sl_d_reference(reg,role$identity,'Exact','source_target','source_target_contract')
        sl_c3_reference_check(reg,ref,role$identity)
        relation<-sl_d_relation(reg,'covers',role,tr,ref)
        r<-sl_c3_reference_literal(tc$carrier,v$literal,ref$evidence_id)
        reference<-list(role=tr,descriptor=ref,exact_decimal=v$exact,outcome=r$outcome,
            status=if(r$exact)'FixtureExactReference'else'ReferenceUnavailable')
        disposition<-sl_c3_admission_disposition('fixture_membership',status,TRUE,r$exact)
        if(disposition=='FixtureAdmitted')membership<-sl_w1d3_membership(represented$lower_bits,
            represented$upper_bits,r$outcome$payload$items[[1L]]$bits)
    }
    list(schema='SimLang-C7-reusable-interval-fixture-v0.1',contract_id=q$contract_id,
        procedure_id=m$procedure_id,unit=unit,source_sha256=q$identity$source_sha256,port=role$qualifiers$port,
        use=use,input_evidence=base,session=session,receipt=receipt,representation=represented,
        reference=reference,relation=relation,membership=membership,status=disposition,
        scope='caller_supplied_represented_fixture_only',calibration_established=FALSE,
        registered_stochastic_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_c7_interval_fixture_check_local <- function(candidate,source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,use='covers',max_rows=256L){
    z<-sl_c7_interval_fixture_local(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,use,max_rows)
    sl_c12a_need(identical(candidate,z),'INTERVAL_REPLAY','exact source, fixture, producer and use replay required')
    z
}

# E6A: explicit scalar Estimate/StandardError paired fixture contract.
# Reuse the canonical role relation and I4D represented-value preview.
# Caller supplies two typed outcomes and units; these are not evidence of
# source computation or generator custody. No promotion by a flag.
sl_c7_se_pair_fixture_local <- function(reg,estimate_role,se_role,estimate_unit,se_unit,
        estimate,se,use='se_association'){
    sl_c7_se_pair_core_local(reg,estimate_role,se_role,estimate_unit,se_unit,estimate,se,use)
}
# Internal shared association kernel. Only the source-bound route supplies
# a definition after independently resolving the invocation and source body.
sl_c7_se_pair_core_local <- function(reg,estimate_role,se_role,estimate_unit,se_unit,
        estimate,se,use='se_association',definition=NULL){
    need<-sl_c12a_need
    need(identical(use,'se_association'),'SE_USE','explicit standard-error association use required')
    sl_reg_check(reg)
    rel<-sl_d_relation(reg,'se_association',estimate_role,se_role)
    need(is.null(rel$reference)&&sl_d_numeric_scalar(estimate_role$carrier)&&
        identical(se_role$carrier,sl_c_type('NonnegativeReal')),
        'SE_CARRIER','scalar estimator and nonnegative Real standard error required')
    ep<-estimate_role$qualifiers$port;sp<-se_role$qualifiers$port
    need(!identical(ep,sp)&&identical(ep$producer,sp$producer)&&
        identical(ep$producer$kind,'method'),'SE_PORT','distinct ports of same registered method required')
    # Initial declaration-level scope: one explicit method definition with
    # both named scientific outputs on the same formal target. Invocation
    # binding and source numerical replay are separate gates.
    d<-sl_reg_get(reg,if(is.null(definition))ep$producer else definition,'method')$payload
    need(identical(d$tag,'method_declaration'),'SE_DECLARATION','explicit reusable method declaration required')
    declared<-function(port,role){
        h<-Filter(function(x)identical(x$tag,'output')&&identical(x$name,port$output),d$body)
        need(length(h)==1L&&sl_f_call(h[[1L]]$type,role,1L),
            'SE_DECLARATION','exact declared scientific output required')
        x<-sl_b_ungroup(h[[1L]]$type$arguments[[1L]]$expression)
        need(identical(x$tag,'name'),'SE_DECLARATION','formal target identity required')
        x$name
    }
    et<-declared(ep,'Estimate');st<-declared(sp,'StandardError')
    need(identical(et,st)&&sum(vapply(d$body,function(x)
        identical(x$tag,'target_slot')&&identical(x$name,et),logical(1)))==1L,
        'SE_DECLARATION','same declared formal target required')
    scope<-estimate_role$identity$scope
    need(is.null(scope$unit),'SE_UNIT','initial scenario-scoped estimand required')
    unit<-function(u){
        sl_i3_fields(u,c('study','scenario','replicate'))
        need(identical(sl_key_token(u$study),sl_key_token(scope$study))&&identical(u$scenario,scope$scenario),
            'SE_UNIT','unit must match exact target study and scenario')
        list(study=scope$study,scenario=scope$scenario,replicate=sl_5a_int(u$replicate,1L,2147483647L))
    }
    eu<-unit(estimate_unit);su<-unit(se_unit)
    need(identical(eu,su),'SE_UNIT','same scientific unit required')
    checked<-function(o,role){
        need(is.list(o)&&identical(o$type,role),'SE_OUTCOME_ROLE','exact typed output role required')
        if(identical(o$status,'Available')){
            z<-sl_a4_check_available(o,role,reg)
            need(identical(z$status,'Available'),'SE_OUTCOME_INTEGRITY','represented value must replay')
            need(length(z$payload$items)==1L&&identical(z$payload$items[[1L]]$kind,'binary64'),
                'SE_OUTCOME_CARRIER','single represented scalar required')
            return(z)
        }
        need(identical(o$status,'Unavailable')&&length(o$reasons)==1L&&
            identical(o,sl_a4_absent(role,o$provenance$id,o$reasons[[1L]]$code,reg)),
            'SE_OUTCOME_INTEGRITY','only replayable explicit absence supported')
        o
    }
    a<-checked(estimate,estimate_role);b<-checked(se,se_role)
    preview<-NULL;status<-'OperandUnavailable'
    if(a$status=='Available'&&b$status=='Available'){
        # I4D requires exact-on-represented-inputs. Keep nonexact conversion
        # distinct from unavailable output; do not grant association by flag.
        if(!all(vapply(list(a,b),function(x)x$payload$items[[1L]]$relation %in% c('exact','native_only'),logical(1))))
            status<-'UnresolvedRepresentation'
        else{
            preview<-sl_d4_scientific(reg,'se_association',a,b,id='paired_fixture')
            need(identical(preview$status,'ConditionalPreview')&&identical(preview$relation,rel)&&
                identical(preview$result$value,TRUE),'SE_PREVIEW','exact role relation preview required')
            status<-'FixtureAssociated'
        }
    }
    list(schema='SimLang-C7-se-pair-fixture-v0.1',use=use,unit=eu,
        relation=rel,estimate_port=ep,se_port=sp,formal_target=et,
        definition_sha256=sl_w1e4_hash(d),estimate=a,standard_error=b,
        status=status,preview=preview,scope='caller_supplied_typed_fixture_only',
        source_binding_verified=FALSE,calibration_established=FALSE,scientific_admission=FALSE,
        aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_c7_se_pair_fixture_check_local <- function(candidate,reg,estimate_role,se_role,estimate_unit,se_unit,
        estimate,se,use='se_association'){
    q<-sl_c7_se_pair_fixture_local(reg,estimate_role,se_role,estimate_unit,se_unit,estimate,se,use)
    sl_c12a_need(identical(candidate,q),'SE_REPLAY','exact paired fixture reconstruction required')
    q
}

# E6B: reconstruct one exact invocation, evaluate both outputs in one
# source-ordered session, and preserve the actual mathematical receipts.
# No caller-provided outputs or source-binding flags are accepted.
sl_c7_se_source_local <- function(source,profile,namespace,revision,study,metadata,
        scenario,replicate,method,estimate_output,se_output,observations,
        use='se_association',max_rows=256L,confidence_metadata=NULL){
    need<-sl_c12a_need
    need(identical(use,'se_association'),'SE_USE','explicit standard-error association use required')
    q<-sl_c7_estimator_contracts_local(source,profile,namespace,revision,study,metadata,
        max_rows=max_rows,confidence_metadata=confidence_metadata)
    reg<-q$registry;scenario<-sl_i3_id(scenario);mk<-sl_key_token(method)
    estimate_output<-sl_i3_id(estimate_output);se_output<-sl_i3_id(se_output)
    need(scenario %in% names(q$scenarios)&&mk %in% names(q$scenarios[[scenario]]),
        'SE_SELECTOR','exact scenario and invocation required')
    m<-q$scenarios[[scenario]][[mk]]
    need(identical(sl_key_token(m$identity$invocation),mk)&&
        estimate_output!=se_output&&all(c(estimate_output,se_output) %in% names(m$outputs)),
        'SE_SELECTOR','distinct exact invocation output names required')
    ports<-m$outputs[c(estimate_output,se_output)]
    a<-ports[[1L]]$role;b<-ports[[2L]]$role
    rel<-sl_d_relation(reg,'se_association',a,b)
    need(identical(m$information_status,'ConditionalInterfaceAuthorized'),
        'SE_ACCESS','method interface has unresolved or denied access')
    ctx<-sl_c7_method_fixture_session_local(q,source,profile,namespace,revision,m,scenario,replicate,observations)
    session<-ctx$session;unit<-ctx$unit;receipts<-list();blocked<-NULL
    for(stmt in ctx$body){
        if(stmt$tag %in% c('input_slot','target_slot'))next
        if(stmt$tag=='binding'){
            if(!is.null(blocked))next
            r<-sl_w1c4_bind(session,stmt$name,sl_5d_text(ctx$text,stmt$expression),profile)
            if(identical(r$status,'Committed'))session<-r$session else blocked<-r
        }else if(stmt$tag=='output'&&stmt$name %in% names(ports)){
            port<-ports[[stmt$name]];role<-port$role
            need(identical(sl_i3_canonical(sl_ast_payload(stmt)),port$syntax),
                'SE_PORT','exact normalized source output required')
            r<-if(is.null(blocked))sl_w1c4_evaluate(session,sl_5d_text(ctx$text,stmt$expression),profile,
                id=paste0('output:',stmt$name))else NULL
            status<-if(is.null(r))'Blocked'else r$status
            v<-list(unit=unit,role=role,port=role$qualifiers$port,status=status,result=r,blocked_by=blocked)
            sl_c3_output_port_view(reg,role,v,unit)
            receipts[[stmt$name]]<-v
        }
        if(length(receipts)==2L)break
    }
    need(setequal(names(receipts),names(ports)),'SE_PORT','both declared outputs must replay')
    receipts<-receipts[names(ports)]
    typed<-list();pair<-NULL;status<-'OperandUnavailable'
    if(all(vapply(receipts,function(r)identical(r$status,'Available'),logical(1)))){
        for(n in names(ports)){
            r<-receipts[[n]]$result;role<-ports[[n]]$role
            need(identical(r$outcome$type,ports[[n]]$carrier)&&
                length(r$outcome$payload$items)==1L&&
                identical(r$outcome$payload$items[[1L]]$kind,'binary64'),
                'SE_CARRIER','exact source expression carrier required')
            if(!identical(r$element_exactness,list(TRUE))||
                !r$outcome$payload$items[[1L]]$relation %in% c('exact','native_only'))next
            x<-sl_c3_represented_scalar(r$outcome$payload$items[[1L]]$bits,'SE_BITS','finite scalar required')
            o<-sl_a4_realize(role,list(x),'native',paste0('source:',n),registry=reg)
            need(identical(o$status,'Available'),'SE_CARRIER','represented value must inhabit scientific carrier')
            typed[[n]]<-o
        }
        status<-'UnresolvedRepresentation'
        if(length(typed)==2L){
            pair<-sl_c7_se_pair_core_local(reg,a,b,unit,unit,typed[[estimate_output]],typed[[se_output]],use,
                definition=m$identity$definition)
            need(identical(pair$relation,rel)&&identical(pair$status,'FixtureAssociated'),
                'SE_ASSOCIATION','exact source replay pair required')
            status<-'SourceFixtureAssociated'
        }
    }
    list(schema='SimLang-C7-se-source-fixture-v0.1',contract_id=q$contract_id,
        procedure_id=m$procedure_id,definition=m$identity$definition,unit=unit,
        source_sha256=q$identity$source_sha256,relation=rel,input_evidence=ctx$base,
        session=session,receipts=receipts,typed=typed,pair=pair,status=status,use=use,
        scope='caller_supplied_represented_fixture_only',source_binding_verified=TRUE,
        calibration_established=FALSE,scientific_admission=FALSE,
        registered_stochastic_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_c7_se_source_check_local <- function(candidate,source,profile,namespace,revision,study,metadata,
        scenario,replicate,method,estimate_output,se_output,observations,
        use='se_association',max_rows=256L,confidence_metadata=NULL){
    z<-sl_c7_se_source_local(source,profile,namespace,revision,study,metadata,scenario,replicate,
        method,estimate_output,se_output,observations,use,max_rows,confidence_metadata)
    sl_c12a_need(identical(candidate,z),'SE_SOURCE_REPLAY','exact source, invocation, unit and operands required')
    z
}

# E7A: replay-bound per-use evidence disposition, initially for the
# existing source-replayed interval fixture. A numerical diagnostic is
# not a scientific method failure. No caller supplied failure assertion,
# denominator, penalty, eligibility override or admission flag.
sl_c7_failure_fixture_local <- function(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,use='covers',max_rows=256L){
    need<-sl_c12a_need
    need(is.character(use)&&length(use)==1L&&!is.na(use)&&use %in% c('covers','representation','failure_evidence'),
        'FAILURE_USE','explicit supported scientific use required')
    # Reconstruct the actual output and reference on every call; failure
    # evidence does not require truth, and cannot be substituted for coverage.
    route<-if(use=='covers')'covers'else'representation'
    r<-sl_c7_interval_fixture_local(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,route,max_rows)
    p<-r$receipt
    status<-p$status
    need(status %in% c('Available','Unavailable','Blocked','Diagnostic'),
        'FAILURE_STATUS','known replayed numerical disposition required')
    reason<-switch(status,Available=NULL,Unavailable=p$result$outcome$reasons,
        Diagnostic=if(is.null(p$result$outcome))p$result else p$result$outcome,
        Blocked=p$blocked_by)
    # No source-defined terminal scientific failure predicate is present
    # in this profile. Withhold failure classification even for diagnostics.
    # Independent status evidence can be admitted as a fixture observation
    # without asserting an operational failure event or a scientific loss.
    disposition<-if(use=='failure_evidence')'FixtureDispositionRecorded'else r$status
    list(schema='SimLang-C7-failure-fixture-v0.1',contract_id=r$contract_id,
        procedure_id=r$procedure_id,source_sha256=r$source_sha256,unit=r$unit,port=r$port,use=use,
        applicability=list(unit='DeclaredFixtureUnit',procedure='Unresolved',scientific_failure='Unresolved'),
        numerical_status=status,numerical_evidence=reason,receipt=r,
        status=disposition,failure_event=NULL,failure_classification='WithheldNoTerminalFailureContract',
        membership=if(use=='covers')r$membership else NULL,
        denominator=NULL,penalty=NULL,scope='source_replayed_fixture_disposition_only',
        disposition_evidence_recorded=TRUE,scientific_failure_admitted=FALSE,
        registered_stochastic_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_c7_failure_fixture_check_local <- function(candidate,source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,use='covers',max_rows=256L){
    z<-sl_c7_failure_fixture_local(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,use,max_rows)
    sl_c12a_need(identical(candidate,z),'FAILURE_REPLAY','exact source, port, unit, use and disposition required')
    z
}

# E7B: bounded-reference coverage inference on represented endpoints.
# The enclosure is a caller-supplied premise, not verified truth custody.
# No unverified reference may enter the existing exact-reference admission.
sl_c7_bounded_membership_local <- function(lower_bits,upper_bits,reference_lower_bits,reference_upper_bits){
    decode<-function(h)sl_c3_represented_scalar(h,'REFERENCE_BITS','finite canonical binary64 endpoint required')
    a<-decode(lower_bits);b<-decode(upper_bits)
    l<-decode(reference_lower_bits);u<-decode(reference_upper_bits)
    sl_c12a_need(a<=b&&l<=u,'REFERENCE_ORDER','ordered closed intervals required')
    if(a<=l&&u<=b)return(list(lower=1L,upper=1L,disposition='CertainCoveredConditional'))
    if(u<a||b<l)return(list(lower=0L,upper=0L,disposition='CertainNotCoveredConditional'))
    list(lower=0L,upper=1L,disposition='IndeterminateConditional')
}
sl_c7_uncertain_reference_local <- function(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,reference,enclosure=NULL,use='covers',max_rows=256L){
    need<-sl_c12a_need
    need(identical(use,'covers'),'REFERENCE_USE','initial bounded closed-interval coverage use required')
    q<-sl_c7_estimator_contracts_local(source,profile,namespace,revision,study,metadata,
        max_rows=max_rows,confidence_metadata=confidence_metadata)
    mk<-sl_key_token(method);scenario<-sl_i3_id(scenario);output<-sl_i3_id(output)
    need(scenario %in% names(q$scenarios)&&mk %in% names(q$scenarios[[scenario]]),
        'REFERENCE_SELECTOR','exact scenario and invocation required')
    m<-q$scenarios[[scenario]][[mk]]
    need(output %in% names(m$outputs),'REFERENCE_SELECTOR','exact output required')
    role<-m$outputs[[output]]$role;reg<-q$registry
    sl_d_role_check(reg,role)
    need(identical(role$role,'ConfidenceSet')&&identical(role$qualifiers$representation,'closed_interval'),
        'REFERENCE_USE','closed interval role required')
    ref<-sl_c3_reference_check(reg,reference,role$identity)
    need(ref$form %in% c('Bounded','Approximate','Estimated','Unknown'),
        'REFERENCE_FORM','uncertain reference form required; exact source route is separate')
    if(ref$form=='Bounded'){
        sl_i3_fields(enclosure,c('evidence_id','lower_bits','upper_bits'))
        need(identical(enclosure$evidence_id,ref$evidence_id),'REFERENCE_EVIDENCE','exact enclosure evidence identity required')
        lo<-sl_c3_represented_scalar(enclosure$lower_bits,'REFERENCE_BITS','finite lower endpoint required')
        hi<-sl_c3_represented_scalar(enclosure$upper_bits,'REFERENCE_BITS','finite upper endpoint required')
        need(lo<=hi,'REFERENCE_ORDER','ordered reference enclosure required')
        # This profile is restricted to the existing scalar Real target.
        need(identical(sl_d_instance_check(reg,role$identity)$carrier,sl_c_type('Real')),
            'REFERENCE_CARRIER','scalar Real target required')
    }else need(is.null(enclosure),'REFERENCE_EVIDENCE','no bounded enclosure substitution for other forms')
    r<-sl_c7_interval_fixture_local(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,'representation',max_rows)
    need(identical(r$receipt$role,role)&&identical(r$procedure_id,m$procedure_id),
        'REFERENCE_ALIGNMENT','exact source output and target required')
    bounds<-NULL;status<-'ReferenceUnavailable'
    if(ref$form=='Bounded'){
        status<-'OperandUnavailable'
        if(r$receipt$status=='Available'){
            bounds<-sl_c7_bounded_membership_local(r$representation$lower_bits,r$representation$upper_bits,
                enclosure$lower_bits,enclosure$upper_bits)
            status<-bounds$disposition
        }
    }
    list(schema='SimLang-C7-uncertain-reference-fixture-v0.1',contract_id=r$contract_id,
        procedure_id=r$procedure_id,unit=r$unit,port=r$port,source_sha256=r$source_sha256,
        use=use,reference=ref,enclosure=enclosure,receipt=r,conditional_membership_bounds=bounds,
        status=status,reference_custody='caller_supplied_unverified_premise',
        scope='conditional_on_enclosure_and_represented_interval_only',
        reference_admitted=FALSE,scientific_admission=FALSE,membership=NULL,
        calibration_established=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_c7_uncertain_reference_check_local <- function(candidate,source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,reference,enclosure=NULL,use='covers',max_rows=256L){
    z<-sl_c7_uncertain_reference_local(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,reference,enclosure,use,max_rows)
    sl_c12a_need(identical(candidate,z),'REFERENCE_REPLAY','exact source, unit, use and reference premise replay required')
    z
}

# E7C: validated source-target enclosure for the existing scalar fixture.
# Compare the exact decimal target against exact binary64 endpoint decimals.
# The positive-magnitude comparator used by binary64 rounding must not be
# applied directly to negative numbers.
sl_c7_signed_decimal_cmp_local <- function(a,b){
    if(a$sign!=b$sign)return(sign(a$sign-b$sign))
    if(a$sign==0L)return(0)
    s<-a$sign;a$sign<-1L;b$sign<-1L
    s*sl_a4_decimal_cmp(a,b)
}
sl_c7_source_enclosure_local <- function(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,lower_bits,upper_bits,max_rows=256L){
    need<-sl_c12a_need
    # The existing exact-source route reconstructs the decimal target even
    # when its binary64 representation is not exact. No external truth or
    # evidence flag is accepted at this boundary.
    r<-sl_c7_interval_fixture_local(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,'covers',max_rows)
    ref<-r$reference
    need(identical(ref$role$identity,r$receipt$role$identity)&&
        identical(ref$role$carrier,sl_c_type('Real'))&&
        identical(ref$descriptor$form,'Exact'),
        'REFERENCE_ALIGNMENT','exact source scalar Real target required')
    l<-sl_c3_represented_scalar(lower_bits,'REFERENCE_BITS','finite lower endpoint required')
    u<-sl_c3_represented_scalar(upper_bits,'REFERENCE_BITS','finite upper endpoint required')
    need(l<=u,'REFERENCE_ORDER','ordered reference enclosure required')
    dl<-sl_a4_dyadic_decimal(l);du<-sl_a4_dyadic_decimal(u);t<-ref$exact_decimal
    need(sl_c7_signed_decimal_cmp_local(dl,t)<=0&&sl_c7_signed_decimal_cmp_local(t,du)<=0,
        'REFERENCE_ENCLOSURE','enclosure must contain exact source target')
    bounds<-NULL;membership<-NULL;status<-'OperandUnavailable'
    if(r$receipt$status=='Available'){
        bounds<-sl_c7_bounded_membership_local(r$representation$lower_bits,r$representation$upper_bits,
            lower_bits,upper_bits)
        status<-'ValidatedFixtureBounds'
        if(bounds$lower==bounds$upper){
            membership<-bounds$lower;status<-'ValidatedFixtureMembership'
        }
        # When the original exact-reference route is available, it must
        # agree with the bound; it never silently replaces a nonsingleton.
        if(!is.null(r$membership))need(bounds$lower<=r$membership&&r$membership<=bounds$upper,
            'REFERENCE_CONSISTENCY','source exact membership outside validated bounds')
    }
    list(schema='SimLang-C7-source-enclosure-fixture-v0.1',contract_id=r$contract_id,
        procedure_id=r$procedure_id,unit=r$unit,port=r$port,source_sha256=r$source_sha256,
        use='covers',receipt=r,reference=ref,enclosure=list(lower_bits=lower_bits,upper_bits=upper_bits),
        reference_custody='exact_source_decimal_containment_replayed',
        enclosure_validated=TRUE,membership_bounds=bounds,membership=membership,status=status,
        scope='source_target_and_represented_interval_fixture_only',
        registered_stochastic_admission=FALSE,scientific_admission=FALSE,
        scientific_failure_admitted=FALSE,calibration_established=FALSE,
        aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_c7_source_enclosure_check_local <- function(candidate,source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,lower_bits,upper_bits,max_rows=256L){
    z<-sl_c7_source_enclosure_local(source,profile,namespace,revision,study,metadata,confidence_metadata,
        scenario,replicate,method,output,observations,lower_bits,upper_bits,max_rows)
    sl_c12a_need(identical(candidate,z),'REFERENCE_REPLAY','exact source, unit, enclosure and membership replay required')
    z
}

# E7D: per-use admission of the existing registered scientific refusal.
# Only source and stream reconstruction may establish terminal evidence.
# Failure rate does not consume truth. Membership remains a separate use.
sl_c7_registered_failure_local <- function(source,profile,namespace,revision,slots,method,use='failure_evidence'){
    need<-sl_c12a_need
    need(identical(use,'failure_evidence')||identical(use,'covers'),
        'FAILURE_USE','explicit failure evidence or coverage use required')
    p<-sl_w2f1_contracts(source,profile,namespace,revision)
    plan<-sl_w2f2_plan(source,profile,namespace,revision);h<-plan$identity
    mk<-sl_key_token(method)
    w<-if(identical(mk,sl_key_token(p$restricted)))'restricted'else
        if(identical(mk,sl_key_token(p$regular)))'regular'else NULL
    need(!is.null(w),'FAILURE_PRODUCER','exact registered producer required')
    if(use=='failure_evidence')need(identical(w,'restricted'),
        'FAILURE_APPLICABILITY','declared failure-rate evaluation binds restricted producer only')
    # Existing W2F2 reconstructs all scientific inputs and receipts.
    receipts<-sl_w2f2_execute(plan,source,profile,namespace,revision,slots)
    rows<-lapply(receipts,function(q){
        a<-sl_w2f3_operand_local(q,plan,p)
        s<-p$scenarios[[q$slot%/%h$replicates+1L]]
        role<-s[[w]];e<-s$evaluations[[if(use=='failure_evidence')4L else 1L]]
        # Coverage evaluation here is the declared restricted-port use.
        need(identical(e$ports,list(role$qualifiers$port)),
            'FAILURE_APPLICABILITY','declared evaluation and selected port must align')
        st<-a[[paste0(w,'_status')]]
        membership<-a[[paste0(w,'_membership')]]
        event<-NULL;status<-'Withheld';reason<-a$reason;access<-NULL
        if(identical(q$receipt$status,'RecordedMethodOutcomes')){
            info<-sl_d_derive(h$policy,list(sl_d_information(h$policy,h$observed_token),
                sl_d_information(h$policy,h$public_token)))
            if(use=='covers')info<-sl_d_derive(h$policy,list(info,q$receipt$reference$access$information))
            access<-sl_d_access(h$policy,e$key,info)
            need(identical(access$status,'authorized')&&!access$oracle,
                'FAILURE_ACCESS','declared per-use evaluation information required')
            if(use=='failure_evidence'&&st %in% c('Valid','TerminalScientificFailure')){
                event<-as.integer(st=='TerminalScientificFailure')
                status<-'RegisteredFailureEvidenceAdmitted';reason<-NULL
            }
            if(use=='covers'&&st=='Valid'&&!is.null(membership)){
                status<-'RegisteredMembershipAdmitted';reason<-NULL
            }
        }
        list(unit=a$unit,slot=a$slot,target=a$target,port=role$qualifiers$port,evaluation=e$key,
            use=use,applicability='DeclaredEligibleUnit',method_status=st,status=status,reason=reason,
            failure_event=event,membership=if(use=='covers')membership else NULL,
            access=access,receipt_sha256=q$receipt_sha256,
            denominator=NULL,penalty=NULL,ideal_law_exactness=FALSE)
    })
    list(schema='SimLang-C7-registered-failure-v0.1',plan_id=plan$plan_id,
        source_sha256=p$source_sha256,producer=method,use=use,slots=slots,receipts=receipts,rows=rows,
        scope='registered_W2F_declared_port_and_use_only',aggregation_authorized=FALSE,
        dispatch_authorized=FALSE)
}
sl_c7_registered_failure_check_local <- function(candidate,source,profile,namespace,revision,slots,method,use='failure_evidence'){
    z<-sl_c7_registered_failure_local(source,profile,namespace,revision,slots,method,use)
    sl_c12a_need(identical(candidate,z),'FAILURE_REPLAY','exact source, stream, producer, use and receipt replay required')
    z
}
