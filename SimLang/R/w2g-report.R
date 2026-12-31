# W2G4: reduction of a structurally restored trusted local ledger.
# No implicit realization, resampling, independent scientific audit or external
# contribution admission. Fixed declared roster, never the observed subset.
sl_w2g4_scenario_local <- function(plan,p,i,rr){
    h<-plan$identity;native<-plan$native$identity;B<-h$replication$replicates
    sid<-h$scenario_order[[i]];cap<-h$capability;sc<-p$scenarios[[i]]
    present<-!vapply(rr,is.null,logical(1));recorded<-as.integer(sum(present))
    ev<-lapply(rr,function(q)if(is.null(q))NULL else q$record$evidence)
    need<-sl_w1b_need
    need(length(rr)==B&&identical(sc$id,sid),'W2_REPORT_ROSTER','aligned complete scenario roster required')
    values<-function(field,admitted,type='double'){
        v<-if(type=='integer')rep(NA_integer_,B)else rep(NA_real_,B)
        for(j in which(present))if(ev[[j]]$status==admitted)
            v[[j]]<-if(type=='integer')ev[[j]][[field]]else sl_w2g2_bits_local(ev[[j]][[field]])
        v
    }
    if(cap=='hypothesis'){
        sc<-p$scenarios[[sid]];ports<-list()
        for(m in sc$roles)for(r in m)ports[[length(ports)+1L]]<-r$qualifiers$port
        v<-matrix(NA_real_,B,length(ports))
        for(j in which(present))for(l in seq_along(ports)){
            a<-ev[[j]]$decisions[[l]]
            need(identical(a$port,ports[[l]]),'W2_REPORT_PORT','ordered source decision port required')
            if(a$status=='RegisteredAdmitted')v[j,l]<-as.double(a$decision)
        }
        point<-sl_w2b3_reduce_local(sc$evaluations,v,ports,B,recorded)
        return(list(point=point,uncertainty=NULL,paired=NULL))
    }
    if(cap=='prediction'){
        v<-values('squared_error_bits','RegisteredAdmitted')
        row<-sl_w2c3_reduce_local(v,B,recorded)
        row$scenario<-sid;row$evaluation<-p$evaluation;row$target<-p$target
        row$prediction_port<-sl_d_port(p$registry,p$method,p$output)
        law<-native$laws[[i]]$observed$law$outcome$payload
        variance<-sl_c4_items(law$parameters$variance)[[1L]]
        row$model_reference<-list(formula='variance*(1+1/n)',variance=variance,n=sc$count,
            value=variance+variance/sc$count,scope='ideal_independent_normal_model_not_sampler_accuracy_claim')
        return(list(point=row,uncertainty=NULL,paired=NULL))
    }
    if(cap=='composition'){
        v<-values('membership','RegisteredAdmitted','integer')
        row<-sl_w2d3_reduce_local(v,B,recorded)
        row$scenario<-sid;row$evaluation<-p$evaluation;row$target<-p$target
        row$confidence_port<-sc$role$qualifiers$port
        row$model_reference<-list(value=0.95,scope='ideal_iid_normal_Student_pivot_not_sampler_or_numerical_calibration')
        return(list(point=row,uncertainty=NULL,paired=NULL))
    }
    if(cap=='custom_metric'){
        v<-values('squared_error_bits','Available')
        row<-sl_w2e3_reduce_local(v,B,recorded)
        row$scenario<-sid;row$evaluation<-p$evaluation;row$template<-p$metric;row$target<-sc$role$identity
        row$estimate_port<-sc$role$qualifiers$port
        law<-native$laws[[i]]$law$law$outcome$payload
        variance<-sl_c4_items(law$parameters$variance)[[1L]]
        row$model_reference<-list(formula='sqrt(variance/n)',variance=variance,n=sc$count,value=sqrt(variance/sc$count),scope='ideal_iid_normal_mean_not_sampler_accuracy_claim')
        row$uncertainty<-list(key=p$uncertainty,operand=p$evaluation,status='UncertaintyPending',value=NULL)
        need(identical(p$template$contribution,'squared_error')&&identical(p$template$functional,'sqrt_expectation')&&
            identical(sc$uncertainty$operand,p$evaluation)&&identical(native$laws[[i]]$law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&
            identical(native$laws[[i]]$law$law$outcome$type$law,'Normal'),
            'W2_REPORT_MCSE','registered fixed Normal model and same contribution cohort required')
        q<-sl_w2e4_delta_local(v,B,recorded)
        need(identical(q$point,row$value),'W2_REPORT_MCSE','same point contribution required')
        uncertainty<-list(scenario=sid,evaluation=p$uncertainty,operand=p$evaluation,target=sc$role$identity,
            declared=B,recorded=recorded,available=row$available,applicability='ApplicableUnderRegisteredModelAssumption',
            numerical=q,status=q$status,reason=q$reason,mcse=q$mcse,
            model_reference=list(value=row$model_reference$value/sqrt(2*as.double(B)),scope='ideal_normal_asymptotic_delta_reference_not_finite_B_exact_mcse'),
            uncertainty_scope='model_based_delta_plugin_on_represented_contributions',population_zero_variance_established=FALSE)
        return(list(point=row,uncertainty=uncertainty,paired=NULL))
    }
    need(cap=='terminal_refusal','W2_REPORT_CAPABILITY','qualified capability required')
    left<-right<-rep('Pending',B)
    for(j in which(present)){
        a<-ev[[j]]
        left[[j]]<-sl_w2f4_state_local(a$regular$status,a$regular$membership)
        right[[j]]<-sl_w2f4_state_local(a$restricted$status,a$restricted$membership)
        need(identical(right[[j]],a$state),'W2_REPORT_STATE','same restricted state required')
    }
    row<-sl_w2f3_reduce_local(right,B)
    for(j in 1:5){row$results[[j]]$contract<-sc$evaluations[[j]];row$results[[j]]$scenario<-sid}
    names(row$results)<-names(sc$evaluations)[1:5]
    law<-native$laws[[i]]$law$law$outcome$payload
    variance<-sl_c4_items(law$parameters$variance)[[1L]]
    cut<-as.double(sc$count-1L)*4/variance
    row$model_reference<-list(failure=pchisq(cut,df=sc$count-1L),success=pchisq(cut,df=sc$count-1L,lower.tail=FALSE),
        variance=variance,n=sc$count,scope='ideal_iid_normal_chisquare_spread_reference_no_joint_independence_claim')
    row$scenario<-sid;row$target<-sc$truth$identity;row$states<-right
    if(length(sc$evaluations)>6L)for(k in names(sc$evaluations)[-(1:6)]){
        e <- sc$evaluations[[k]]
        need(identical(e$target,sc$truth$identity)&&identical(e$ports,list(sc$restricted$qualifiers$port))&&
            identical(e$operation,'penalized_loss')&&identical(e$population,'eligible')&&e$declared==B,
            'FAIL_PENALTY_SCOPE','exact eligible cohort and restricted port required')
        value <- sl_c3_represented_scalar(e$penalty_bits,'PENALTY_LITERAL','finite represented penalty required')
        z <- sl_c7_penalty_reduce_local(right,B,value)
        z$contract <- e;z$scenario <- sid
        z$units <- lapply(seq_len(B),function(j)list(replicate=j,receipt=rr[[j]]$sha256,
            failure_status=if(is.null(ev[[j]]))'Pending'else ev[[j]]$restricted$status,
            valid_sibling=!is.null(ev[[j]])&&identical(ev[[j]]$regular$status,'Valid')))
        row$results[[k]] <- z
    }
    row$paired<-list(contract=sc$evaluations[[6L]],status='PairedPending',value=NULL)
    e<-sc$evaluations[[6L]]
    need(identical(e$operation,'paired_difference')&&identical(e$population,'jointly_available')&&
        identical(e$base_population,'eligible')&&identical(e$operand,sc$evaluations[[1L]]$key)&&
        identical(sc$evaluations[[1L]]$population,'eligible')&&
        identical(e$ports,list(sc$regular$qualifiers$port,sc$restricted$qualifiers$port))&&
        identical(e$target,sc$truth$identity)&&identical(e$declared,B),'W2_REPORT_PAIR','ordered source paired contract required')
    inf<-sl_d_derive(native$policy,list(sl_d_information(native$policy,native$observed_token),sl_d_information(native$policy,native$public_token),sl_d_information(native$policy,native$truth_token)))
    ac<-sl_d_access(native$policy,e$key,inf)
    need(identical(ac$status,'authorized')&&!ac$oracle,'W2_REPORT_ACCESS','paired evaluation access required')
    q<-sl_w2f4_pair_local(left,right,B)
    need(identical(q$recorded,row$recorded)&&q$jointly_available<=row$available,'W2_REPORT_PAIR','common cohort accounting required')
    q$contract<-e;q$scenario<-sid;q$target<-e$target;q$access<-ac
    q$left_states<-left;q$right_states<-right
    q$conditioning_premise<-'positive_population_joint_availability_required_for_population_interpretation'
    q$ideal_model_reference<-list(value=0,scope='same_student_interval_on_guard_success_ideal_model_conditional_on_positive_success_probability')
    list(point=row,uncertainty=NULL,paired=q)
}
sl_w2g4_snapshot <- function(path,plan,source,profile,namespace,revision,metadata=NULL){
    p<-sl_w2g2_context_local(plan,source,profile,namespace,revision,metadata)
    s<-sl_w2g3_scan_local(path,plan,p);sl_w2g4_snapshot_local(s,plan,p)
}
# C6.5 same original reduction over the one locally reconstructed prefix.
sl_w2g4_snapshot_local <- function(s,plan,p){
    h<-plan$identity;B<-h$replication$replicates
    rows<-inventory<-list()
    for(i in seq_along(h$scenario_order)){
        sid<-h$scenario_order[[i]];b<-h$blocks[[i]]
        ix<-seq.int(b$first_slot,b$last_slot)+1L
        rr<-s$terminal[ix];present<-!vapply(rr,is.null,logical(1))
        sl_w1b_need(length(ix)==B&&all(present==(s$status[ix]=='Recorded')),'W2_REPORT_ROSTER','declared roster and recorded receipts must agree')
        a<-sl_w2g4_scenario_local(plan,p,i,rr)
        rows[[sid]]<-list(scenario=sid,declared=B,recorded=as.integer(sum(present)),
            pending=as.integer(sum(!present)),ledger_states=s$status[ix],point=a$point,uncertainty=a$uncertainty,paired=a$paired)
        inventory[[sid]]<-vapply(rr,function(q)if(is.null(q))NA_character_ else q$sha256,character(1))
    }
    n<-as.integer(sum(s$status=='Recorded'))
    identity<-list(schema='SimLang-W2G4-snapshot-v0.1',plan_id=plan$plan_id,
        ordered_compact_evidence_sha256=sl_w1e4_hash(inventory),rows_sha256=sl_w1e4_hash(rows))
    # Roster completion is NOT a claim all scientific evaluations are available.
    list(schema=identity$schema,snapshot_id=sl_w1e4_hash(identity),identity=identity,
        identity_encoding='local_R_serialization_v3_not_portable',
        status=if(n==h$declared_units)'RosterRecorded'else'RosterIncomplete',
        declared=h$declared_units,recorded=n,attempts=sum(s$attempts),operational_tip=s$tip,
        rows=rows,ordered_compact_evidence=inventory,scope='trusted_local_fixed_declared_roster_reduction',
        evidence_assurance='structural_restore_not_independent_scientific_replay',
        ideal_law_exactness=FALSE,dispatch_authorized=FALSE)
}
sl_w2g4_check <- function(candidate,path,plan,source,profile,namespace,revision,metadata=NULL){
    sl_w1b_need(identical(candidate,sl_w2g4_snapshot(path,plan,source,profile,namespace,revision,metadata)),
        'W2_REPORT_REPLAY','report differs from independently restored compact evidence')
    invisible(TRUE)
}
