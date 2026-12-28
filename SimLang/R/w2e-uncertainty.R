# W2E4: model-conditional delta MCSE of the registered root expectation.
# The pure kernel is not a scientific admission or external evidence API.
sl_w2e4_delta_local <- function(v,B,recorded){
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
sl_w2e4_run <- function(plan,source,profile,namespace,revision,slots){
    need<-sl_w1b_need
    z<-sl_w2e3_run(plan,source,profile,namespace,revision,slots)
    p<-sl_w2e1_contracts(source,profile,namespace,revision);h<-plan$identity;B<-h$replicates
    need(identical(p$template$contribution,'squared_error')&&identical(p$template$functional,'sqrt_expectation')&&
         all(vapply(h$laws,function(a)identical(a$law$algorithm,'normal-box-muller-cos-two-uniform-r1')&&
             identical(a$law$law$outcome$type$law,'Normal'),logical(1))),
         'METRIC_MCSE_MODEL','registered fixed Normal mean model required')
    procedure<-list(id='fixed_iid_normal_mean_root_expectation_delta_r1',population='complete_declared_eligible_cohort',
        replication='fixed_iid_outer_units_conditional_on_scenario_model',
        independence='model_assumption_not_proved_by_pseudorandom_streams',
        finite_moment='Normal_mean_squared_error_has_finite_second_moment_under_ideal_model',
        regularity='positive_population_risk_and_positive_represented_sample_mean',
        variance_convention='sample_variance_B_minus_1_then_divide_by_B',
        transform='sqrt',minimum_replications=2L,
        guarantee='model_based_empirical_delta_mcse_not_exact_or_confidence_bound',
        zero_variation='observed_zero_not_population_zero',ideal_law_exactness=FALSE)
    rows<-list()
    for(i in seq_along(h$scenario_order)){
        sid<-h$scenario_order[[i]];sc<-p$scenarios[[i]];point<-z$rows[[sid]]
        need(identical(point$evaluation,p$evaluation)&&identical(point$template,p$metric)&&
             identical(point$target,sc$role$identity)&&identical(point$uncertainty$key,p$uncertainty)&&
             identical(point$uncertainty$operand,p$evaluation)&&identical(sc$uncertainty$operand,p$evaluation),
             'METRIC_MCSE_ALIGNMENT','same source evaluation target and uncertainty request required')
        v<-rep(NA_real_,B);recorded<-0L;keys<-list()
        for(a in z$operands)if(identical(a$unit$scenario,sid)){
            j<-a$slot-(i-1L)*B+1L;recorded<-recorded+1L
            need(j>=1L&&j<=B&&identical(j,a$unit$replicate)&&identical(a$identity,sc$role$identity)&&
                 identical(a$template,p$metric)&&identical(a$evaluation,p$evaluation),'METRIC_MCSE_UNIT','same registered contribution cohort required')
            keys[[length(keys)+1L]]<-list(slot=a$slot,receipt_sha256=a$receipt_sha256,status=a$status,squared_error_bits=a$squared_error_bits)
            if(a$status=='Available')v[[j]]<-sl_a4_unhex(a$squared_error_bits)
        }
        q<-sl_w2e4_delta_local(v,B,recorded)
        need(identical(q$point,point$value)&&identical(recorded,point$recorded)&&
             identical(as.integer(sum(!is.na(v))),point$available),'METRIC_MCSE_POINT','same point and uncertainty contributions required')
        ideal<-point$model_reference$value/sqrt(2*as.double(B))
        rows[[sid]]<-list(scenario=sid,evaluation=p$uncertainty,operand=p$evaluation,target=sc$role$identity,
            point_snapshot_id=z$snapshot_id,contribution_sha256=sl_w1e4_hash(keys),declared=B,recorded=recorded,available=point$available,
            applicability='ApplicableUnderRegisteredModelAssumption',numerical=q,status=q$status,reason=q$reason,mcse=q$mcse,
            model_reference=list(value=ideal,scope='ideal_normal_asymptotic_delta_reference_not_finite_B_exact_mcse'),
            uncertainty_scope='model_based_delta_plugin_on_represented_contributions',population_zero_variance_established=FALSE)
    }
    identity<-list(point_snapshot_id=z$snapshot_id,procedure=procedure,rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W2E4-uncertainty-snapshot-v0.1',snapshot_id=sl_w1e4_hash(identity),identity=identity,
        performance=z,procedure=procedure,rows=rows,
        status=if(all(vapply(rows,function(a)a$status=='ModelBasedMCSEAvailable',logical(1))))'ModelBasedUncertaintyAvailable'else'ModelBasedUncertaintyIncomplete',
        scope='bounded_registered_custom_metric_delta_mcse',identity_encoding='local_R_serialization_v3_not_portable',
        ideal_law_exactness=FALSE,dispatch_authorized=FALSE)
}
sl_w2e4_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w2e4_run(plan,source,profile,namespace,revision,slots)),'METRIC_MCSE_REPLAY','uncertainty snapshot differs from source and stream replay')
    invisible(TRUE)
}
