# W3D4: paired represented risks and numerical joint delta preview.
# Scientific MCSE requires separate estimator-specific moment evidence.
sl_w3d4_delta_local <- function(left,right,B,recorded){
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
sl_w3d4_reduce_local <- function(left,right,states,B,law){
    need<-sl_w1b_need;labels<-c('Pending','Unresolved','TerminalScientificFailure','Available')
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&is.character(states)&&is.null(attributes(states))&&
        length(states)==B&&!anyNA(states)&&all(states %in% labels)&&length(law)==1L&&law %in% c('Normal','StudentT3'),
        'REG_REDUCTION','complete eligible roster and scoped law required')
    counts<-setNames(lapply(labels,function(s)as.integer(sum(states==s))),labels);recorded<-B-counts$Pending
    need(length(left)==B&&length(right)==B&&all(is.na(left[states=='Pending']))&&all(is.na(right[states!='Available'])),
        'REG_REDUCTION_STATE','loss requires executed unit and available required port')
    R<-sl_w2e3_reduce_local(left,B,recorded);S<-sl_w2e3_reduce_local(right,B,recorded)
    paired<-as.integer(sum(!is.na(left)&!is.na(right)))
    D<-list(status='Withheld',denominator=NULL,value=NULL,reason='incomplete_paired_eligible_cohort',paired=paired)
    if(R$status=='Available'&&S$status=='Available'){
        need(paired==B,'REG_PAIRED_COHORT','complete common eligible cohort required')
        D$status<-'Available';D$denominator<-B;D$value<-R$value-S$value;D$reason<-NULL
    }
    U<-list(status='Withheld',value=NULL,denominator=NULL,
        reason=if(D$status!='Available')'point_unavailable'else if(law=='StudentT3')'student_t3_estimator_specific_joint_moment_conditions_unestablished'else'normal_robust_estimator_joint_moment_conditions_unestablished',
        applicability=if(law=='StudentT3')'WithholdUnlessEstimatorSpecificMomentEvidence'else'PendingEstimatorSpecificQualification',
        numerical_preview=sl_w3d4_delta_local(left,right,B,recorded),population_zero_variance_established=FALSE)
    F<-sl_fixed_terminal_failure_local(B,counts$Pending,counts$Unresolved,counts$TerminalScientificFailure)
    list(declared=B,recorded=recorded,counts=counts,paired_available=paired,results=list(R=R,S=S,D=D,U=U,F=F),
        population='complete_declared_eligible_cohort',scientific_mcse_authorized=FALSE)
}
# Only locally reconstructed D3 method outcomes enter this function.
# Full source/observation replay remains the external comparison path.
sl_w3d4_contribution_local <- function(p,s,u,m,registry){
    need<-sl_w1b_need;reg<-p$registry
    need(identical(m$unit,u)&&identical(m$observation_sha256,sl_w1e4_hash(m$observation))&&
        identical(m$registry_id,registry$registry_id)&&length(m$methods)==2L&&identical(m$source_sha256,p$source_sha256)&&
        identical(m$schema,'SimLang-W3D3-adapter-realization-v0.1')&&!m$scientific_admission&&!m$dispatch_authorized,
        'REG_CONTRIBUTION_CUSTODY','aligned source and observation required')
    sl_d_role_check(reg,s$truth);k<-s$reference_factor;tc<-sl_d_instance_check(reg,s$truth$identity)
    need(identical(s$truth$identity$scope$scenario,s$id)&&identical(names(tc$context_schema),k)&&
        identical(s$truth$identity$context[[k]],sl_i3_canonical(list(kind='decimal',exact=s$design[[k]]$exact)))&&
        identical(s$reference,sl_d_reference(reg,s$truth$identity,'Exact','source_slope_factor','source_design')),
        'REG_REFERENCE','aligned exact source reference required')
    o<-sl_a4_realize(tc$carrier,list(s$design[[k]]$literal),'literal','source_slope_factor')
    exact<-identical(o$status,'Available')&&length(o$payload$items)==1L&&identical(o$payload$items[[1L]]$relation,'exact')
    truth<-if(exact)o$payload$items[[1L]]$bits else NULL
    inf<-sl_d_derive(p$policy,lapply(p$observed_tokens,function(t)sl_d_information(p$policy,t)))
    ri<-sl_d_information(p$policy,p$truth_token)
    access<-lapply(1:5,function(i)sl_d_access(p$policy,p$evaluations[[i]],if(i==5L)inf else sl_d_derive(p$policy,list(inf,ri))))
    need(all(vapply(access,function(a)a$status=='authorized'&&!a$oracle,logical(1)))&&
        sl_d_access(p$policy,p$evaluations[[5L]],ri)$status=='denied','REG_EVALUATION_ACCESS','truth only for risk evaluations')
    contributions<-lapply(1:2,function(i){
        a<-m$methods[[i]];f<-a$fit;role<-s$roles[[i]];sl_d_role_check(reg,role)
        ac<-sl_d_access(p$policy,p$methods[[i]],inf)
        need(identical(s$relations[[i]],sl_d_relation(reg,'error',role,s$truth,s$reference))&&
            identical(a$unit,u)&&identical(a$role,role)&&identical(a$port,role$qualifiers$port)&&
            identical(a$access,ac)&&ac$status=='authorized'&&!ac$oracle&&identical(a$observation_sha256,m$observation_sha256)&&
            identical(a$registry_id,registry$registry_id)&&identical(a$fit_sha256,sl_w1e4_hash(f))&&
            identical(f$entry_sha256,sl_w1e4_hash(registry$identity$entries[[i]]))&&identical(f$adapter,p$method_specs[[i]]$adapter)&&
            f$status %in% c('Available','TerminalScientificFailure','Unresolved')&&!f$scientific_admission&&!f$dispatch_authorized,
            'REG_CONTRIBUTION_METHOD','aligned method and adapter required')
        z<-list(method=p$methods[[i]],port=role$qualifiers$port,target=role$identity,method_status=f$status,
            fit_sha256=a$fit_sha256,estimate_bits=NULL,error_bits=NULL,squared_error_bits=NULL,status='Withheld',reason=f$status)
        if(f$status!='Available'){
            need(is.null(f$estimate_bits)&&is.null(f$coefficient_bits),'REG_CONTRIBUTION_FAILURE','unavailable fit has no estimate')
            return(z)
        }
        need(identical(f$estimate_bits,f$coefficient_bits[['x']]),'REG_CONTRIBUTION_ESTIMATE','exact required coefficient evidence')
        z$estimate_bits<-f$estimate_bits
        if(!exact){z$reason<-'ReferenceUnavailable';return(z)}
        q<-sl_w2e2_square_local(f$estimate_bits,truth)
        z$error_bits<-q$error_bits;z$squared_error_bits<-q$squared_error_bits
        z$status<-if(q$status=='RegisteredAdmitted')'Available'else'Withheld'
        z$reason<-if(z$status=='Available')NULL else q$status;z
    })
    list(unit=u,target=s$truth$identity,reference=list(role=s$truth,descriptor=s$reference,exact_decimal=s$design[[k]]$exact,
        outcome=o,status=if(exact)'ExactRepresentedReference'else'ReferenceUnavailable',bits=truth),
        observation_sha256=m$observation_sha256,method_sha256=sl_w1e4_hash(m),access=access,contributions=contributions,
        paired=all(vapply(contributions,function(z)z$status=='Available',logical(1))),
        failure_state=contributions[[2L]]$method_status,scientific_admission=FALSE)
}
sl_w3d4_supplied <- function(source,profile,namespace,revision,registry,scenario,replicates,observations){
    need<-sl_w1b_need;p<-sl_w3d1_contracts(source,profile,namespace,revision)
    need(identical(registry,sl_w3d3_registry()),'REG_ADAPTER_REGISTRY','exact runtime registry required')
    ix<-which(vapply(p$scenarios,function(s)identical(s$id,scenario),logical(1)))
    need(length(ix)==1L,'REG_SCENARIO','registered scenario required');s<-p$scenarios[[ix]];B<-p$replication$replicates
    need(is.integer(replicates)&&is.null(attributes(replicates))&&length(replicates)>=1L&&length(replicates)<=24L&&
        !anyNA(replicates)&&!anyDuplicated(replicates)&&all(replicates>=1L&replicates<=B)&&is.list(observations)&&
        length(observations)==length(replicates),'REG_SUPPLIED','distinct declared replicate identities required')
    ord<-order(replicates);slots<-integer(length(ord));for(j in seq_along(ord))slots[[j]]<-replicates[[ord[[j]]]]
    receipts<-lapply(ord,function(j){
        a<-observations[[j]];need(is.list(a)&&identical(names(a),c('x','y')),'REG_SUPPLIED','only observed x/y permitted')
        m<-sl_w3d3_realize_local(p,registry,scenario,replicates[[j]],a$x,a$y)
        q<-sl_w3d4_contribution_local(p,s,m$record$unit,m$record,registry)
        list(method=m,contribution=q,contribution_sha256=sl_w1e4_hash(q))
    })
    left<-right<-rep(NA_real_,B);states<-rep('Pending',B)
    for(j in seq_along(slots)){
        q<-receipts[[j]]$contribution;k<-slots[[j]];states[[k]]<-q$failure_state
        if(q$contributions[[1L]]$status=='Available')left[[k]]<-sl_a4_unhex(q$contributions[[1L]]$squared_error_bits)
        if(q$contributions[[2L]]$status=='Available')right[[k]]<-sl_a4_unhex(q$contributions[[2L]]$squared_error_bits)
    }
    row<-sl_w3d4_reduce_local(left,right,states,B,s$error_law$kind);names(row$results)<-names(p$evaluations)
    row$contracts<-s$evaluations;row$scenario<-scenario;row$target<-s$truth$identity
    identity<-list(source_sha256=p$source_sha256,scenario=scenario,replicates=slots,registry_id=registry$registry_id,
        receipts=lapply(receipts,function(q)q$contribution_sha256),row_sha256=sl_w1e4_hash(row))
    list(schema='SimLang-W3D4-supplied-performance-v0.1',identity=identity,snapshot_id=sl_w1e4_hash(identity),
        receipts=receipts,row=row,custody='caller_supplied_not_generator_verified',scientific_admission=FALSE,
        scientific_mcse_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w3d4_check <- function(candidate,source,profile,namespace,revision,registry,scenario,replicates,observations){
    sl_w1b_need(identical(candidate,sl_w3d4_supplied(source,profile,namespace,revision,registry,scenario,replicates,observations)),
        'REG_PERFORMANCE_REPLAY','performance differs from source and supplied observation replay')
    invisible(TRUE)
}
