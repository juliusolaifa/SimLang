# W2F4: common jointly available cohort, never subtract marginal rates.
# Pure reducer only; evidence comes from source-reconstructed W2F3.
sl_w2f4_pair_local <- function(left,right,B){
    need<-sl_w1b_need
    labels<-c('Pending','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable','Covered','Uncovered')
    valid<-function(x)is.character(x)&&is.null(attributes(x))&&length(x)==B&&!anyNA(x)&&all(x %in% labels)
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&valid(left)&&valid(right)&&identical(left=='Pending',right=='Pending'),
        'FAIL_PAIR_ROSTER','same fixed eligible roster and pending status required')
    available<-function(x)x %in% c('Covered','Uncovered')
    unavailable<-function(x)x %in% c('TerminalScientificFailure','ValidReferenceUnavailable')
    both<-available(left)&available(right)
    excluded<-unavailable(left)|unavailable(right)
    unknown<-!both&!excluded
    A<-as.integer(sum(both))
    out<-list(declared=B,recorded=as.integer(sum(left!='Pending')),jointly_available=A,
        known_excluded=as.integer(sum(excluded)),unknown=as.integer(sum(unknown)),
        classification_complete=!any(unknown),denominator=NULL,value=NULL,
        left_coverage=NULL,right_coverage=NULL,joint_counts=NULL,
        status='Withheld',reason='unknown_joint_availability',
        representation='binary64_plugin_not_certified_exact',
        population='jointly_available',orientation='regular_minus_restricted')
    if(any(unknown))return(out)
    if(A==0L){out$status<-'UndefinedEmptyCohort';out$reason<-'no_jointly_available_memberships';return(out)}
    l<-as.integer(left[both]=='Covered');r<-as.integer(right[both]=='Covered')
    n<-list(n00=sum(l==0L&r==0L),n01=sum(l==0L&r==1L),n10=sum(l==1L&r==0L),n11=sum(l==1L&r==1L))
    need(sum(unlist(n,use.names=FALSE))==A,'FAIL_PAIR_COUNTS','joint count mismatch')
    out$denominator<-A;out$joint_counts<-n
    out$left_coverage<-(n$n10+n$n11)/A;out$right_coverage<-(n$n01+n$n11)/A
    out$value<-(n$n10-n$n01)/A;out$status<-'Available';out$reason<-NULL
    out
}
sl_w2f4_state_local <- function(status,membership){
    need<-sl_w1b_need
    need(is.character(status)&&length(status)==1L&&!is.na(status)&&status %in% c('Valid','Unresolved','TerminalScientificFailure'),
        'FAIL_PAIR_METHOD','known recorded method disposition required')
    if(status!='Valid'){
        need(is.null(membership),'FAIL_PAIR_MEMBERSHIP','nonvalid method cannot carry membership')
        return(status)
    }
    if(is.null(membership))return('ValidReferenceUnavailable')
    need(is.integer(membership)&&length(membership)==1L&&!is.na(membership)&&membership %in% 0:1,
        'FAIL_PAIR_MEMBERSHIP','binary resolved membership required')
    if(membership==1L)'Covered'else'Uncovered'
}
sl_w2f4_run <- function(plan,source,profile,namespace,revision,slots){
    need<-sl_w1b_need
    z<-sl_w2f3_run(plan,source,profile,namespace,revision,slots)
    p<-sl_w2f1_contracts(source,profile,namespace,revision);h<-plan$identity;B<-h$replicates
    rows<-list()
    for(i in seq_along(h$scenario_order)){
        sid<-h$scenario_order[[i]];s<-p$scenarios[[i]];row<-z$rows[[sid]];e<-s$evaluations[[6L]]
        need(identical(row$paired$contract,e)&&identical(row$target,s$truth$identity)&&
             identical(e$operation,'paired_difference')&&identical(e$population,'jointly_available')&&identical(e$base_population,'eligible')&&
             identical(e$operand,s$evaluations[[1L]]$key)&&identical(s$evaluations[[1L]]$population,'eligible')&&
             identical(e$ports,list(s$regular$qualifiers$port,s$restricted$qualifiers$port))&&
             identical(e$target,s$truth$identity)&&identical(e$declared,B),
             'FAIL_PAIR_CONTRACT','ordered base eligible coverage operands and shared target required')
        left<-right<-rep('Pending',B);keys<-list()
        for(a in z$operands)if(identical(a$unit$scenario,sid)){
            j<-a$slot-(i-1L)*B+1L
            need(j>=1L&&j<=B&&identical(j,a$unit$replicate)&&identical(a$target,e$target)&&
                 identical(a$regular_port,e$ports[[1L]])&&identical(a$restricted_port,e$ports[[2L]])&&
                 identical(left[[j]],'Pending')&&identical(right[[j]],'Pending'),
                 'FAIL_PAIR_UNIT','unique aligned unit and ordered ports required')
            left[[j]]<-sl_w2f4_state_local(a$regular_status,a$regular_membership)
            right[[j]]<-sl_w2f4_state_local(a$restricted_status,a$restricted_membership)
            need(identical(right[[j]],a$state),'FAIL_PAIR_STATE','restricted state must match performance evidence')
            keys[[length(keys)+1L]]<-list(slot=a$slot,receipt_sha256=a$receipt_sha256,left=left[[j]],right=right[[j]])
        }
        need(identical(right,row$states),'FAIL_PAIR_COHORT','restricted state roster differs from base eligible evaluation')
        inf<-sl_d_derive(h$policy,list(sl_d_information(h$policy,h$observed_token),sl_d_information(h$policy,h$public_token),sl_d_information(h$policy,h$truth_token)))
        ac<-sl_d_access(h$policy,e$key,inf)
        need(identical(ac$status,'authorized')&&!ac$oracle,'FAIL_PAIR_ACCESS','paired evaluation information required')
        q<-sl_w2f4_pair_local(left,right,B)
        need(identical(q$recorded,row$recorded)&&q$jointly_available<=row$available,'FAIL_PAIR_ACCOUNTING','common cohort must be subset of restricted availability')
        q$contract<-e;q$scenario<-sid;q$target<-e$target;q$access<-ac
        q$base_snapshot_id<-z$snapshot_id;q$operand_sha256<-sl_w1e4_hash(keys)
        q$left_states<-left;q$right_states<-right
        q$conditioning_premise<-'positive_population_joint_availability_required_for_population_interpretation'
        q$ideal_model_reference<-list(value=0,scope='same_student_interval_on_guard_success_ideal_model_conditional_on_positive_success_probability')
        rows[[sid]]<-q
    }
    identity<-list(base_snapshot_id=z$snapshot_id,rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W2F4-paired-snapshot-v0.1',identity=identity,snapshot_id=sl_w1e4_hash(identity),
        performance=z,rows=rows,status=if(all(vapply(rows,function(q)q$classification_complete,logical(1))))'JointRosterClassified'else'JointRosterIncomplete',
        scope='bounded_registered_failure_aware_six_evaluations',identity_encoding='local_R_serialization_v3_not_portable',
        ideal_law_exactness=FALSE,dispatch_authorized=FALSE)
}
sl_w2f4_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w2f4_run(plan,source,profile,namespace,revision,slots)),'FAIL_PAIR_REPLAY','paired snapshot differs from source and stream replay')
    invisible(TRUE)
}
