# W2F3: locally reconstructed failure-aware evidence and five population reductions.
# Never accept external receipts as admitted; public-to-this-layer entry points
# reconstruct the registered source and stream. Pairing is deferred to W2F4.
sl_w2f3_operand_local <- function(q,plan,p){
    need<-sl_w1b_need;h<-plan$identity;k<-sl_5a_int(q$slot,0L,h$declared_units-1L)
    i<-k%/%h$replicates+1L;j<-k%%h$replicates+1L;s<-p$scenarios[[i]];r<-q$receipt
    u<-list(study=p$study,scenario=s$id,replicate=j)
    a<-sl_5a_address(h$namespace,s$id,j,'data',sl_i3_path(sl_key_token(p$study),p$observed))
    need(identical(q$schema,'SimLang-W2F2-unit-outcomes-v0.1')&&identical(q$plan_id,plan$plan_id)&&
         identical(q$receipt_sha256,sl_w1e4_hash(r))&&identical(r$unit,u)&&
         identical(r$sample$start$record$request$address,a)&&identical(r$sample$start$record$slot,k)&&
         identical(r$sample$count,s$count)&&identical(r$ideal_law_exactness,FALSE),
         'FAIL_PERFORMANCE_CUSTODY','aligned source unit and sampler required')
    out<-list(slot=k,unit=u,target=s$truth$identity,receipt_sha256=q$receipt_sha256,
        regular_port=s$regular$qualifiers$port,restricted_port=s$restricted$qualifiers$port,
        regular_status='Unresolved',restricted_status='Unresolved',
        regular_membership=NULL,restricted_membership=NULL,state='Unresolved',reason='generator_unavailable')
    if(r$status=='GeneratorUnavailable'){
        need(!identical(r$sample$status,'Available')&&is.null(r$regular)&&is.null(r$restricted)&&is.null(r$memberships)&&is.null(r$reference),'FAIL_GENERATOR_STATE','unavailable generator cannot carry method evidence')
        return(out)
    }
    need(identical(r$status,'RecordedMethodOutcomes')&&identical(r$sample$status,'Available')&&
         identical(r$reference,sl_w2f2_reference_local(p,s,h))&&
         identical(r$sample$payload$shape,list(s$count)),'FAIL_PERFORMANCE_REFERENCE','aligned reference and observations required')
    obs<-as.list(vapply(r$sample$payload$items,function(x)x$bits,character(1),USE.NAMES=FALSE))
    need(length(obs)==s$count,'FAIL_PERFORMANCE_SAMPLE','sample extent required')
    info<-sl_d_derive(h$policy,list(sl_d_information(h$policy,h$observed_token),sl_d_information(h$policy,h$public_token)))
    for(w in c('regular','restricted')){
        m<-r[[w]];role<-s[[w]];key<-p[[w]]
        ac<-sl_d_access(h$policy,key,info)
        need(identical(m$unit,u)&&identical(m$role,role)&&identical(m$access,ac)&&
             identical(ac$status,'authorized')&&!ac$oracle&&identical(m$observation_sha256,sl_w1e4_hash(obs)),
             'FAIL_PERFORMANCE_METHOD','aligned method provenance required')
        if(w=='restricted'&&m$status!='Unresolved'){
            g<-sl_w2f2_guard_local(m$candidate_interval,m$locals[[h$restricted$spread]],h$restricted$guard)
            need(identical(m$guard,g)&&identical(m$status,g$status)&&identical(m$interval,g$interval)&&identical(m$reason,g$reason),'FAIL_PERFORMANCE_GUARD','retained adapter outcome required')
        }
        if(w=='regular')need(m$status!='TerminalScientificFailure'&&
             (m$status!='Valid'||identical(m$interval,m$candidate_interval)),'FAIL_PERFORMANCE_REGULAR','regular procedure cannot claim spread refusal')
        v<-sl_w2f2_membership_local(m,role,r$reference)
        need(identical(v,r$memberships[[w]]),'FAIL_PERFORMANCE_MEMBERSHIP','membership differs from retained interval and reference')
        out[[paste0(w,'_status')]]<-m$status
        out[paste0(w,'_membership')]<-list(v$membership)
    }
    # Check the distinct scientific information requirements. Failure rate does
    # not use truth; membership evaluations require the evaluation reference.
    for(i in 1:5){
        inf<-if(i==4L)info else sl_d_derive(h$policy,list(info,r$reference$access$information))
        ac<-sl_d_access(h$policy,p$evaluations[[i]],inf)
        need(identical(ac$status,'authorized')&&!ac$oracle,'FAIL_PERFORMANCE_ACCESS','evaluation information not authorized')
    }
    m<-r$memberships$restricted
    out$state<-switch(out$restricted_status,TerminalScientificFailure='TerminalScientificFailure',
        Unresolved='Unresolved',Valid=if(m$status=='Available')if(m$membership==1L)'Covered'else'Uncovered'else'ValidReferenceUnavailable')
    out['reason']<-list(m$reason)
    out
}
# The six states encode *all* fixed eligible units, including unexecuted ones.
# ValidReferenceUnavailable means a resolved protocol refusal of exact reference
# (not a pending lookup). Thus its availability classification is known false.
# Unresolved and Pending cannot establish the available population membership.
# Shared required-port failure rate, independent of reference availability.
sl_fixed_terminal_failure_local <- function(B,P,U,F){
    sl_w1b_need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
        all(vapply(list(P,U,F),function(x)is.integer(x)&&length(x)==1L&&!is.na(x)&&x>=0L,logical(1)))&&
        as.double(P)+U+F<=B,'FAIL_POPULATION','valid fixed eligible failure counts required')
    if(P+U==0L)list(status='Available',denominator=B,value=F/B,reason=NULL)
    else list(status='Withheld',denominator=NULL,value=NULL,reason=if(P>0L)'incomplete_declared_roster'else'unresolved_method_outcomes')
}
sl_w2f3_reduce_local <- function(states,B){
    need<-sl_w1b_need
    labels<-c('Pending','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable','Covered','Uncovered')
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&is.character(states)&&is.null(attributes(states))&&
         length(states)==B&&!anyNA(states)&&all(states %in% labels),'FAIL_POPULATION','complete fixed eligible state vector required')
    counts<-setNames(lapply(labels,function(s)as.integer(sum(states==s))),labels)
    P<-counts$Pending;U<-counts$Unresolved;F<-counts$TerminalScientificFailure;M<-counts$ValidReferenceUnavailable
    K<-counts$Covered;L<-counts$Uncovered;A<-K+L
    known<-P+U==0L
    result<-function(status,den=NULL,value=NULL,reason=NULL)list(status=status,denominator=den,value=value,reason=reason)
    why<-if(P>0L)'incomplete_declared_roster'else if(U>0L)'unresolved_method_outcomes'else if(M>0L)'reference_unavailable'else'terminal_refusal_without_membership'
    eligible<-if(A==B)result('Available',B,K/B)else result('Withheld',reason=why)
    available<-if(!known)result('Withheld',reason=why)else if(A==0L)result('UndefinedEmptyCohort',reason='no_resolved_available_memberships')else result('Available',A,K/A)
    joint<-if(A+F==B)result('Available',B,K/B)else result('Withheld',reason=why)
    fail<-sl_fixed_terminal_failure_local(B,P,U,F)
    # The outer completion set is the full binary cube of unresolved
    # memberships, including refusal and unexecuted units. It is not an
    # assertion that a valid counterfactual interval exists.
    bounds<-result('CompletionBoundsAvailable',B,list(lower=K/B,upper=(K+B-A)/B))
    bounds$resolved_favorable<-K;bounds$resolved_unfavorable<-L;bounds$unresolved<-B-A
    bounds$scope<-'hypothetical_binary_outer_completion_not_sampling_confidence_interval'
    list(declared=B,recorded=B-P,pending=P,unresolved=U,terminal_failure=F,valid_ports=A+M,
         valid_reference_unavailable=M,available=A,covered=K,uncovered=L,
         availability_classification_complete=known,counts=counts,
         results=list(eligible,available,joint,fail,bounds))
}
sl_w2f3_run <- function(plan,source,profile,namespace,revision,slots){
    need<-sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),'FAIL_BATCH','one to 24 distinct slots required')
    sl_w2f2_plan_check(plan,source,profile,namespace,revision)
    p<-sl_w2f1_contracts(source,profile,namespace,revision);h<-plan$identity;B<-h$replicates
    need(all(slots>=0L&slots<h$declared_units),'FAIL_SLOT','declared slots required')
    ordered<-sort(slots);slots<-integer(length(ordered))
    for(j in seq_along(ordered))slots[[j]]<-ordered[[j]]
    receipts<-lapply(slots,function(k)sl_w2f2_unit_local(plan,p,profile,k))
    operands<-lapply(receipts,sl_w2f3_operand_local,plan=plan,p=p)
    rows<-list()
    for(i in seq_along(h$scenario_order)){
        sid<-h$scenario_order[[i]];s<-p$scenarios[[i]]
        states<-rep('Pending',B)
        for(a in operands)if(identical(a$unit$scenario,sid)){
            j<-a$slot-(i-1L)*B+1L
            need(j>=1L&&j<=B&&identical(j,a$unit$replicate)&&identical(a$target,s$truth$identity)&&
                 identical(a$restricted_port,s$restricted$qualifiers$port)&&identical(states[[j]],'Pending'),
                 'FAIL_COHORT_UNIT','unique aligned eligible unit required')
            states[[j]]<-a$state
        }
        z<-sl_w2f3_reduce_local(states,B)
        for(j in 1:5){
            e<-s$evaluations[[j]]
            z$results[[j]]$contract<-e;z$results[[j]]$scenario<-sid
        }
        names(z$results)<-names(s$evaluations)[1:5]
        law<-h$laws[[i]]$law$law$outcome$payload
        variance<-sl_c4_items(law$parameters$variance)[[1L]]
        cut<-as.double(s$count-1L)*4/variance
        # Ideal Normal model reference, not calibration of represented sampler.
        z$model_reference<-list(failure=pchisq(cut,df=s$count-1L),success=pchisq(cut,df=s$count-1L,lower.tail=FALSE),
            variance=variance,n=s$count,scope='ideal_iid_normal_chisquare_spread_reference_no_joint_independence_claim')
        z$scenario<-sid;z$target<-s$truth$identity;z$states<-states
        z$paired<-list(contract=s$evaluations[[6L]],status='PairedPending',value=NULL)
        rows[[sid]]<-z
    }
    identity<-list(plan_id=plan$plan_id,slots=slots,receipt_hashes=lapply(receipts,function(q)q$receipt_sha256),
        operand_sha256=sl_w1e4_hash(operands),rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W2F3-performance-snapshot-v0.1',snapshot_id=sl_w1e4_hash(identity),identity=identity,
        status=if(length(receipts)==h$declared_units&&all(vapply(rows,function(z)z$availability_classification_complete,logical(1))))'RosterClassified'else'RosterIncomplete',
        declared=h$declared_units,recorded=length(receipts),receipts=receipts,operands=operands,rows=rows,
        scope='bounded_failure_aware_five_population_reductions',identity_encoding='local_R_serialization_v3_not_portable',
        ideal_law_exactness=FALSE,paired_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w2f3_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w2f3_run(plan,source,profile,namespace,revision,slots)),'FAIL_PERFORMANCE_REPLAY','failure-aware snapshot differs from source and stream replay')
    invisible(TRUE)
}
