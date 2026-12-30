# W4B3: finite percentile interval and fixed eligible outer evaluation.
# Exact dyadic weighted sums reuse W3B2 integer limbs and nearest-even rounding.
# Internal arithmetic and locally reconstructed custody, not public admission.
sl_w4b3_means_local <- function(x,indices,procedure){
    need<-sl_w1b_need;n<-procedure$count;B<-procedure$inner_replicates
    need(identical(procedure,sl_w4b1_procedure(n))&&is.double(x)&&is.null(attributes(x))&&length(x)==n&&all(is.finite(x))&&
        is.integer(indices)&&is.null(attributes(indices))&&length(indices)==B*n&&!anyNA(indices)&&all(indices>=1L&indices<=n),
        'BOOT_MEANS','complete registered empirical index roster and finite observations required')
    # Integer weights are multiplicities, not floating point probability weights.
    # Each product/sum is <= n*65535; all these binary64 integers are exact.
    mag<-t(vapply(x,sl_w3b2_magnitude,numeric(136L)))
    pos<-mag;neg<-mag;pos[x<0,]<-0;neg[x>=0,]<-0
    vals<-numeric(B);rounded<-0L;failed<-NULL
    for(j in seq_len(B)){
        ix<-indices[(j-1L)*n+seq_len(n)];w<-tabulate(ix,nbins=n)
        a<-sl_w3b2_normalize(colSums(pos*w));b<-sl_w3b2_normalize(colSums(neg*w));sg<-sl_w3b2_cmp(a,b)
        q<-list(sign=sg,limbs=sl_w3b2_normalize(if(sg<0L)b-a else a-b),denominator=n,binary_exponent=-1074L)
        z<-sl_w3b2_round(q,mean(x[ix]))
        if(q$sign!=0L&&z$value==0){failed<-j;break}
        vals[[j]]<-z$value;rounded<-rounded+as.integer(z$relation!='exact')
    }
    list(status=if(is.null(failed))'Available'else'Unresolved',code=if(is.null(failed))NULL else'NONZERO_MEAN_UNDERFLOW',
        first_failed=failed,means=if(is.null(failed))vals else NULL,completed=if(is.null(failed))B else failed-1L,
        rounded_count=rounded,representation='exact_dyadic_weighted_sum_nearest_even_binary64')
}
sl_w4b3_interval_local <- function(x,indices,procedure){
    m<-sl_w4b3_means_local(x,indices,procedure);ranks<-unlist(procedure$ranks,use.names=FALSE)
    out<-list(status=m$status,code=m$code,inner=m,ranks=procedure$ranks,lower_bits=NULL,upper_bits=NULL,
        convention=procedure$quantile,representation='closed_interval',scientific_admission=FALSE)
    if(m$status=='Available'){
        v<-sort(m$means);out$lower_bits<-sl_a4_hex(v[ranks[1L]]);out$upper_bits<-sl_a4_hex(v[ranks[2L]])
    }
    out
}
sl_w4b3_finish_local <- function(q,plan,p){
    need<-sl_w1b_need;h<-plan$identity;k<-sl_5a_int(q$slot,0L,h$declared_units-1L);t<-sl_w4b2_task_local(plan,k)
    u<-t$identity;sc<-p$scenarios[[k%/%h$replicates+1L]];r<-q$receipt;reg<-p$registry
    need(identical(q$schema,'SimLang-W4B2-unit-v0.1')&&identical(q$plan_id,plan$plan_id)&&identical(q$receipt_sha256,sl_w1e4_hash(r))&&
        identical(r$unit,u$unit)&&identical(r$task_id,t$task_id)&&identical(sc$procedure,u$procedure)&&
        identical(r$sample$start$record,u$streams[[1L]])&&identical(r$sample$cursor$record,u$streams[[1L]])&&
        identical(r$sample$start$used,0L)&&identical(r$sample$cursor$used,u$streams[[1L]]$request$budget)&&
        identical(r$sample$primitive_steps,u$streams[[1L]]$request$budget)&&!r$scientific_admission&&!r$ideal_law_exactness&&!r$dispatch_authorized,
        'BOOT_INTERVAL_CUSTODY','aligned local outer and nested generation required')
    sl_d_role_check(reg,sc$role);sl_d_role_check(reg,sc$truth)
    tc<-sl_d_instance_check(reg,sc$role$identity);f<-sc$reference_factor
    need(identical(sc$role$identity,sc$truth$identity)&&identical(sc$role$identity$scope$scenario,sc$id)&&
        identical(names(tc$context_schema),f)&&identical(sc$role$identity$context[[f]],sl_i3_canonical(list(kind='decimal',exact=sc$design[[f]]$exact)))&&
        identical(sc$reference,sl_d_reference(reg,sc$role$identity,'Exact','source_factor','source_design'))&&
        identical(sc$relation,sl_d_relation(reg,'covers',sc$role,sc$truth,sc$reference)),
        'BOOT_REFERENCE','aligned confidence role and source truth required')
    out<-list(unit=u$unit,target=sc$truth$identity,port=sc$role$qualifiers$port,role=sc$role,
        generation_sha256=q$receipt_sha256,observation_sha256=r$observation_sha256,indices_sha256=NULL,
        interval=NULL,reference=NULL,access=NULL,membership=NULL,state='Unresolved',reason=r$status,
        scientific_admission=FALSE,ideal_law_exactness=FALSE)
    if(r$status=='GeneratorUnavailable'){
        need(r$sample$status=='Unavailable'&&is.null(r$resampling)&&is.null(r$observation_sha256),'BOOT_GENERATOR_FAILURE','no observations or resampling on generator failure')
        return(out)
    }
    z<-r$resampling;pr<-sc$procedure;n<-pr$count
    need(r$sample$status=='Available'&&identical(r$observation_sha256,sl_w1e4_hash(r$sample$payload))&&
        identical(r$sample$payload$shape,list(n))&&identical(z$schema,'SimLang-W4B2-resampling-v0.1')&&
        identical(z$procedure_sha256,sl_w1e4_hash(pr))&&identical(z$start$record,u$streams[[2L]])&&
        identical(z$cursor$record,u$streams[[2L]])&&identical(z$start$used,0L)&&identical(z$cursor$used,pr$randomization$budget)&&
        identical(z$primitive_steps,pr$randomization$budget)&&identical(z$shape,list(999L,n))&&identical(z$order,'row-major')&&
        sum(z$accepted_attempt_counts)+z$failed_count==999L*n&&!z$scientific_admission&&!z$ideal_iid_grid_exactness,
        'BOOT_RESAMPLING_CUSTODY','complete registered nested consumption required')
    obs<-sl_d_information(p$policy,p$observed_token);truth<-sl_d_information(p$policy,p$truth_token)
    ac<-sl_d_access(p$policy,p$method,sl_d_derive(p$policy,list(obs,sl_d_information(p$policy,p$public_token))))
    need(identical(ac,r$method_access)&&ac$status=='authorized'&&!ac$oracle&&sl_d_access(p$policy,p$method,truth)$status=='denied',
        'BOOT_METHOD_ACCESS','observed only method custody required')
    if(r$status=='ResamplingUnresolved'){
        need(z$status=='Unresolved'&&z$failed_count>0L&&is.null(z$indices)&&is.null(z$indices_sha256),'BOOT_RESAMPLING_FAILURE','exhaustion cannot expose partial indices')
        return(out)
    }
    need(r$status=='ResamplingAvailable'&&z$status=='Available'&&z$failed_count==0L&&identical(z$indices_sha256,sl_w1e4_hash(z$indices)),
        'BOOT_INDEX_CUSTODY','complete inner index payload required')
    x<-vapply(r$sample$payload$items,function(a){
        v<-sl_w2g2_bits_local(a$bits);need(identical(a$kind,'binary64'),'BOOT_OBSERVATION','binary64 observations required');v
    },numeric(1),USE.NAMES=FALSE)
    out$indices_sha256<-z$indices_sha256
    out$interval<-sl_w4b3_interval_local(x,z$indices,pr)
    if(out$interval$status!='Available'){out$reason<-out$interval$code;return(out)}
    access<-lapply(1:3,function(i)sl_d_access(p$policy,p$evaluations[[i]],if(i==2L)obs else sl_d_derive(p$policy,list(obs,truth))))
    need(all(vapply(access,function(a)a$status=='authorized'&&!a$oracle,logical(1)))&&
        sl_d_access(p$policy,p$evaluations[[2L]],truth)$status=='denied','BOOT_EVAL_ACCESS','reference only for coverage and uncertainty')
    out$access<-access
    o<-sl_a4_realize(tc$carrier,list(sc$design[[f]]$literal),'literal','source_factor')
    exact<-identical(o$status,'Available')&&length(o$payload$items)==1L&&identical(o$payload$items[[1L]]$relation,'exact')
    out$reference<-list(descriptor=sc$reference,outcome=o,status=if(exact)'ExactRepresentedReference'else'ReferenceUnavailable',
        bits=if(exact)o$payload$items[[1L]]$bits else NULL)
    if(!exact){out$state<-'ValidReferenceUnavailable';out$reason<-'ReferenceUnavailable';return(out)}
    out$membership<-sl_w1d3_membership(out$interval$lower_bits,out$interval$upper_bits,out$reference$bits)
    out$state<-if(out$membership==1L)'Covered'else'Uncovered';out$reason<-NULL
    out
}
# Fixed eligible outer population; no available-case switch.
# The Bernoulli variance is finite under the ideal iid outer experiment.
# Numerical MCSE is conditional on that model, not a backend iid certificate.
sl_w4b3_reduce_local <- function(states,B){
    z<-sl_w2f3_reduce_local(states,B);R<-z$results[[1L]];F<-z$results[[4L]]
    U<-list(status='Withheld',denominator=NULL,value=NULL,reason=R$reason,observed_zero_variation=NULL,
        population_zero_variance_established=FALSE,applicability='ConditionalOnIdealIIDCompleteOuterBinaryContributions',
        representation='sample_variance_over_outer_count_binary64',uncertainty_admitted=FALSE)
    if(R$status=='Available'){
        if(B<2L){U$status<-'InsufficientReplications';U$reason<-'sample_variance_requires_two_outer_units'}
        else{
            K<-as.double(z$covered);N<-as.double(B)
            U$status<-'NumericalMCSEAvailable';U$denominator<-B
            U$value<-sl_c4_binary_rate_mcse(K,N);U$reason<-NULL;U$observed_zero_variation<-K==0||K==N
        }
    }
    list(declared=B,recorded=z$recorded,counts=z$counts,results=list(R=R,F=F,U=U),
        population='complete_declared_eligible_outer_cohort',inner_replicates=999L,scientific_mcse_authorized=FALSE)
}
sl_w4b3_unit_local <- function(plan,p,slot){
    q<-sl_w4b2_unit_local(plan,p,slot);r<-sl_w4b3_finish_local(q,plan,p)
    list(schema='SimLang-W4B3-unit-v0.1',plan_id=plan$plan_id,slot=slot,generation=q,
        contribution=r,contribution_sha256=sl_w1e4_hash(r))
}
sl_w4b3_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'BOOT_BATCH','one to 24 distinct slots required')
    sl_w4b2_plan_check(plan,source,profile,namespace,revision)
    sl_w1b_need(all(slots>=0L&slots<plan$identity$declared_units),'BOOT_SLOT','declared outer slots required')
    p<-sl_w4b1_contracts(source,profile,namespace,revision)
    lapply(slots,function(k)sl_w4b3_unit_local(plan,p,k))
}
sl_w4b3_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w4b3_execute(plan,source,profile,namespace,revision,slots)),
        'BOOT_INTERVAL_REPLAY','contribution differs from registered stream and interval reconstruction')
    invisible(TRUE)
}

# W4B4: reduce only locally produced, aligned outer contributions.
# The caller-facing internal run reconstructs the plan and all requested units.
sl_w4b4_rows_local <- function(plan,p,units){
    need<-sl_w1b_need;h<-plan$identity;B<-h$replicates
    states<-lapply(h$scenario_order,function(s)rep('Pending',B));names(states)<-h$scenario_order
    for(q in units){
        k<-sl_5a_int(q$slot,0L,h$declared_units-1L);i<-k%/%B+1L;j<-k%%B+1L
        sc<-p$scenarios[[i]];a<-q$contribution;t<-sl_w4b2_task_local(plan,k)$identity
        need(identical(q$schema,'SimLang-W4B3-unit-v0.1')&&identical(q$plan_id,plan$plan_id)&&
            identical(q$contribution_sha256,sl_w1e4_hash(a))&&identical(q$generation$receipt_sha256,sl_w1e4_hash(q$generation$receipt))&&
            identical(a$generation_sha256,q$generation$receipt_sha256)&&identical(a$unit,t$unit)&&
            identical(a$target,sc$truth$identity)&&identical(a$port,sc$role$qualifiers$port)&&
            identical(a$role,sc$role)&&identical(states[[i]][[j]],'Pending')&&
            a$state %in% c('Covered','Uncovered','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable'),
            'BOOT_COHORT','unique aligned local contribution required')
        if(a$state %in% c('Covered','Uncovered')){
            need(identical(a$interval$status,'Available')&&identical(a$reference$status,'ExactRepresentedReference')&&
                identical(a$membership,sl_w1d3_membership(a$interval$lower_bits,a$interval$upper_bits,a$reference$bits))&&
                identical(a$state,if(a$membership==1L)'Covered'else'Uncovered'),
                'BOOT_COHORT_MEMBERSHIP','aligned represented membership required')
        }else need(is.null(a$membership),'BOOT_COHORT_MEMBERSHIP','unresolved membership must remain absent')
        states[[i]][[j]]<-a$state
    }
    rows<-lapply(seq_along(states),function(i){
        sc<-p$scenarios[[i]];r<-sl_w4b3_reduce_local(states[[i]],B)
        names(r$results)<-names(sc$evaluations)
        for(j in 1:3)r$results[[j]]$contract<-sc$evaluations[[j]]
        r$scenario<-sc$id;r$target<-sc$truth$identity;r$confidence_port<-sc$role$qualifiers$port
        r$states<-states[[i]];r$nominal_level<-sc$role$qualifiers$level
        r$nominal_scope<-'procedure_nominal_level_not_exact_coverage_reference';r
    });names(rows)<-h$scenario_order;rows
}
sl_w4b4_run <- function(plan,source,profile,namespace,revision,slots){
    need<-sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'BOOT_BATCH','one to 24 distinct slots required')
    sl_w4b2_plan_check(plan,source,profile,namespace,revision)
    h<-plan$identity;need(all(slots>=0L&slots<h$declared_units),'BOOT_SLOT','declared slots required')
    p<-sl_w4b1_contracts(source,profile,namespace,revision)
    ordered<-sort(slots);slots<-integer(length(ordered));for(j in seq_along(ordered))slots[[j]]<-ordered[[j]]
    units<-lapply(slots,function(k)sl_w4b3_unit_local(plan,p,k))
    rows<-sl_w4b4_rows_local(plan,p,units)
    id<-list(schema='SimLang-W4B4-snapshot-v0.1',plan_id=plan$plan_id,slots=slots,
        contribution_hashes=lapply(units,function(q)q$contribution_sha256),rows_sha256=sl_w1e4_hash(rows))
    list(schema=id$schema,snapshot_id=sl_w1e4_hash(id),identity=id,units=units,rows=rows,
        status=if(length(units)==h$declared_units)'RosterRecorded'else'RosterIncomplete',
        declared=h$declared_units,recorded=as.integer(length(units)),
        scope='bounded_registered_finite_bootstrap_represented_evaluation',scientific_mcse_authorized=FALSE,
        ideal_law_exactness=FALSE,dispatch_authorized=FALSE)
}
sl_w4b4_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w4b4_run(plan,source,profile,namespace,revision,slots)),
        'BOOT_SNAPSHOT_REPLAY','snapshot differs from registered outer and inner reconstruction')
    invisible(TRUE)
}
