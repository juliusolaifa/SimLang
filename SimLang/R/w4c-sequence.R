# W4C2: finite-look variance-sensitive Bernoulli confidence sets.
# Mathematical guarantee conditional on complete iid binary contributions.
# Exact integer grid endpoints are authoritative; doubles are display previews.
sl_w4c2_procedure <- function(){
    list(schema='SimLang-W4C2-finite-look-Bernstein-v0.1',looks=as.list(seq.int(1000L,100000L,1000L)),
        level=list(numerator=95L,denominator=100L),tail_budget=list(numerator=1L,denominator=4000L),
        exponent=9L,grid_denominator=10000L,width_goal_ticks=100L,
        inequality='N*(K/N-p)^2<=18*p*(1-p)+6*abs(K/N-p)',
        endpoint_policy='outward_adjacent_grid_points_or_domain_boundary',
        scope='simultaneous_at_100_declared_looks_per_scenario',
        assumption='complete_ordered_iid_Bernoulli_outer_contributions_same_probability',
        backend_iid_established=FALSE,scientific_admission=FALSE)
}
# N=1000*m and p=j/10000. Let d=10*K-m*j.
# Multiplication by positive denominators gives exact comparison below.
# All integer intermediates <= 10^15+10^11 < 2^53; no transcendental calls.
sl_w4c2_accept_local <- function(N,K,j){
    m<-as.double(N)/1000;d<-10*as.double(K)-m*as.double(j)
    1000*d*d <= 18*m*as.double(j)*(10000-as.double(j))+60000*abs(d)
}
sl_w4c2_counts_local <- function(N,K){
    need<-sl_w1b_need
    N<-sl_5a_int(N,1000L,100000L);K<-sl_5a_int(K,0L,N)
    need(N%%1000L==0L,'PREC_CS_LOOK','one of the exact registered looks required')
    m<-as.double(N)/1000;D<-10000L
    # Nearest grid point to K/N. Within 1/(2D), so N*distance<=5<6.
    # Hence acceptance even at boundary, including K=0 or K=N.
    mid<-as.integer(floor((20*as.double(K)+m)/(2*m)))
    accept<-function(j)sl_w4c2_accept_local(N,K,j)
    need(accept(mid),'PREC_CS_ANCHOR','accepted grid anchor required')
    # On each side of K/N the inversion inequality is a convex quadratic
    # nonpositive at K/N. The accepted grid points form one interval.
    if(accept(0L)){L<-0L;first<-0L}else{
        a<-0L;b<-mid
        while(b-a>1L){c0<-a+(b-a)%/%2L;if(accept(c0))b<-c0 else a<-c0}
        L<-a;first<-b
    }
    if(accept(D)){U<-D;last<-D}else{
        a<-mid;b<-D
        while(b-a>1L){c0<-a+(b-a)%/%2L;if(accept(c0))a<-c0 else b<-c0}
        U<-b;last<-a
    }
    need(0L<=L&&L<=first&&first<=mid&&mid<=last&&last<=U&&U<=D&&
        accept(first)&&accept(last)&&(L==first||!accept(L))&&(U==last||!accept(U)),
        'PREC_CS_BRACKET','exact accepted/rejected boundary bracket required')
    width<-U-L
    list(schema='SimLang-W4C2-grid-confidence-set-v0.1',N=N,K=K,denominator=D,
        lower_tick=L,upper_tick=U,first_accepted_tick=first,last_accepted_tick=last,anchor_tick=mid,
        width_ticks=width,width_goal_ticks=100L,attained=width<=100L,
        lower_preview=L/D,upper_preview=U/D,width_preview=width/D,
        representation='exact_rational_grid_authoritative_binary64_previews_only',
        status='ConditionalModelConfidenceSet',scientific_admission=FALSE)
}
sl_w4c2_contract <- function(source,profile,namespace,revision){
    p<-sl_w4c1_contracts(source,profile,namespace,revision);pr<-sl_w4c2_procedure()
    need<-sl_w1b_need
    need(identical(p$replication$looks,pr$looks),'PREC_CS_CONTRACT','registered finite schedule required')
    rows<-lapply(p$scenarios,function(s){
        z<-s$precision
        need(identical(z$level,sl_b_scalar('0.95')$exact)&&identical(z$width_goal,sl_b_scalar('0.01')$exact)&&
            identical(z$point_evaluation,p$evaluations[[1L]])&&identical(z$scope,'per_scenario'),
            'PREC_CS_CONTRACT','aligned source uncertainty and population required')
        list(scenario=s$id,target=z$target,port=z$port,point_evaluation=z$point_evaluation,procedure=pr,
            applicability='ConditionalOnIdealIIDCompleteOuterBinaryContributions',
            missing_prefix='withhold',cap_is_attainment=FALSE,
            stopped_mean_unbiasedness_established=FALSE,stopped_fixed_time_mcse_is_valid=FALSE,
            scientific_admission=FALSE)
    })
    id<-list(schema='SimLang-W4C2-sequence-contract-v0.1',source_sha256=p$source_sha256,
        study=p$study,namespace=namespace,revision=revision,rows=rows,
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE))
    list(identity=id,contract_id=sl_w1e4_hash(id),stopping_authorized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
# Internal conditional arithmetic only: count summaries are not external
# scientific evidence. C3 must bind them to complete ordered local prefixes.
sl_w4c2_evaluate <- function(contract,source,profile,namespace,revision,scenario,N,K){
    need<-sl_w1b_need
    need(identical(contract,sl_w4c2_contract(source,profile,namespace,revision)),
        'PREC_CS_REPLAY','source-bound sequence contract required')
    z<-Filter(function(a)identical(a$scenario,scenario),contract$identity$rows)
    need(length(z)==1L,'PREC_CS_SCENARIO','one exact registered scenario required')
    a<-sl_w4c2_counts_local(N,K)
    id<-list(contract_id=contract$contract_id,scenario=z[[1L]]$scenario,target=z[[1L]]$target,
        point_evaluation=z[[1L]]$point_evaluation,port=z[[1L]]$port,set=a)
    list(schema='SimLang-W4C2-conditional-look-v0.1',identity=id,look_id=sl_w1e4_hash(id),
        scope=z[[1L]]$procedure$scope,applicability=z[[1L]]$applicability,
        evidence='supplied_counts_not_scientifically_admitted',stopping_authorized=FALSE,scientific_admission=FALSE)
}
