# W4C2: finite-look variance-sensitive Bernoulli confidence sets.
# Mathematical guarantee conditional on complete iid binary contributions.
# Exact integer grid endpoints are authoritative; doubles are display previews.
sl_w4c2_procedure <- function() sl_c4_sequence_procedure()
sl_w4c2_accept_local <- function(N,K,j) sl_c4_sequence_accept(N,K,j)
sl_w4c2_counts_local <- function(N,K) sl_c4_sequence_counts(N,K)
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
