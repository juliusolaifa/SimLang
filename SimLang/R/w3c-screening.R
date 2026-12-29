# W3C3: finite represented marginal scores, deterministic index selection,
# exact finite-set loss. Source-validated supplied observations only.
# Tie policy is a registered implementation convention for represented scores;
# it does not assert equality or ranking of unrounded mathematical scores.
sl_w3c3_index_set <- function(x,p){
    p<-sl_5a_int(p,1L,50000L)
    sl_w1b_need(is.integer(x)&&is.null(attributes(x))&&!anyNA(x)&&!anyDuplicated(x)&&all(x>=1L&x<=p),
        'SUPPORT_SET','plain distinct integer indices within dimension required')
    as.integer(sort(x,method='radix'))
}
sl_w3c3_top <- function(v,k){
    need<-sl_w1b_need
    need(is.double(v)&&is.null(attributes(v))&&length(v)>=1L&&length(v)<=50000L&&all(is.finite(v)&v>=0),
        'SUPPORT_SCORE','nonnegative finite represented score vector required')
    p<-as.integer(length(v));k<-sl_5a_int(k,1L,p)
    ranked<-order(-v,seq_len(p),method='radix');selected<-as.integer(ranked[seq_len(k)])
    cut<-v[selected[[k]]]
    list(policy='descending_represented_score_then_ascending_index_r1',count=k,
        selected_in_rank_order=as.list(selected),indices=as.list(sl_w3c3_index_set(selected,p)),
        cutoff_bits=sl_a4_hex(if(cut==0)0.0 else cut),
        cutoff_tie_indices=as.list(as.integer(which(v==cut))),
        tie_crosses_cutoff=k<p&&v[ranked[k+1L]]==cut,
        ranking_scope='represented_binary64_scores_not_exact_real_ordering')
}
sl_w3c3_set_loss <- function(estimate,truth,p){
    a<-sl_w3c3_index_set(estimate,p);b<-sl_w3c3_index_set(truth,p)
    fp<-as.integer(setdiff(a,b));fn<-as.integer(setdiff(b,a))
    list(estimate=as.list(a),truth=as.list(b),false_positive=as.list(fp),false_negative=as.list(fn),
        loss=as.integer(length(fp)+length(fn)),operation='symmetric_difference_cardinality',exact=TRUE)
}
# The mathematical evaluator is reused unchanged. The only numeric operands
# are observed matrix and response. No coefficients or reference enter here.
sl_w3c3_scores_local <- function(x,y,n,p,profile){
    need<-sl_w1b_need
    n<-sl_5a_int(n,1L,50000L);p<-sl_5a_int(p,1L,50000L)
    need(as.double(n)*p<=50000&&is.double(x)&&is.null(attributes(x))&&length(x)==as.double(n)*p&&all(is.finite(x))&&
        is.double(y)&&is.null(attributes(y))&&length(y)==n&&all(is.finite(y)),
        'SUPPORT_OBSERVED','finite plain row-major matrix and response of exact extent required')
    tx<-sl_c_type('Real',list(sl_c_dim(n),sl_c_dim(p)));ty<-sl_c_type('Real',list(sl_c_dim(n)))
    env<-list(x=sl_c4_binding(tx,authorized=TRUE),y=sl_c4_binding(ty,authorized=TRUE))
    store<-list(x=sl_c4_realize(tx,as.list(x),'native','screen-design',c(n,p)),
        y=sl_c4_realize(ty,as.list(y),'native','screen-response',n))
    need(all(vapply(store,function(o)o$status=='Available',logical(1))),'SUPPORT_OBSERVED','available typed inputs required')
    sl_c4_evaluate('abs(transpose(x) @ y)',profile,env,store,id='screening-score')
}
sl_w3c3_method_local <- function(p,s,u,obs,x,y,profile){
    need<-sl_w1b_need
    info<-sl_d_derive(p$policy,lapply(p$observed_tokens,function(tok)sl_d_information(p$policy,tok)))
    ac<-sl_d_access(p$policy,p$method,info)
    deny<-lapply(c(list(p$truth_token),list(p$error_token)),function(tok)sl_d_access(p$policy,p$method,sl_d_information(p$policy,tok)))
    need(ac$status=='authorized'&&!ac$oracle&&all(vapply(deny,function(a)a$status=='denied',logical(1))),
        'SUPPORT_ACCESS','observed-only method required')
    sl_d_role_check(p$registry,s$role)
    r<-sl_w3c3_scores_local(x,y,s$n,s$p,profile)
    out<-list(unit=u,role=s$role,port=s$role$qualifiers$port,access=ac,
        observation_sha256=sl_w1e4_hash(obs),score_source_sha256=sl_w1e4_hash(p$spec$selection$score),
        score=r,score_sha256=sl_w1e4_hash(r),selection=NULL,status='ScoreUnavailable',
        custody='caller_supplied_not_generator_verified',scientific_admission=FALSE)
    if(r$status!='Available')return(out)
    need(identical(r$outcome$type,sl_c_type('NonnegativeReal',list(sl_c_dim(s$p))))&&length(r$outcome$payload$items)==s$p,
        'SUPPORT_SCORE_TYPE','nonnegative score vector of declared extent required')
    v<-sl_c4_values(r$outcome)
    out$selection<-sl_w3c3_top(v,p$spec$selection$count)
    out$status<-'Available';out
}
# Evaluation-only reference and exact set loss. The source contract establishes
# which coefficients are nonzero; no numeric reference is fed into screening.
sl_w3c3_evaluation_local <- function(p,s,u,method,obs){
    need<-sl_w1b_need
    sl_d_role_check(p$registry,s$role);sl_d_role_check(p$registry,s$truth)
    need(identical(s$relation,sl_d_relation(p$registry,'support_loss',s$role,s$truth,s$reference))&&
        identical(s$reference,sl_d_reference(p$registry,s$truth$identity,'Exact','source_sparse_support','source_design'))&&
        identical(method$unit,u)&&identical(method$role,s$role)&&identical(method$port,s$role$qualifiers$port)&&
        identical(method$observation_sha256,sl_w1e4_hash(obs))&&identical(method$score_sha256,sl_w1e4_hash(method$score))&&
        identical(method$score_source_sha256,sl_w1e4_hash(p$spec$selection$score)),
        'SUPPORT_LOSS_ALIGNMENT','exact aligned source role, reference and observed operand required')
    info<-sl_d_derive(p$policy,lapply(p$observed_tokens,function(tok)sl_d_information(p$policy,tok)))
    ac<-sl_d_access(p$policy,p$method,info)
    ref_info<-sl_d_information(p$policy,p$truth_token)
    ref_access<-sl_d_access(p$policy,p$evaluation,ref_info)
    ev<-sl_d_access(p$policy,p$evaluation,sl_d_derive(p$policy,list(info,ref_info)))
    need(identical(method$access,ac)&&ac$status=='authorized'&&!ac$oracle&&ref_access$status=='authorized'&&!ref_access$oracle&&ev$status=='authorized'&&!ev$oracle,
        'SUPPORT_LOSS_ACCESS','evaluation-only reference access required')
    indices<-sl_w3c3_index_set(unlist(s$reference_indices,use.names=FALSE),s$p)
    need(identical(indices,sl_w3c3_index_set(unlist(p$spec$sparse$indices,use.names=FALSE),s$p)),
        'SUPPORT_REFERENCE','exact nonzero source indices required')
    out<-list(unit=u,evaluation=p$evaluation,target=s$truth$identity,reference=s$reference,reference_role=s$truth,
        reference_indices=as.list(indices),reference_evidence='exact_source_sparse_support',reference_access=ref_access,
        estimate_port=method$port,method_sha256=sl_w1e4_hash(method),access=ev,contribution=NULL,
        status='Withheld',reason=method$status,scientific_admission=FALSE)
    if(method$status!='Available'){
        need(is.null(method$selection)&&method$score$status!='Available','SUPPORT_METHOD_FAILURE','unavailable score cannot supply selected indices')
        return(out)
    }
    need(method$score$status=='Available'&&identical(method$selection,sl_w3c3_top(sl_c4_values(method$score$outcome),p$spec$selection$count)),
        'SUPPORT_SELECTION_ALIGNMENT','selection must agree with retained represented scores')
    out$contribution<-sl_w3c3_set_loss(unlist(method$selection$indices,use.names=FALSE),indices,s$p)
    out$status<-'Available';out$reason<-NULL;out
}
sl_w3c3_realize_local <- function(p,scenario,replicate,x,y,profile){
    need<-sl_w1b_need
    ix<-which(vapply(p$scenarios,function(s)identical(s$id,scenario),logical(1)))
    need(length(ix)==1L,'SUPPORT_SCENARIO','registered scenario required')
    s<-p$scenarios[[ix]];replicate<-sl_5a_int(replicate,1L,p$replication$replicates)
    need(is.double(x)&&is.null(attributes(x))&&length(x)==as.double(s$n)*s$p&&all(is.finite(x))&&
        is.double(y)&&is.null(attributes(y))&&length(y)==s$n&&all(is.finite(y)),
        'SUPPORT_OBSERVED','finite plain observed operands of exact extent required')
    u<-list(study=p$study,scenario=scenario,replicate=replicate)
    obs<-list(components=p$observed,shape=list(s$n,s$p),order='row-major',
        x_bits=as.list(vapply(x,sl_a4_hex,character(1),USE.NAMES=FALSE)),y_bits=as.list(vapply(y,sl_a4_hex,character(1),USE.NAMES=FALSE)),
        custody='caller_supplied_not_generator_verified')
    m<-sl_w3c3_method_local(p,s,u,obs,x,y,profile)
    e<-sl_w3c3_evaluation_local(p,s,u,m,obs)
    out<-list(schema='SimLang-W3C3-screening-v0.1',source_sha256=p$source_sha256,unit=u,observation=obs,
        method=m,method_sha256=sl_w1e4_hash(m),evaluation=e,evaluation_sha256=sl_w1e4_hash(e),
        status=e$status,scientific_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
    list(record=out,sha256=sl_w1e4_hash(out))
}
sl_w3c3_realize <- function(source,profile,namespace,revision,scenario,replicate,x,y){
    p<-sl_w3c1_contracts(source,profile,namespace,revision)
    sl_w3c3_realize_local(p,scenario,replicate,x,y,profile)
}
sl_w3c3_check <- function(candidate,source,profile,namespace,revision,scenario,replicate,x,y){
    sl_w1b_need(identical(candidate,sl_w3c3_realize(source,profile,namespace,revision,scenario,replicate,x,y)),
        'SUPPORT_SCREEN_REPLAY','screening differs from source and observation replay')
    invisible(TRUE)
}
