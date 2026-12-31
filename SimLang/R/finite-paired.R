# Registered W2F contract with one shared Normal primitive stream per pair.
# Scientific keys for the two component trials are retained alongside the
# pair key, rather than inferred from a common seed or matching result values.
sl_finite_pair_context_local <- function(source,namespace,revision,left,right) {
    p <- sl_installed_profile()
    contracts <- sl_w2f1_contracts(source,p,namespace,revision)
    native <- sl_w2f2_plan(source,p,namespace,revision)
    h <- native$identity
    need <- sl_w1b_need
    need(is.character(left)&&is.character(right)&&length(left)==1L&&length(right)==1L&&
        left %in% h$scenario_order&&right %in% h$scenario_order&&!identical(left,right),
        "FINITE_PAIR_SCENARIO","two distinct source scenarios required")
    i <- match(left,h$scenario_order);j <- match(right,h$scenario_order)
    a <- contracts$scenarios[[i]];b <- contracts$scenarios[[j]]
    la <- h$laws[[i]]$law;lb <- h$laws[[j]]$law
    need(h$replicates %in% 2:24&&identical(a$count,b$count)&&
        identical(la$algorithm,"normal-box-muller-cos-two-uniform-r1")&&
        identical(la$algorithm,lb$algorithm)&&identical(la$steps_per_sample,2L)&&
        identical(la$steps_per_sample,lb$steps_per_sample)&&
        !length(h$laws[[i]]$source_mean_conversions)&&!length(h$laws[[j]]$source_mean_conversions),
        "FINITE_PAIR_LAW","bounded exact-reference fixed-count Normal laws required")
    identity <- list(schema="SimLang-paired-Normal-mean-error-v1",source_sha256=h$source_sha256,
        native_plan_id=native$plan_id,study=h$study,left=a$id,right=b$id,left_target=a$truth$identity,
        right_target=b$truth$identity,left_port=a$estimate$qualifiers$port,
        right_port=b$estimate$qualifiers$port,left_law=la$contract,right_law=lb$contract,
        policy="explicit_left_anchor_shared_normal_primitives",orientation="left_minus_right",
        replicates=h$replicates,conditional_model="fixed_iid_normal_pairs_with_finite_second_moments")
    list(identity=identity,plan_id=sl_w1e4_hash(identity),native=native,contracts=contracts,
        profile=p,laws=list(la,lb),scenarios=list(a,b),indices=c(i,j))
}

sl_finite_pair_method_local <- function(plan,m,s,unit) {
    p <- plan$contracts;h <- plan$native$identity
    fit <- sl_w2f2_method_local(p,s,h,unit,m,"regular",plan$profile)
    truth <- sl_w2f2_reference_local(p,s,h)
    sl_w1b_need(identical(unit,fit$unit)&&identical(truth$role$identity,s$estimate$identity)&&
        identical(truth$status,"ExactRepresentedReference")&&
        identical(fit$estimate$status,"Available"),
        "FINITE_PAIR_OPERAND","admitted exact corresponding Normal mean operands required")
    x <- sl_m1_numeric_bits_local(fit$estimate,"FINITE_PAIR_ESTIMATE")
    t <- sl_c4_items(truth$outcome)[[1L]]
    list(unit=unit,port=s$estimate$qualifiers$port,target=s$estimate$identity,
        estimate=x,truth=t,error=x-t,observation_sha256=fit$observation_sha256)
}

sl_finite_pair_unit_local <- function(plan,j) {
    h <- plan$native$identity
    p <- plan$contracts
    j <- sl_5a_int(j,1L,h$replicates)
    a <- plan$scenarios[[1L]]
    ix <- as.integer((plan$indices[[1L]]-1L)*h$replicates+j-1L)
    address <- sl_5a_address(h$namespace,a$id,j,"data",sl_i3_path(sl_key_token(h$study),p$observed))
    la <- plan$laws[[1L]]
    rec <- sl_5a_record(sl_5a_request(address,la$contract,as.integer(2L*a$count)),ix)
    start <- sl_5b_at(h$config,rec,0L)
    block <- sl_5b_draw_local(start,rec$request$budget)
    observations <- lapply(plan$laws,function(law){
        par <- law$law$outcome$payload$parameters
        mu <- sl_c4_items(par$mean)[[1L]]
        variance <- sl_c4_items(par$variance)[[1L]]
        draws <- lapply(seq_len(a$count),function(i)
            sl_5c_normal(mu,variance,block$uniforms[[2L*i-1L]],block$uniforms[[2L*i]]))
        sl_w1b_need(all(vapply(draws,function(z)is.null(z$code),logical(1))),
            "FINITE_PAIR_NUMERICAL","represented conditional Normal transform unavailable")
        vapply(draws,function(z)z$value,numeric(1))
    })
    components <- Map(function(s,m)sl_finite_pair_method_local(plan,m,s,
        list(study=h$study,scenario=s$id,replicate=j)),plan$scenarios,observations)
    identity <- list(plan_id=plan$plan_id,pair=j,left=components[[1L]],right=components[[2L]],
        stream=rec,primitive_numerators=block$numerators)
    list(record=identity,sha256=sl_w1e4_hash(identity))
}

sl_finite_paired_normal <- function(source,namespace,revision,left,right,action,units=NULL,receipts=NULL) {
    plan <- sl_finite_pair_context_local(source,namespace,revision,left,right)
    need <- sl_w1b_need
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&
        action %in% c("plan","run","evaluate","marginal"),"FINITE_PAIR_ACTION","explicit action required")
    if(action=="plan")return(plan[c("identity","plan_id")])
    B <- plan$identity$replicates
    if(action=="run") {
        sl_c5_roster_batch(units,"FINITE_PAIR_ROSTER","distinct exact pair indices required")
        return(lapply(units,function(i)sl_finite_pair_unit_local(plan,i)))
    }
    if(action=="marginal"){
        marginals <- lapply(plan$indices,function(s){
            slots <- as.integer((s-1L)*B+seq_len(B)-1L)
            v <- lapply(sl_w2f2_execute(plan$native,source,plan$profile,namespace,revision,slots),function(q){
                r <- q$receipt
                sl_m1_numeric_bits_local(r$regular$estimate,"FINITE_PAIR_ESTIMATE")-
                    sl_c4_items(r$reference$outcome)[[1L]]
            })
            mean(unlist(v,use.names=FALSE))
        })
        return(list(identity=plan$identity,status="Available",scope="independent_marginal_rosters",
            value=marginals[[1L]]-marginals[[2L]],paired_uncertainty="Withheld"))
    }
    need(is.list(receipts)&&is.null(names(receipts)),"FINITE_PAIR_CUSTODY",
        "explicit list of source-bound pair receipts required")
    ids <- vapply(receipts,function(r)sl_5a_int(r$record$pair,1L,B),1L)
    need(!anyDuplicated(ids),"FINITE_PAIR_CUSTODY","a pair may contribute only once")
    for(k in seq_along(ids))need(identical(receipts[[k]],sl_finite_pair_unit_local(plan,ids[[k]])),
        "FINITE_PAIR_CUSTODY","pair, marginals and shared allocation must replay exactly")
    v <- lapply(c("left","right"),function(side){
        z <- rep(NA_real_,B)
        z[ids] <- vapply(receipts,function(r)r$record[[side]]$error,numeric(1))
        z
    })
    keys <- vapply(seq_len(B),function(i)sl_i3_path(plan$plan_id,"pair",as.character(i)),"")
    columns <- c("left","right")
    moments <- sl_c4_joint_moments(v,keys,keys,columns,columns,as.integer(length(ids)))
    available <- identical(moments$status,"MomentsAvailable")
    mcse <- if(available)stats::sd(v[[1L]]-v[[2L]])/sqrt(B) else NULL
    list(identity=plan$identity,plan_id=plan$plan_id,
        evidence=lapply(receipts,function(r)r$sha256),status=if(available)"Available"else"Withheld",
        reason=moments$reason,declared=B,recorded=as.integer(length(ids)),moments=moments,
        value=if(available)mean(v[[1L]]-v[[2L]])else NULL,mcse=mcse,
        uncertainty=if(available)"ConditionalRegisteredIIDPairMCSE"else"Withheld")
}
