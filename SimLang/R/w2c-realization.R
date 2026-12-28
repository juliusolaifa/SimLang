# W2C2: source-reconstructed selected-unit prediction realization.
# Complete prospective slot indexing; no allocation of a subset as a new roster.
sl_w2c2_plan <- function(source,profile,namespace,revision) {
    p <- sl_w2c1_contracts(source,profile,namespace,revision)
    need <- sl_w1b_need
    ds <- sl_parse(source,profile,'module')$tree$declarations[[1L]]$body
    g <- Filter(function(x)x$tag=='generate',ds)[[1L]]$body
    m <- Filter(function(x)x$tag=='inline_method',ds)[[1L]]$body[[1L]]
    text <- rawToChar(source);Encoding(text)<-'UTF-8'
    tc <- sl_d_target_get(p$registry,p$target)
    B <- p$replication$replicates
    laws <- lapply(p$scenarios,function(s){
        env <- list();inputs <- list()
        for(n in names(s$design)){
            t <- tc$context_schema[[n]]
            o <- sl_a4_realize(t,list(s$design[[n]]$literal),'literal',paste0('factor:',n))
            need(o$status=='Available'&&identical(o$payload$items[[1L]]$relation,'exact'),'PRED_FACTOR_REALIZATION','exact represented factors required')
            env[[n]] <- sl_c_binding(t,authorized=TRUE);inputs[[n]] <- o
        }
        session <- sl_e4_start(env,inputs,profile)
        a <- sl_5c_plan(session,sl_5d_text(text,g[[1L]]$law),profile)
        b <- sl_5c_plan(session,sl_5d_text(text,g[[2L]]$law),profile)
        need(identical(a$contract,b$contract)&&identical(a$algorithm,'normal-box-muller-cos-two-uniform-r1')&&identical(a$steps_per_sample,2L)&&s$count<=50000L,'PRED_SAMPLER','matching fixed Normal samplers required')
        list(observed=a,future=b,count=s$count,scenario=s$id)
    })
    ids <- vapply(p$scenarios,function(s)s$id,character(1),USE.NAMES=FALSE)
    total <- as.integer(length(ids)*B)
    h <- list(schema='SimLang-W2C2-plan-v0.1',study=p$study,source_sha256=p$source_sha256,
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        namespace=namespace,revision=revision,scenario_order=ids,replicates=B,declared_units=total,
        config=sl_5a_config(namespace,p$replication$seed,as.integer(2L*total)),laws=laws,
        predictor_source=sl_5d_text(text,m$expression),allocation='scenario_then_replication_then_observed_future_r1')
    list(identity=h,plan_id=sl_w1e4_hash(h),status='ProspectiveCompleteRoster',registered_state_realized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w2c2_plan_check <- function(plan,source,profile,namespace,revision){
    sl_w1b_need(identical(plan,sl_w2c2_plan(source,profile,namespace,revision)),'PRED_PLAN_REPLAY','plan differs from source replay')
    invisible(TRUE)
}
# Internal evaluator only. Inputs are observed values, not the private future.
sl_w2c2_predict_local <- function(p,s,x,expression,profile){
    need <- sl_w1b_need
    need(is.double(x)&&is.null(attributes(x))&&length(x)==s$count&&all(is.finite(x)),'PRED_SAMPLE','finite represented observed vector required')
    t <- sl_c_type('Real',list(sl_c_dim(s$count)))
    env <- setNames(list(sl_c_binding(t,authorized=TRUE)),p$observed)
    inputs <- setNames(list(sl_a4_realize(t,as.list(x),'native',p$observed,s$count)),p$observed)
    session <- sl_e4_start(env,inputs,profile)
    sl_e4_evaluate(session,expression,profile,id='prediction')
}
# Internal only: called with source-reconstructed unit and plan. Retain all
# failure receipts; never turn a missing or nonfinite result into zero loss.
sl_w2c2_finish_local <- function(p,s,u,a,b,expression,profile){
    need <- sl_w1b_need
    out <- list(unit=u,observed=a,future=b,predictor=NULL,reference_bits=NULL,prediction_bits=NULL,
        error_bits=NULL,squared_error_bits=NULL,status='GeneratorUnavailable',ideal_law_exactness=FALSE,
        scientific_admission=FALSE,aggregation_authorized=FALSE,dispatch_authorized=FALSE)
    need(identical(a$start$record$request$address,u$observed_address)&&identical(b$start$record$request$address,u$future_address)&&identical(a$count,s$count)&&identical(b$count,1L),'PRED_CUSTODY','sample unit and component mismatch')
    if(a$status!='Available'||b$status!='Available')return(out)
    decode <- function(z,n){
        need(identical(z$payload$shape,list(n))&&length(z$payload$items)==n,'PRED_SAMPLE','sample shape mismatch')
        vapply(z$payload$items,function(q){
            v <- sl_a4_unhex(q$bits)
            need(identical(q$kind,'binary64')&&is.finite(v)&&identical(sl_a4_hex(v),q$bits),'PRED_SAMPLE','canonical finite sample required');v
        },numeric(1),USE.NAMES=FALSE)
    }
    x <- decode(a,s$count)
    pred <- sl_w2c2_predict_local(p,s,x,expression,profile)
    out$predictor <- pred
    if(pred$status!='Available'){out$status <- 'PredictionUnavailable';return(out)}
    need(identical(pred$outcome$type,sl_c_type('Real')),'PRED_TYPE','Real predictor required')
    v <- sl_c4_items(pred$outcome)[[1L]];y <- decode(b,1L)[[1L]]
    out$prediction_bits <- sl_a4_hex(v);out$reference_bits <- sl_a4_hex(y)
    e <- v-y; loss <- e*e
    if(!is.finite(e)||!is.finite(loss)||(loss==0&&e!=0)){
        out$status <- 'LossUnavailable';return(out)
    }
    out$error_bits <- sl_a4_hex(if(e==0)0.0 else e)
    out$squared_error_bits <- sl_a4_hex(if(loss==0)0.0 else loss)
    out$status <- 'PredictionPreviewAvailable'
    out
}
sl_w2c2_unit_local <- function(plan,p,profile,slot){
    h <- plan$identity; need <- sl_w1b_need
    slot <- sl_5a_int(slot,0L,h$declared_units-1L)
    i <- slot%/%h$replicates+1L;j <- slot%%h$replicates+1L
    s <- p$scenarios[[i]];l <- h$laws[[i]];u <- sl_w2c1_unit(p,s$id,j)
    need(identical(s$id,l$scenario)&&identical(s$count,l$count),'PRED_PLAN_ALIGN','scenario mismatch')
    draw <- function(address,law,n,k){
        rec <- sl_5a_record(sl_5a_request(address,law$contract,as.integer(2L*n)),k)
        c <- sl_5b_at(h$config,rec,0L)
        b <- sl_5b_draw_local(c,rec$request$budget)
        need(identical(b$cursor$used,rec$request$budget)&&identical(b$cursor$record,rec)&&identical(b$primitive_steps,rec$request$budget),'PRED_STEPS','fixed primitive consumption required')
        sl_5c_sample_local(c,law,n,rec$request$budget,b)
    }
    a <- draw(u$observed_address,l$observed,l$count,as.integer(2L*slot))
    b <- draw(u$future_address,l$future,1L,as.integer(2L*slot+1L))
    r <- sl_w2c2_finish_local(p,s,u,a,b,h$predictor_source,profile)
    list(schema='SimLang-W2C2-unit-preview-v0.1',plan_id=plan$plan_id,slot=slot,receipt=r,receipt_sha256=sl_w1e4_hash(r))
}
sl_w2c2_execute <- function(plan,source,profile,namespace,revision,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),'PRED_BATCH','one to 24 distinct slots required')
    sl_w2c2_plan_check(plan,source,profile,namespace,revision)
    p <- sl_w2c1_contracts(source,profile,namespace,revision)
    lapply(slots,function(slot)sl_w2c2_unit_local(plan,p,profile,slot))
}
sl_w2c2_check <- function(receipts,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(receipts,sl_w2c2_execute(plan,source,profile,namespace,revision,slots)),'PRED_UNIT_REPLAY','unit receipts differ from replay')
    invisible(TRUE)
}
