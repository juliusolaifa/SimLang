# W2C3: bounded registered represented prediction performance.
# Only locally reconstructed receipts enter admission. External snapshots
# require deterministic replay; no durable ledger or public dispatch.
sl_w2c3_admit_local <- function(q,plan,p){
    need <- sl_w1b_need;h <- plan$identity
    k <- sl_5a_int(q$slot,0L,h$declared_units-1L)
    i <- k%/%h$replicates+1L;j <- k%%h$replicates+1L
    s <- p$scenarios[[i]];u <- sl_w2c1_unit(p,s$id,j);r <- q$receipt
    need(identical(q$schema,'SimLang-W2C2-unit-preview-v0.1')&&
         identical(q$plan_id,plan$plan_id)&&identical(q$receipt_sha256,sl_w1e4_hash(r))&&
         identical(r$unit,u)&&identical(u$prediction$identity,u$truth$identity)&&
         identical(u$prediction$identity,u$reference$identity)&&
         identical(u$prediction$role,'Prediction')&&identical(u$truth$role,'Truth'),
         'PRED_ADMISSION_IDENTITY','aligned source unit and predictive roles required')
    need(identical(r$observed$start$record$request$address,u$observed_address)&&
         identical(r$future$start$record$request$address,u$future_address)&&
         identical(r$observed$start$record$slot,as.integer(2L*k))&&
         identical(r$future$start$record$slot,as.integer(2L*k+1L))&&
         identical(r$observed$count,s$count)&&identical(r$future$count,1L)&&
         identical(r$ideal_law_exactness,FALSE),'PRED_ADMISSION_CUSTODY','aligned separate streams required')
    out <- list(slot=k,identity=u$identity,port=u$prediction$qualifiers$port,
         prediction_role=u$prediction,truth_role=u$truth,reference=u$reference,
         receipt_sha256=q$receipt_sha256,status='Withheld',reason=r$status,
         squared_error_bits=NULL,scope='locally_reconstructed_represented_prediction',
         ideal_law_exactness=FALSE)
    need(r$status %in% c('GeneratorUnavailable','PredictionUnavailable','LossUnavailable','PredictionPreviewAvailable'),
         'PRED_ADMISSION_STATUS','known preview disposition required')
    if(r$status!='PredictionPreviewAvailable'){
        need(is.null(r$squared_error_bits),'PRED_ADMISSION_FAILURE','failed preview cannot carry a loss')
        return(out)
    }
    need(identical(r$observed$status,'Available')&&identical(r$future$status,'Available')&&
         identical(r$predictor$status,'Available')&&identical(r$predictor$outcome$type,sl_c_type('Real'))&&
         identical(r$future$payload$shape,list(1L))&&length(r$future$payload$items)==1L,
         'PRED_ADMISSION_OPERANDS','available scalar prediction and future realization required')
    decode <- function(bits){
        v <- sl_a4_unhex(bits)
        need(is.finite(v)&&identical(sl_a4_hex(v),bits),'PRED_ADMISSION_BITS','canonical finite operand required')
        v
    }
    v <- decode(r$prediction_bits);y <- decode(r$reference_bits)
    need(identical(r$prediction_bits,r$predictor$outcome$payload$items[[1L]]$bits)&&
         identical(r$reference_bits,r$future$payload$items[[1L]]$bits),
         'PRED_ADMISSION_OPERANDS','prediction and reference must match retained realizations')
    e <- v-y;loss <- e*e
    need(is.finite(e)&&is.finite(loss)&&!(loss==0&&e!=0)&&
         identical(r$error_bits,sl_a4_hex(if(e==0)0.0 else e))&&
         identical(r$squared_error_bits,sl_a4_hex(if(loss==0)0.0 else loss)),
         'PRED_ADMISSION_LOSS','loss must agree with represented operands')
    out$status <- 'RegisteredAdmitted';out$reason <- NULL;out$squared_error_bits <- r$squared_error_bits
    out
}
# Fixed complete cohort. The numeric input contains one location per
# declared replicate; NA means no admitted contribution, not zero.
sl_w2c3_reduce_local <- function(losses,B,recorded){
    sl_fixed_nonnegative_mean_local(losses,B,recorded,'prediction_mse','PRED_REDUCTION')
}
# Shared complete eligible cohort mean. Operation identity remains explicit.
sl_fixed_nonnegative_mean_local <- function(losses,B,recorded,operation,code){
    need <- sl_w1b_need
    need(is.integer(B)&&length(B)==1L&&!is.na(B)&&B>=1L&&
         is.integer(recorded)&&length(recorded)==1L&&!is.na(recorded)&&recorded>=0L&&recorded<=B&&
         is.double(losses)&&is.null(attributes(losses))&&length(losses)==B&&
         all(is.na(losses)|is.finite(losses)&losses>=0)&&!any(is.nan(losses))&&
         sum(!is.na(losses))<=recorded,code,'aligned nonnegative represented losses required')
    available <- as.integer(sum(!is.na(losses)))
    out <- list(operation=operation,declared=B,recorded=recorded,available=available,
         denominator=NULL,value=NULL,status='Withheld',reason=if(recorded<B)'incomplete_declared_cohort'else'incomplete_admitted_operands',
         mcse=NULL,representation='binary64_plugin_not_certified_exact')
    if(available!=B)return(out)
    # Mean of finite nonnegative contributions; no square-root transform.
    v <- mean(losses)
    if(!is.finite(v)||(v==0&&any(losses>0))){out$reason <- 'unavailable_represented_mean';return(out)}
    out$denominator <- B;out$value <- v;out$status <- 'Available';out$reason <- NULL
    out
}
sl_w2c3_run <- function(plan,source,profile,namespace,revision,slots){
    need <- sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&
         !anyNA(slots)&&!anyDuplicated(slots),'PRED_BATCH','one to 24 distinct slots required')
    sl_w2c2_plan_check(plan,source,profile,namespace,revision)
    p <- sl_w2c1_contracts(source,profile,namespace,revision);h <- plan$identity;B <- h$replicates
    need(all(slots>=0L&slots<h$declared_units),'PRED_SLOT','declared unit slots required')
    slots <- sort(slots)
    receipts <- lapply(slots,function(k)sl_w2c2_unit_local(plan,p,profile,k))
    admitted <- lapply(receipts,sl_w2c3_admit_local,plan=plan,p=p)
    rows <- list()
    for(i in seq_along(h$scenario_order)){
        sid <- h$scenario_order[[i]];s <- p$scenarios[[i]]
        values <- rep(NA_real_,B);recorded <- 0L
        for(a in admitted)if(identical(a$identity$scope$scenario,sid)){
            j <- a$slot-(i-1L)*B+1L;recorded <- recorded+1L
            need(j>=1L&&j<=B&&identical(a$identity$scope$unit,sl_i3_path('unit',as.character(j))),
                 'PRED_REDUCTION_UNIT','exact declared unit required')
            if(a$status=='RegisteredAdmitted')values[[j]] <- sl_a4_unhex(a$squared_error_bits)
        }
        row <- sl_w2c3_reduce_local(values,B,recorded)
        row$scenario <- sid;row$evaluation <- p$evaluation;row$target <- p$target
        row$prediction_port <- sl_d_port(p$registry,p$method,p$output)
        # Analytical reference is separate from represented empirical value.
        law <- h$laws[[i]]$observed$law$outcome$payload
        var <- sl_c4_items(law$parameters$variance)[[1L]]
        row$model_reference <- list(formula='variance*(1+1/n)',variance=var,n=s$count,
             value=var+var/s$count,scope='ideal_independent_normal_model_not_sampler_accuracy_claim')
        rows[[sid]] <- row
    }
    complete <- length(receipts)==h$declared_units&&all(vapply(rows,function(x)x$status=='Available',logical(1)))
    identity <- list(plan_id=plan$plan_id,slots=slots,
        receipt_hashes=lapply(receipts,function(q)q$receipt_sha256),
        admission_sha256=sl_w1e4_hash(admitted),rows_sha256=sl_w1e4_hash(rows))
    list(schema='SimLang-W2C3-bounded-snapshot-v0.1',snapshot_id=sl_w1e4_hash(identity),
        identity=identity,status=if(complete)'PerformanceAvailable'else'PerformanceIncomplete',
        declared=h$declared_units,recorded=length(receipts),receipts=receipts,admitted=admitted,rows=rows,
        scope='bounded_in_call_registered_represented_prediction_mse',
        identity_encoding='local_R_serialization_v3_not_portable',
        ideal_law_exactness=FALSE,dispatch_authorized=FALSE)
}
sl_w2c3_check <- function(candidate,plan,source,profile,namespace,revision,slots){
    sl_w1b_need(identical(candidate,sl_w2c3_run(plan,source,profile,namespace,revision,slots)),
        'PRED_SNAPSHOT_REPLAY','snapshot differs from source and stream replay')
    invisible(TRUE)
}
