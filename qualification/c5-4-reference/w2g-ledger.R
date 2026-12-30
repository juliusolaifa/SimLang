# W2G3: trusted local single-writer checkpoints, not an external admission API.
# Share W1G3 publication and state transitions. Structural restore does not
# recreate RNG state or authenticate the originating computation. Explicit audit
# replays selected recorded units. No concurrency, fsync or power-loss claim.
sl_w2g3_header <- function(plan){
    h<-sl_w1g3_header(plan)
    h$schema<-'SimLang-W2G3-ledger-v0.1'
    h$retention<-'wave2_compact_replayable_represented_evidence_r1'
    h
}
sl_w2g3_validate_local <- function(x,plan,slot,p){
    need<-sl_w1b_need;fields<-sl_5a_fields;digest_ok<-sl_w1g3_digest_ok
    ok<-function(v)need(v,'W2_LEDGER_COMPACT','compact identity, schema or operands differ')
    bits<-sl_w2g2_bits_local
    scalar<-function(v)is.character(v)&&length(v)==1L&&!is.na(v)&&nzchar(v)
    optional_bits<-function(v){if(!is.null(v))bits(v);invisible(TRUE)}
    interval<-function(v){if(!is.null(v)){ok(is.character(v)&&length(v)==2L);ok(bits(v[[1L]])<=bits(v[[2L]]))};invisible(TRUE)}
    membership<-function(v,b,t){
        interval(b);optional_bits(t)
        if(is.null(b)||is.null(t))ok(is.null(v)) else
            ok(identical(v,sl_w1d3_membership(b[[1L]],b[[2L]],t)))
    }
    role<-function(e,r){ok(identical(e$port,r$qualifiers$port)&&identical(e$role_sha256,sl_w1e4_hash(r)))}
    square<-function(a,b,d,z){
        v<-bits(a)-bits(b);w<-v*v
        ok(is.finite(v)&&is.finite(w)&&!(w==0&&v!=0)&&
            identical(d,sl_a4_hex(if(v==0)0.0 else v))&&identical(z,sl_a4_hex(if(w==0)0.0 else w)))
    }
    fields(x,c('record','sha256'));z<-x$record
    fields(z,c('schema','plan_id','task_id','native_plan_id','slot','unit','capability','status','streams','evidence','native_receipt_sha256','ideal_law_exactness','dispatch_authorized'))
    t<-sl_w2g1_task_local(plan,slot);h<-plan$identity;u<-t$identity;cap<-h$capability
    ok(identical(x$sha256,sl_w1e4_hash(z))&&identical(z$schema,'SimLang-W2G2-compact-receipt-v0.1')&&
        identical(z$plan_id,plan$plan_id)&&identical(z$task_id,t$task_id)&&identical(z$native_plan_id,h$native_plan_id)&&
        identical(z$slot,slot)&&identical(z$capability,cap)&&identical(z$unit,list(study=h$study,scenario=u$selector$scenario,replicate=u$selector$replicate))&&
        digest_ok(z$native_receipt_sha256)&&identical(z$ideal_law_exactness,FALSE)&&identical(z$dispatch_authorized,FALSE))
    sl_5a_seq(z$streams);ok(length(z$streams)==length(u$streams))
    for(i in seq_along(z$streams)){
        a<-z$streams[[i]];b<-u$streams[[i]]
        fields(a,c('component','visibility','slot','count','primitive_steps','status','code','sample_sha256'))
        ok(identical(a$component,b$component)&&identical(a$visibility,b$visibility)&&identical(a$slot,b$record$slot)&&
            identical(a$count,b$count)&&identical(a$primitive_steps,b$record$request$budget)&&
            a$status %in% c('Available','Unavailable')&&(is.null(a$code)||scalar(a$code))&&digest_ok(a$sample_sha256))
    }
    generated<-all(vapply(z$streams,function(a)identical(a$status,'Available'),logical(1)))
    ok(identical(z$status=='GeneratorUnavailable',!generated))
    sc<-p$scenarios[[slot%/%h$replication$replicates+1L]]
    e<-z$evidence
    if(cap=='hypothesis'){
        sc<-p$scenarios[[u$selector$scenario]]
        fields(e,c('kind','target_sha256','hypothesis_truth','decisions'))
        ok(e$kind=='test_decisions'&&identical(e$target_sha256,sl_w1e4_hash(sc$target))&&identical(e$hypothesis_truth,sc$hypothesis_truth$value))
        roles<-list();for(m in names(sc$roles))for(n in names(sc$roles[[m]]))roles[[length(roles)+1L]]<-sc$roles[[m]][[n]]
        sl_5a_seq(e$decisions);ok(length(e$decisions)==length(roles))
        for(i in seq_along(roles)){
            a<-e$decisions[[i]];fields(a,c('port','role_sha256','status','decision','statistic_bits','critical_bits'));role(a,roles[[i]])
            ok(scalar(a$status))
            if(a$status=='RegisteredAdmitted'){
                ok(generated);bits(a$statistic_bits);bits(a$critical_bits)
                ok(identical(a$decision,sl_w2b2_compare_bits(a$statistic_bits,a$critical_bits)$decision))
            }else{
                ok(is.null(a$decision)&&is.null(a$statistic_bits)&&is.null(a$critical_bits)&&identical(a$status=='GeneratorUnavailable',!generated))
            }
        }
        admitted<-vapply(e$decisions,function(a)a$status=='RegisteredAdmitted',logical(1))
        ok(z$status %in% c('RegisteredAdmitted','PartiallyWithheld','GeneratorUnavailable')&&identical(z$status=='RegisteredAdmitted',all(admitted)))
    }else if(cap=='prediction'){
        fields(e,c('kind','target_sha256','port','role_sha256','status','reason','prediction_bits','future_bits','error_bits','squared_error_bits'))
        r<-sl_w2c1_unit(p,sc$id,u$selector$replicate)$prediction
        role(e,r);ok(e$kind=='prediction_loss'&&identical(e$target_sha256,sl_w1e4_hash(r$identity)))
        if(z$status=='PredictionPreviewAvailable'){
            ok(e$status=='RegisteredAdmitted'&&is.null(e$reason))
            square(e$prediction_bits,e$future_bits,e$error_bits,e$squared_error_bits)
        }else{
            ok(z$status %in% c('GeneratorUnavailable','PredictionUnavailable','LossUnavailable')&&e$status=='Withheld'&&identical(e$reason,z$status)&&is.null(e$error_bits)&&is.null(e$squared_error_bits))
            if(z$status=='LossUnavailable'){bits(e$prediction_bits);bits(e$future_bits)}else ok(is.null(e$prediction_bits)&&is.null(e$future_bits))
        }
    }else if(cap=='composition'){
        fields(e,c('kind','target_sha256','port','role_sha256','status','reason','truth_bits','interval_bits','membership','operation_sha256'))
        r<-sc$role;role(e,r);ok(e$kind=='composed_coverage'&&identical(e$target_sha256,sl_w1e4_hash(r$identity)))
        tc<-sl_d_instance_check(p$registry,r$identity);f<-names(tc$context_schema)
        o<-sl_a4_realize(tc$carrier,list(sc$design[[f]]$literal),'literal','source_factor')
        truth<-if(identical(o$status,'Available')&&identical(o$payload$items[[1L]]$relation,'exact'))o$payload$items[[1L]]$bits else NULL
        ok(identical(e$truth_bits,truth));membership(e$membership,e$interval_bits,e$truth_bits)
        ok(is.null(e$operation_sha256)||digest_ok(e$operation_sha256))
        if(z$status=='ComposedIntervalPreviewAvailable'){
            ok(!is.null(e$interval_bits)&&digest_ok(e$operation_sha256))
            if(is.null(truth))ok(e$status=='Withheld'&&identical(e$reason,'ReferenceUnavailable'))
            else ok(e$status=='RegisteredAdmitted'&&is.null(e$reason))
        }else ok(z$status %in% c('GeneratorUnavailable','OperationUnavailable','QuantileUnavailable','IntervalUnavailable')&&e$status=='Withheld'&&identical(e$reason,z$status)&&is.null(e$interval_bits)&&is.null(e$membership))
    }else if(cap=='custom_metric'){
        fields(e,c('kind','target_sha256','port','role_sha256','template','evaluation','status','reason','estimate_bits','truth_bits','error_bits','squared_error_bits'))
        r<-sc$role;role(e,r);ok(e$kind=='metric_squared_error'&&identical(e$target_sha256,sl_w1e4_hash(r$identity))&&identical(e$template,p$metric)&&identical(e$evaluation,p$evaluation))
        ref<-sl_w2e2_reference_local(p,sc,plan$native$identity);truth<-sl_w2g2_truth_local(ref)
        if(z$status=='RegisteredAdmitted'){
            ok(e$status=='Available'&&is.null(e$reason)&&identical(e$truth_bits,truth))
            square(e$estimate_bits,e$truth_bits,e$error_bits,e$squared_error_bits)
        }else{
            ok(z$status %in% c('GeneratorUnavailable','EstimateUnavailable','ReferenceUnavailable','ContributionUnavailable')&&e$status=='Withheld'&&identical(e$reason,z$status)&&is.null(e$error_bits)&&is.null(e$squared_error_bits))
            if(z$status %in% c('GeneratorUnavailable','EstimateUnavailable'))ok(is.null(e$estimate_bits)&&is.null(e$truth_bits))
            else {bits(e$estimate_bits);ok(identical(e$truth_bits,truth))}
        }
    }else if(cap=='terminal_refusal'){
        fields(e,c('kind','target_sha256','truth_bits','state','regular','restricted'))
        ok(e$kind=='failure_memberships'&&identical(e$target_sha256,sl_w1e4_hash(sc$truth$identity))&&z$status %in% c('RecordedMethodOutcomes','GeneratorUnavailable'))
        truth<-if(generated)sl_w2g2_truth_local(sl_w2f2_reference_local(p,sc,plan$native$identity))else NULL
        ok(identical(e$truth_bits,truth))
        for(w in c('regular','restricted')){
            a<-e[[w]];fields(a,c('port','role_sha256','status','reason','interval_bits','membership','guard'));role(a,sc[[w]])
            ok(a$status %in% c('Valid','Unresolved','TerminalScientificFailure'))
            if(a$status=='Valid')ok(generated&&!is.null(a$interval_bits)&&is.null(a$reason))
            else ok(is.null(a$interval_bits)&&is.null(a$membership)&&scalar(a$reason))
            membership(a$membership,a$interval_bits,truth)
            if(w=='regular')ok(is.null(a$guard)&&a$status!='TerminalScientificFailure')
            else if(!is.null(a$guard)){
                g<-a$guard;fields(g,c('status','spread_bits','minimum_bits','candidate_interval_bits'))
                ok(identical(g$status,a$status)&&bits(g$minimum_bits)==2);interval(g$candidate_interval_bits);optional_bits(g$spread_bits)
                if(a$status!='Unresolved'){
                    ok(!is.null(g$candidate_interval_bits)&&!is.null(g$spread_bits))
                    v<-bits(g$spread_bits);ok(v>=0&&identical(a$status=='Valid',v>=2))
                    if(a$status=='Valid')ok(identical(a$interval_bits,g$candidate_interval_bits))
                    else ok(identical(a$reason,'sample_spread_below_minimum'))
                }
            }else ok(a$status=='Unresolved')
            if(!generated)ok(a$status=='Unresolved'&&identical(a$reason,'generator_unavailable')&&is.null(a$guard))
        }
        a<-e$restricted
        state<-if(a$status!='Valid')a$status else if(is.null(a$membership))'ValidReferenceUnavailable'else if(a$membership==1L)'Covered'else'Uncovered'
        ok(identical(e$state,state))
    }else ok(FALSE)
    invisible(TRUE)
}
sl_w2g3_validator <- function(p)function(x,plan,slot)sl_w2g3_validate_local(x,plan,slot,p)
sl_w2g3_start <- function(path,plan,source,profile,namespace,revision,metadata=NULL){
    sl_w2g1_check(plan,source,profile,namespace,revision,metadata)
    sl_w1b_need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path)&&dir.exists(dirname(path))&&!file.exists(path)&&isTRUE(dir.create(path)),
        'LEDGER_PATH','new trusted checkpoint directory required')
    h<-sl_w2g3_header(plan);sl_w1g3_publish(file.path(path,'header.rds'),h);sl_w1g3_base(h)
}
sl_w2g3_scan_local <- function(path,plan,p)sl_w1g3_scan_local(path,plan,sl_w2g3_header(plan),sl_w2g3_validator(p))
sl_w2g3_restore <- function(path,plan,source,profile,namespace,revision,metadata=NULL){
    p<-sl_w2g2_context_local(plan,source,profile,namespace,revision,metadata)
    sl_w2g3_scan_local(path,plan,p)
}
sl_w2g3_append_local <- function(path,plan,p,s,kind,slot,attempt,detail)
    sl_w1g3_append_local(path,plan,s,kind,slot,attempt,detail,sl_w2g3_validator(p))
sl_w2g3_recover <- function(path,plan,source,profile,namespace,revision,reason,metadata=NULL){
    p<-sl_w2g2_context_local(plan,source,profile,namespace,revision,metadata);s<-sl_w2g3_scan_local(path,plan,p)
    sl_w1b_need(!is.null(s$active),'LEDGER_ACTIVE','no active attempt to interrupt')
    sl_w2g3_append_local(path,plan,p,s,'interrupt',s$active$slot,s$active$attempt,list(reason=sl_i3_id(reason)))
}
sl_w2g3_slots <- function(plan,slots){
    sl_w1b_need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&!anyNA(slots)&&!anyDuplicated(slots),
        'LEDGER_BATCH','distinct bounded integer slots required')
    sl_w1g1_locations(plan,slots);invisible(TRUE)
}
sl_w2g3_run <- function(path,plan,source,profile,namespace,revision,slots,retry=FALSE,metadata=NULL){
    need<-sl_w1b_need;sl_w2g3_slots(plan,slots)
    need(is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&is.null(attributes(retry)),'LEDGER_BATCH','explicit scalar retry required')
    p<-sl_w2g2_context_local(plan,source,profile,namespace,revision,metadata);s<-sl_w2g3_scan_local(path,plan,p)
    sl_fixed_ledger_run_local(path,plan,s,slots,retry,sl_w2g3_validator(p),function(slot)sl_w2g2_core_local(plan,p,source,profile,slot))
}
# Shared single-writer event loop, profile-specific validation and execution.
sl_fixed_ledger_run_local <- function(path,plan,s,slots,retry,validate,execute,
                                     apply=sl_w1g3_apply_local,continue_after=function(s,slot)TRUE){
    need<-sl_w1b_need
    need(is.null(s$active)&&all(s$status[slots+1L]==if(retry)'Interrupted'else'Pending')&&all(s$attempts[slots+1L]<s$header$max_attempts),
        'LEDGER_SELECTION','resolve active attempts; no implicit retry or replacement')
    for(slot in slots){
        a<-s$attempts[slot+1L]+1L;s<-sl_w1g3_append_local(path,plan,s,'begin',slot,a,list(retry=retry),validate,apply)
        q<-tryCatch({v<-execute(slot);validate(v,plan,slot);v},error=function(e)e)
        if(inherits(q,'error')){
            reason<-if(is.character(q$code)&&length(q$code)==1L&&!is.na(q$code))q$code else 'HOST_ERROR'
            s<-sl_w1g3_append_local(path,plan,s,'interrupt',slot,a,list(reason=paste0('executor_error:',reason)),validate,apply);break
        }
        s<-sl_w1g3_append_local(path,plan,s,'finish',slot,a,q,validate,apply)
        if(!continue_after(s,slot))break
    }
    s
}
sl_w2g3_audit <- function(path,plan,source,profile,namespace,revision,slots,metadata=NULL){
    sl_w2g3_slots(plan,slots);p<-sl_w2g2_context_local(plan,source,profile,namespace,revision,metadata);s<-sl_w2g3_scan_local(path,plan,p)
    sl_w1b_need(all(s$status[slots+1L]=='Recorded'),'LEDGER_AUDIT_STATUS','recorded units required')
    for(slot in slots)sl_w1b_need(identical(s$terminal[[slot+1L]],sl_w2g2_core_local(plan,p,source,profile,slot)),
        'LEDGER_SCIENTIFIC_REPLAY','compact evidence differs from deterministic task replay')
    invisible(TRUE)
}
