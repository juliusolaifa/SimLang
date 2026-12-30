# W3E3: trusted local structural validation and explicit scientific replay.
# Reuse W1 publication/state machine and W2 shared bounded execution loop.
sl_w3e3_header <- function(plan){
    h<-sl_w1g3_header(plan);h$schema<-'SimLang-W3E3-ledger-v0.1'
    h$retention<-'wave3_compact_replayable_represented_evidence_r1';h
}
sl_w3e3_validate_local <- function(x,plan,slot,p){
    fields<-sl_5a_fields;dig<-sl_w1g3_digest_ok;bits<-sl_w2g2_bits_local
    ok<-function(v)sl_w1b_need(v,'W3_LEDGER_COMPACT','compact identity, schema or operands differ')
    scalar<-function(v)is.character(v)&&length(v)==1L&&!is.na(v)&&nzchar(v)
    optional<-function(v){if(!is.null(v))bits(v);invisible(TRUE)}
    optional_digest<-function(v)is.null(v)||dig(v)
    role<-function(e,r)ok(identical(e$port,r$qualifiers$port)&&identical(e$role_sha256,sl_w1e4_hash(r)))
    square<-function(a,b,d,z){
        bits(a);bits(b)
        q<-sl_w2e2_square_local(a,b)
        ok(q$status=='RegisteredAdmitted'&&identical(q$error_bits,d)&&identical(q$squared_error_bits,z))
    }
    fields(x,c('record','sha256'));z<-x$record
    fields(z,c('schema','plan_id','task_id','native_plan_id','slot','unit','capability','status','streams','evidence','native_receipt_sha256','ideal_law_exactness','scientific_admission','dispatch_authorized'))
    t<-sl_w3e1_task_local(plan,slot);h<-plan$identity;u<-t$identity;cap<-h$capability
    ok(identical(x$sha256,sl_w1e4_hash(z))&&identical(z$schema,'SimLang-W3E2-compact-receipt-v0.1')&&
        identical(z$plan_id,plan$plan_id)&&identical(z$task_id,t$task_id)&&identical(z$native_plan_id,h$native_plan_id)&&
        identical(z$slot,slot)&&identical(z$capability,cap)&&identical(z$unit,list(study=h$study,scenario=u$selector$scenario,replicate=u$selector$replicate))&&
        dig(z$native_receipt_sha256)&&identical(z$ideal_law_exactness,FALSE)&&identical(z$scientific_admission,FALSE)&&identical(z$dispatch_authorized,FALSE))
    sl_5a_seq(z$streams);ok(length(z$streams)==length(u$streams))
    for(i in seq_along(z$streams)){
        a<-z$streams[[i]];b<-u$streams[[i]]
        fields(a,c('component','visibility','slot','count','primitive_steps','status','code','sample_sha256','shape','algorithm'))
        ok(identical(a$component,b$component)&&identical(a$visibility,b$visibility)&&identical(a$slot,b$record$slot)&&
            identical(a$count,b$count)&&identical(a$primitive_steps,b$record$request$budget)&&
            identical(a$shape,b$shape)&&identical(a$algorithm,b$algorithm)&&
            a$status %in% c('Available','Unavailable')&&(is.null(a$code)||scalar(a$code))&&dig(a$sample_sha256))
    }
    generated<-all(vapply(z$streams,function(a)a$status=='Available',logical(1)))
    ok(identical(z$status=='GeneratorUnavailable',!generated))
    sc<-p$scenarios[[slot%/%h$replication$replicates+1L]];e<-z$evidence
    if(cap=='quadratic'){
        fields(e,c('kind','target_sha256','port','role_sha256','evaluation','status','reason','estimate_bits','truth_bits','error_bits','squared_error_bits','reference_sha256','minimizer'))
        role(e,sc$role);ref<-sl_w2e2_reference_local(p,sc,plan$native$identity);truth<-sl_w2g2_truth_local(ref)
        ok(e$kind=='quadratic_squared_error'&&identical(e$target_sha256,sl_w1e4_hash(sc$role$identity))&&identical(e$evaluation,p$evaluation)&&identical(e$reference_sha256,sl_w1e4_hash(ref)))
        ok(z$status %in% c('GeneratorUnavailable','EstimateUnavailable','ReferenceUnavailable','ContributionUnavailable','RegisteredAdmitted'))
        if(generated){
            m<-e$minimizer
            fields(m,c('theorem','exact_element','projected_bits','projection_relation','cardinality','proof_sha256','observation_sha256'))
            q<-m$exact_element;fields(q,c('sign','limbs','denominator','binary_exponent'))
            ok(identical(m$theorem,p$minimizer$theorem)&&identical(m$cardinality,1L)&&dig(m$proof_sha256)&&dig(m$observation_sha256)&&
                is.integer(q$sign)&&length(q$sign)==1L&&q$sign %in% c(-1L,0L,1L)&&
                is.double(q$limbs)&&is.null(attributes(q$limbs))&&length(q$limbs)==136L&&all(is.finite(q$limbs)&q$limbs>=0&q$limbs<65536&q$limbs==floor(q$limbs))&&
                identical(q$denominator,sc$count)&&identical(q$binary_exponent,-1074L)&&identical(q$sign==0L,all(q$limbs==0)))
            r<-sl_w3b2_round(q,bits(m$projected_bits))
            ok(identical(sl_a4_hex(r$value),m$projected_bits)&&identical(r$relation,m$projection_relation))
            if(z$status=='EstimateUnavailable')ok(q$sign!=0L&&r$value==0&&is.null(e$estimate_bits))
            else ok(identical(e$estimate_bits,m$projected_bits)&&(q$sign==0L||r$value!=0))
        }else ok(is.null(e$minimizer)&&is.null(e$estimate_bits))
        if(z$status=='RegisteredAdmitted'){
            ok(e$status=='Available'&&is.null(e$reason)&&identical(e$truth_bits,truth)&&!is.null(truth))
            square(e$estimate_bits,truth,e$error_bits,e$squared_error_bits)
        }else{
            ok(e$status=='Withheld'&&identical(e$reason,z$status)&&is.null(e$error_bits)&&is.null(e$squared_error_bits))
            if(z$status=='ContributionUnavailable'){
                ok(identical(e$truth_bits,truth)&&sl_w2e2_square_local(e$estimate_bits,truth)$status=='ContributionUnavailable')
            }else ok(is.null(e$truth_bits))
            if(z$status=='ReferenceUnavailable')ok(is.null(truth))
        }
    }else if(cap=='support_recovery'){
        fields(e,c('kind','target_sha256','port','role_sha256','evaluation','status','reason','truth_indices','estimate_indices','loss','selection','score_sha256','reference_sha256','observation_sha256'))
        role(e,sc$role)
        ok(e$kind=='support_loss'&&identical(e$target_sha256,sl_w1e4_hash(sc$truth$identity))&&identical(e$evaluation,p$evaluation)&&
            identical(e$truth_indices,sc$reference_indices)&&identical(e$reference_sha256,sl_w1e4_hash(sc$reference)))
        ok(z$status %in% c('Available','GeneratorUnavailable','ResponseUnavailable','ScreeningUnavailable'))
        if(z$status=='Available'){
            m<-e$selection
            fields(m,c('policy','count','selected_in_rank_order','indices','cutoff_bits','cutoff_tie_indices','tie_crosses_cutoff','ranking_scope'))
            set<-function(v)sl_w3c3_index_set(unlist(v,use.names=FALSE),sc$p)
            est<-set(e$estimate_indices);ranked<-set(m$selected_in_rank_order);ties<-set(m$cutoff_tie_indices)
            ok(e$status=='Available'&&is.null(e$reason)&&dig(e$score_sha256)&&dig(e$observation_sha256)&&
                identical(m$policy,'descending_represented_score_then_ascending_index_r1')&&identical(m$count,p$spec$selection$count)&&
                identical(m$indices,e$estimate_indices)&&identical(est,ranked)&&length(est)==m$count&&length(ties)>=1L&&
                identical(m$cutoff_tie_indices,as.list(ties))&&bits(m$cutoff_bits)>=0&&
                identical(m$ranking_scope,'represented_binary64_scores_not_exact_real_ordering'))
            k<-m$count;rank_order<-unlist(m$selected_in_rank_order,use.names=FALSE);chosen<-intersect(ties,est)
            ok(length(chosen)>=1L&&rank_order[k] %in% ties&&identical(chosen,head(ties,length(chosen)))&&
                identical(tail(rank_order,length(chosen)),chosen)&&identical(m$tie_crosses_cutoff,length(chosen)<length(ties)))
            loss<-sl_w3c3_set_loss(est,set(e$truth_indices),sc$p)
            ok(identical(e$loss,loss$loss))
        }else{
            ok(e$status=='Withheld'&&identical(e$reason,z$status)&&is.null(e$loss)&&is.null(e$selection)&&is.null(e$estimate_indices))
            if(z$status=='ScreeningUnavailable')ok(dig(e$score_sha256)&&dig(e$observation_sha256))
            else ok(is.null(e$score_sha256)&&is.null(e$observation_sha256))
        }
    }else if(cap=='regression_comparison'){
        fields(e,c('kind','target_sha256','reference_sha256','reference_status','truth_bits','observation_sha256','registry_id','evaluations','status','failure_state','left_bits','right_bits','methods'))
        ok(e$kind=='paired_regression_loss'&&identical(e$target_sha256,sl_w1e4_hash(sc$truth$identity))&&
            identical(e$reference_sha256,sl_w1e4_hash(sc$reference))&&identical(e$registry_id,h$adapter_registry_id)&&
            identical(e$evaluations,h$evaluations)&&z$status %in% c('RecordedMethodOutcomes','GeneratorUnavailable','ResponseUnavailable'))
        ready<-z$status=='RecordedMethodOutcomes'
        if(ready){
            k<-sc$reference_factor;o<-sl_a4_realize(sl_c_type('Real'),list(sc$design[[k]]$literal),'literal','source_slope_factor')
            exact<-identical(o$status,'Available')&&identical(o$payload$items[[1L]]$relation,'exact')
            ok(identical(e$reference_status,if(exact)'ExactRepresentedReference'else'ReferenceUnavailable')&&
                identical(e$truth_bits,if(exact)o$payload$items[[1L]]$bits else NULL)&&dig(e$observation_sha256))
        }else ok(is.null(e$reference_status)&&is.null(e$truth_bits)&&is.null(e$observation_sha256))
        sl_5a_seq(e$methods);ok(length(e$methods)==2L)
        for(i in 1:2){
            a<-e$methods[[i]];role(a,sc$roles[[i]])
            fields(a,c('port','role_sha256','method_status','status','reason','estimate_bits','error_bits','squared_error_bits','fit_sha256','diagnostics'))
            ok(a$method_status %in% c('Available','TerminalScientificFailure','Unresolved')&&a$status %in% c('Available','Withheld'))
            if(ready){
                ok(dig(a$fit_sha256))
                d<-a$diagnostics;fields(d,c('preflight_rank','fit_rank','converged','scale_bits','iterations','last_change_bits','warnings','error'))
                optional(d$scale_bits);optional(d$last_change_bits);sl_5a_seq(d$warnings)
                if(a$method_status=='Available'){
                    ok(d$preflight_rank==2L&&d$fit_rank==2L&&is.null(d$error)&&!length(d$warnings))
                    bits(a$estimate_bits)
                    if(i==2L)ok(identical(d$converged,TRUE)&&bits(d$scale_bits)>0&&is.integer(d$iterations)&&length(d$iterations)==1L&&d$iterations>=0L&&d$iterations<=20L)
                }else ok(is.null(a$estimate_bits))
            }else ok(a$method_status=='Unresolved'&&is.null(a$fit_sha256)&&is.null(a$diagnostics)&&is.null(a$estimate_bits))
            if(a$status=='Available'){
                ok(ready&&a$method_status=='Available'&&!is.null(e$truth_bits)&&is.null(a$reason))
                square(a$estimate_bits,e$truth_bits,a$error_bits,a$squared_error_bits)
            }else{
                ok(is.null(a$error_bits)&&is.null(a$squared_error_bits)&&scalar(a$reason))
                if(ready&&a$method_status=='Available'){
                    if(is.null(e$truth_bits))ok(a$reason=='ReferenceUnavailable')
                    else ok(a$reason=='ContributionUnavailable'&&sl_w2e2_square_local(a$estimate_bits,e$truth_bits)$status=='ContributionUnavailable')
                }else if(ready)ok(identical(a$reason,a$method_status))
                else ok(identical(a$reason,z$status))
            }
        }
        ok(identical(e$left_bits,e$methods[[1L]]$squared_error_bits)&&identical(e$right_bits,e$methods[[2L]]$squared_error_bits)&&
            identical(e$failure_state,e$methods[[2L]]$method_status)&&
            identical(e$status,if(!ready)'Withheld'else if(!is.null(e$left_bits)&&!is.null(e$right_bits))'PairedAvailable'else'PairIncomplete'))
    }else ok(FALSE)
    invisible(TRUE)
}
sl_w3e3_validator <- function(p)function(x,plan,slot)sl_w3e3_validate_local(x,plan,slot,p)
sl_w3e3_start <- function(path,plan,source,profile,namespace,revision){
    sl_w3e1_check(plan,source,profile,namespace,revision)
    sl_w1b_need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path)&&dir.exists(dirname(path))&&!file.exists(path)&&isTRUE(dir.create(path)),
        'LEDGER_PATH','new trusted checkpoint directory required')
    h<-sl_w3e3_header(plan);sl_w1g3_publish(file.path(path,'header.rds'),h);sl_w1g3_base(h)
}
sl_w3e3_scan_local <- function(path,plan,p)sl_w1g3_scan_local(path,plan,sl_w3e3_header(plan),sl_w3e3_validator(p))
sl_w3e3_restore <- function(path,plan,source,profile,namespace,revision){
    p<-sl_w3e2_context_local(plan,source,profile,namespace,revision);sl_w3e3_scan_local(path,plan,p)
}
sl_w3e3_append_local <- function(path,plan,p,s,kind,slot,attempt,detail)
    sl_w1g3_append_local(path,plan,s,kind,slot,attempt,detail,sl_w3e3_validator(p))
sl_w3e3_recover <- function(path,plan,source,profile,namespace,revision,reason){
    p<-sl_w3e2_context_local(plan,source,profile,namespace,revision);s<-sl_w3e3_scan_local(path,plan,p)
    sl_w1b_need(!is.null(s$active),'LEDGER_ACTIVE','no active attempt to interrupt')
    sl_w3e3_append_local(path,plan,p,s,'interrupt',s$active$slot,s$active$attempt,list(reason=sl_i3_id(reason)))
}
sl_w3e3_run <- function(path,plan,source,profile,namespace,revision,slots,retry=FALSE){
    sl_w2g3_slots(plan,slots)
    sl_w1b_need(is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&is.null(attributes(retry)),'LEDGER_BATCH','explicit scalar retry required')
    p<-sl_w3e2_context_local(plan,source,profile,namespace,revision);s<-sl_w3e3_scan_local(path,plan,p)
    sl_fixed_ledger_run_local(path,plan,s,slots,retry,sl_w3e3_validator(p),function(slot)sl_w3e2_core_local(plan,p,source,profile,slot))
}
sl_w3e3_audit <- function(path,plan,source,profile,namespace,revision,slots){
    sl_w2g3_slots(plan,slots);p<-sl_w3e2_context_local(plan,source,profile,namespace,revision);s<-sl_w3e3_scan_local(path,plan,p)
    sl_w1b_need(all(s$status[slots+1L]=='Recorded'),'LEDGER_AUDIT_STATUS','recorded units required')
    for(slot in slots)sl_w1b_need(identical(s$terminal[[slot+1L]],sl_w3e2_core_local(plan,p,source,profile,slot)),
        'LEDGER_SCIENTIFIC_REPLAY','compact evidence differs from deterministic task replay')
    invisible(TRUE)
}
