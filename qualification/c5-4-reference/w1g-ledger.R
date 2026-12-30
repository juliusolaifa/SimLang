# W1G3: single-writer trusted local checkpoint ledger. No external submission.
# RDS is NOT an untrusted wire format. Hash chain detects inconsistent records,
# not adversarial rehashing, complete tail deletion, or authenticity.
# Same-directory rename to a new name; no fsync, concurrent writer or power-loss guarantee.
sl_w1g3_digest_ok <- function(x) is.character(x)&&length(x)==1L&&!is.na(x)&&grepl('^[0-9a-f]{64}$',x)
sl_w1g3_header <- function(plan) list(schema='SimLang-W1G3-ledger-v0.1',
    plan_id=plan$plan_id,declared_units=plan$identity$declared_units,
    numerical_environment=list(R=R.version.string,platform=R.version$platform,arch=R.version$arch),
    retention='compact_replayable_represented_evidence_r1',max_attempts=8L,
    custody='trusted_local_single_writer',dispatch_authorized=FALSE)
sl_w1g3_read <- function(path) {
    size <- file.info(path)$size
    sl_w1b_need(length(size)==1L&&!is.na(size)&&size>0&&size<=1024^2&&!dir.exists(path),
                'LEDGER_FILE','bounded local checkpoint file required')
    readRDS(path)
}
sl_w1g3_publish <- function(path,x) {
    need <- sl_w1b_need
    need(dir.exists(dirname(path))&&!file.exists(path),'LEDGER_EXISTS','new checkpoint file required')
    tmp <- tempfile('.simlang-w1g3-',tmpdir=dirname(path))
    on.exit(unlink(tmp),add=TRUE)
    saveRDS(x,tmp,version=3,compress=FALSE)
    need(identical(sl_w1g3_read(tmp),x),'LEDGER_ROUNDTRIP','checkpoint readback differs')
    need(!file.exists(path)&&isTRUE(file.rename(tmp,path)),'LEDGER_PUBLISH','checkpoint publication failed')
    invisible(path)
}
# Internal compact projection of a fresh locally reconstructed W1G2 receipt.
# Retain the full receipt digest, not its large interpreter sessions.
sl_w1g3_compact_local <- function(q) {
    need <- sl_w1b_need
    r <- q$receipt
    need(identical(q$schema,'SimLang-W1G2-task-receipt-v0.1')&&
         identical(q$receipt_sha256,sl_w1e4_hash(r))&&
         identical(q$selector,r$task$selector)&&
         identical(q$slot,r$sample$start$record$slot),
         'LEDGER_RECEIPT','aligned locally realized receipt required')
    truth <- NULL; rows <- list()
    if(!is.null(r$fixture)&&identical(r$fixture$reference$status,'FixtureExactReference'))
        truth <- r$fixture$reference$outcome$payload$items[[1L]]$bits
    if(!is.null(r$rows))for(m in names(r$rows))for(n in names(r$rows[[m]])) {
        a <- r$rows[[m]][[n]]; v <- r$methods$methods[[m]]$outputs[[n]]
        need(identical(a$port,v$port)&&identical(a$role,v$role)&&identical(a$unit,r$unit),
             'LEDGER_PORT','aligned scientific output required')
        est <- NULL; interval <- NULL
        if(identical(a$status,'RegisteredAdmitted')) {
            need(!is.null(truth),'LEDGER_REFERENCE','exact represented reference required')
            x <- v$result$outcome$payload
            if(identical(a$role$role,'Estimate'))est <- x$items[[1L]]$bits else {
                need(identical(a$role$role,'ConfidenceSet'),'LEDGER_ROLE','unsupported output role')
                interval <- c(x$lower_bits,x$upper_bits)
                need(identical(a$membership,sl_w1d3_membership(interval[1L],interval[2L],truth)),
                     'LEDGER_MEMBERSHIP','represented membership differs')
            }
        }
        rows[[length(rows)+1L]] <- list(method=m,output=n,port=a$port,role=a$role$role,
            role_sha256=sl_w1e4_hash(a$role),status=a$status,estimate_bits=est,
            interval_bits=interval,membership=a$membership)
    }
    list(schema='SimLang-W1G3-compact-receipt-v0.1',plan_id=q$plan_id,slot=q$slot,
         selector=q$selector,status=r$status,truth_bits=truth,rows=rows,
         receipt_sha256=q$receipt_sha256,sample_sha256=sl_w1e4_hash(r$sample),
         ideal_law_exactness=FALSE)
}
sl_w1g3_compact_check_local <- function(x,plan,slot) {
    need <- sl_w1b_need
    sl_5a_fields(x,c('schema','plan_id','slot','selector','status','truth_bits','rows',
                      'receipt_sha256','sample_sha256','ideal_law_exactness'))
    l <- sl_w1g1_locations(plan,slot)
    selector <- sl_5e_selector(plan$identity$scenario_order[[l$scenario_index]],l$replication)
    need(identical(x$schema,'SimLang-W1G3-compact-receipt-v0.1')&&
         identical(x$plan_id,plan$plan_id)&&identical(x$slot,slot)&&identical(x$selector,selector)&&
         x$status %in% c('RegisteredAdmitted','PartiallyWithheld','GeneratorUnavailable')&&
         sl_w1g3_digest_ok(x$receipt_sha256)&&sl_w1g3_digest_ok(x$sample_sha256)&&
         identical(x$ideal_law_exactness,FALSE),'LEDGER_COMPACT','invalid compact identity')
    bits <- function(z) {
        need(is.character(z)&&length(z)==1L&&!is.na(z),'LEDGER_BITS','canonical scalar bits required')
        v <- sl_a4_unhex(z)
        need(is.finite(v)&&identical(sl_a4_hex(v),z),'LEDGER_BITS','finite canonical bits required')
    }
    if(!is.null(x$truth_bits))bits(x$truth_bits)
    sl_5a_seq(x$rows)
    tokens <- character()
    for(a in x$rows) {
        sl_5a_fields(a,c('method','output','port','role','role_sha256','status','estimate_bits','interval_bits','membership'))
        need(a$role %in% c('Estimate','ConfidenceSet')&&sl_w1g3_digest_ok(a$role_sha256)&&
             is.character(a$status)&&length(a$status)==1L&&!is.na(a$status)&&nzchar(a$status),
             'LEDGER_OUTPUT','invalid output record')
        tokens <- c(tokens,sl_i3_path(sl_i3_id(a$method),sl_i3_id(a$output)))
        if(identical(a$status,'RegisteredAdmitted')) {
            need(!is.null(x$truth_bits),'LEDGER_REFERENCE','admitted row requires truth')
            if(identical(a$role,'Estimate')) {
                bits(a$estimate_bits)
                need(is.null(a$interval_bits)&&is.null(a$membership),'LEDGER_OUTPUT','estimate cannot carry membership')
            } else {
                need(is.null(a$estimate_bits)&&is.character(a$interval_bits)&&length(a$interval_bits)==2L,
                     'LEDGER_OUTPUT','interval endpoints required')
                bits(a$interval_bits[1L]);bits(a$interval_bits[2L])
                need(identical(a$membership,sl_w1d3_membership(a$interval_bits[1L],a$interval_bits[2L],x$truth_bits)),
                     'LEDGER_MEMBERSHIP','membership inconsistent with retained operands')
            }
        } else need(is.null(a$estimate_bits)&&is.null(a$interval_bits)&&is.null(a$membership),
                    'LEDGER_WITHHELD','unadmitted row must retain no admitted numerical operand')
    }
    need(!anyDuplicated(tokens),'LEDGER_OUTPUT','duplicate output identity')
    admitted <- vapply(x$rows,function(a)identical(a$status,'RegisteredAdmitted'),logical(1))
    need(if(x$status=='GeneratorUnavailable')!length(x$rows)&&is.null(x$truth_bits)
         else length(x$rows)>0L&&identical(x$status=='RegisteredAdmitted',all(admitted)),
         'LEDGER_STATUS','receipt disposition inconsistent with rows')
    invisible(TRUE)
}
sl_w1g3_base <- function(header) {
    n <- header$declared_units
    list(header=header,sequence=0L,tip=sl_w1e4_hash(header),
         status=rep('Pending',n),attempts=integer(n),active=NULL,
         terminal=vector('list',n),orphans=character(),
         scope='trusted_local_structural_integrity_not_scientific_replay',
         dispatch_authorized=FALSE)
}
# Replay structural state only; does not silently rerun completed science.
sl_w1g3_apply_local <- function(s,plan,event,validate=sl_w1g3_compact_check_local) {
    need <- sl_w1b_need
    sl_5a_fields(event,c('record','sha256')); e <- event$record
    sl_5a_fields(e,c('sequence','previous_sha256','plan_id','kind','slot','attempt','detail'))
    need(identical(event$sha256,sl_w1e4_hash(e))&&identical(e$sequence,s$sequence+1L)&&
         identical(e$previous_sha256,s$tip)&&identical(e$plan_id,plan$plan_id),
         'LEDGER_CHAIN','checkpoint chain or plan identity differs')
    sl_w1b_need(is.integer(e$slot)&&length(e$slot)==1L&&!is.na(e$slot)&&e$slot>=0L&&e$slot<s$header$declared_units,
                'LEDGER_SLOT','declared slot required')
    i <- e$slot+1L
    need(is.integer(e$attempt)&&length(e$attempt)==1L&&!is.na(e$attempt)&&
         e$attempt>=1L&&e$attempt<=s$header$max_attempts,'LEDGER_ATTEMPT','bounded attempt required')
    a <- list(slot=e$slot,attempt=e$attempt)
    if(identical(e$kind,'begin')) {
        need(is.null(s$active)&&s$status[i] %in% c('Pending','Interrupted')&&
             identical(e$attempt,s$attempts[i]+1L)&&
             identical(e$detail,list(retry=s$status[i]=='Interrupted')),
             'LEDGER_BEGIN','pending unit or explicit interrupted retry required')
        s$status[i] <- 'Running'; s$attempts[i] <- e$attempt; s$active <- a
    } else {
        need(identical(s$active,a)&&identical(s$status[i],'Running'),'LEDGER_ACTIVE','exact active attempt required')
        if(identical(e$kind,'interrupt')) {
            sl_5a_fields(e$detail,'reason');sl_i3_id(e$detail$reason)
            s$status[i] <- 'Interrupted'
        } else if(identical(e$kind,'finish')) {
            validate(e$detail,plan,e$slot)
            need(is.null(s$terminal[[i]]),'LEDGER_TERMINAL','immutable terminal receipt required')
            s$terminal[i] <- list(e$detail); s$status[i] <- 'Recorded'
        } else need(FALSE,'LEDGER_EVENT','unknown event')
        s['active'] <- list(NULL)
    }
    s$sequence <- e$sequence; s$tip <- event$sha256
    s
}
# Old headers retain six digits; larger rosters bind a new filename policy.
sl_w1g3_event_digits_local <- function(header){
    d<-header[['event_digits',exact=TRUE]]
    if(is.null(d))d<-6L
    sl_w1b_need(identical(d,6L)||identical(d,8L),'LEDGER_EVENT_WIDTH','supported filename policy required')
    d
}
sl_w1g3_event_name_local <- function(header,sequence){
    d<-sl_w1g3_event_digits_local(header)
    sl_w1b_need(is.integer(sequence)&&!anyNA(sequence)&&all(sequence>=1L&sequence<10^d),
        'LEDGER_EVENT_SEQUENCE','sequence fits filename policy')
    sprintf(paste0('e-%0',d,'d.rds'),sequence)
}
sl_w1g3_scan_local <- function(path,plan,header=sl_w1g3_header(plan),validate=sl_w1g3_compact_check_local,
                              apply=sl_w1g3_apply_local,initial=sl_w1g3_base) {
    need<-sl_w1b_need
    need(dir.exists(path),'LEDGER_PATH','existing trusted checkpoint directory required')
    need(identical(sl_w1g3_read(file.path(path,'header.rds')),header),'LEDGER_HEADER','complete plan or numerical environment differs')
    files<-list.files(path,all.files=TRUE,no..=TRUE)
    d<-sl_w1g3_event_digits_local(header)
    events<-sort(grep(paste0('^e-[0-9]{',d,'}[.]rds$'),files,value=TRUE),method='radix')
    orphans<-grep('^[.]simlang-w1g3-',files,value=TRUE)
    need(all(files %in% c('header.rds',events,orphans))&&length(events)<=2L*header$max_attempts*header$declared_units&&
        identical(events,sl_w1g3_event_name_local(header,seq_along(events))),
        'LEDGER_FILES','missing or unexpected checkpoint files')
    s<-initial(header);s$orphans<-orphans
    for(f in events)s<-apply(s,plan,sl_w1g3_read(file.path(path,f)),validate)
    s
}
sl_w1g3_append_local <- function(path,plan,s,kind,slot,attempt,detail,validate=sl_w1g3_compact_check_local,apply=sl_w1g3_apply_local) {
    e<-list(sequence=s$sequence+1L,previous_sha256=s$tip,plan_id=plan$plan_id,kind=kind,slot=slot,attempt=attempt,detail=detail)
    event<-list(record=e,sha256=sl_w1e4_hash(e))
    z<-apply(s,plan,event,validate)
    sl_w1g3_publish(file.path(path,sl_w1g3_event_name_local(s$header,e$sequence)),event)
    z
}
sl_w1g3_start <- function(path,plan,source,profile,namespace,revision,metadata) {
    sl_w1g1_check(plan,source,profile,namespace,revision,metadata)
    sl_w1b_need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path)&&
                dir.exists(dirname(path))&&!file.exists(path)&&isTRUE(dir.create(path)),
                'LEDGER_PATH','new trusted checkpoint directory required')
    h <- sl_w1g3_header(plan);sl_w1g3_publish(file.path(path,'header.rds'),h)
    sl_w1g3_base(h)
}
sl_w1g3_restore <- function(path,plan,source,profile,namespace,revision,metadata) {
    sl_w1g1_check(plan,source,profile,namespace,revision,metadata)
    sl_w1g3_scan_local(path,plan)
}
sl_w1g3_recover <- function(path,plan,source,profile,namespace,revision,metadata,reason) {
    s <- sl_w1g3_restore(path,plan,source,profile,namespace,revision,metadata)
    sl_w1b_need(!is.null(s$active),'LEDGER_ACTIVE','no active attempt to interrupt')
    sl_w1g3_append_local(path,plan,s,'interrupt',s$active$slot,s$active$attempt,list(reason=sl_i3_id(reason)))
}
# All selected slots preflighted before new events. No implicit retry or replacement.
# Locally generated compact evidence is written once; errors interrupt, not impute.
sl_w1g3_run <- function(path,plan,source,profile,namespace,revision,metadata,slots,retry=FALSE) {
    need <- sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&
         !anyNA(slots)&&!anyDuplicated(slots)&&is.logical(retry)&&length(retry)==1L&&!is.na(retry),
         'LEDGER_BATCH','explicit distinct bounded slots and retry flag required')
    s <- sl_w1g3_restore(path,plan,source,profile,namespace,revision,metadata)
    sl_w1g1_locations(plan,slots)
    need(is.null(s$active)&&all(s$status[slots+1L]==if(retry)'Interrupted'else'Pending')&&
         all(s$attempts[slots+1L]<s$header$max_attempts),
         'LEDGER_SELECTION','resolve open attempts; no implicit retry or recorded-unit rerun')
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    for(slot in slots) {
        attempt <- s$attempts[slot+1L]+1L
        s <- sl_w1g3_append_local(path,plan,s,'begin',slot,attempt,list(retry=retry))
        result <- tryCatch(sl_w1g3_compact_local(sl_w1g2_core_local(plan,p,source,profile,slot)),
                           error=function(e)e)
        if(inherits(result,'error')) {
            reason <- if(is.character(result$code)&&length(result$code)==1L&&!is.na(result$code))result$code else 'HOST_ERROR'
            s <- sl_w1g3_append_local(path,plan,s,'interrupt',slot,attempt,list(reason=paste0('executor_error:',reason)))
            break
        }
        s <- sl_w1g3_append_local(path,plan,s,'finish',slot,attempt,result)
    }
    s
}
# Independent exact scientific replay for explicit selected recorded units.
# Ordinary restore is deliberately not this expensive operation.
sl_w1g3_audit <- function(path,plan,source,profile,namespace,revision,metadata,slots) {
    need <- sl_w1b_need
    need(is.integer(slots)&&is.null(attributes(slots))&&length(slots)>=1L&&length(slots)<=24L&&
         !anyNA(slots)&&!anyDuplicated(slots),'LEDGER_AUDIT_SCOPE','bounded distinct audit slots required')
    s <- sl_w1g3_restore(path,plan,source,profile,namespace,revision,metadata)
    sl_w1g1_locations(plan,slots)
    need(all(s$status[slots+1L]=='Recorded'),'LEDGER_AUDIT_STATUS','recorded units required')
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    for(slot in slots)need(identical(s$terminal[[slot+1L]],
        sl_w1g3_compact_local(sl_w1g2_core_local(plan,p,source,profile,slot))),
        'LEDGER_SCIENTIFIC_REPLAY','compact evidence differs from independent task replay')
    invisible(TRUE)
}
