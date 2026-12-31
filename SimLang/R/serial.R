# I5E: bounded single-owner serial preview ledger. No scientific admission.
# All external transitions reconstruct the state from its event history.
# Internal helpers assume a previously replayed state; not an R sandbox.
sl_5e_profile <- function()sl_installed_profile()
sl_5e_need <- sl_5a_need
sl_5e_header <- function(source,namespace,revision,capacity,profile){
  source<-sl_i3_text(source);namespace<-sl_5a_id(namespace);revision<-sl_5a_id(revision)
  sl_5e_need(nchar(source,type='bytes')<=65536L,'SOURCE_SCOPE','bounded study source required')
  ir<-sl_f_elaborate(charToRaw(source),profile,namespace,revision)
  capacity<-sl_5a_int(capacity,1L,24L)
  list(source=source,namespace=namespace,revision=revision,config=sl_5a_config(namespace,ir$replication$seed,capacity),replicates=ir$replication$replicates,scenarios=lapply(ir$scenarios,function(s)s$id))
}
sl_5e_base <- function(header){
  list(schema='SimLang-I5E-ledger-v0.1',header=header,registry=sl_5a_start(header$config),units=list(),attempts=list(),active=NULL,events=list(),scientific_admission='not_established',dispatch_authorized=FALSE)
}
sl_5e_start <- function(source,namespace,revision,capacity=24L,profile=sl_5e_profile())sl_5e_base(sl_5e_header(source,namespace,revision,capacity,profile))
sl_5e_selector <- function(scenario,replicate)list(scenario=sl_5a_id(scenario),replicate=sl_5a_int(replicate,1L,2147483647L))
sl_5e_selector_check <- function(x){sl_5a_fields(x,c('scenario','replicate'));z<-do.call(sl_5e_selector,x);sl_5e_need(identical(x,z),'SELECTOR','noncanonical task selector');z}
sl_5e_select_index <- function(s,selector){
  selector<-sl_5e_selector_check(selector)
  j<-which(vapply(s$units,function(u)identical(u$selector,selector),logical(1),USE.NAMES=FALSE))
  sl_5e_need(length(j)==1L,'UNREGISTERED','exact task selector must already be registered');j[[1L]]
}
sl_5e_event <- function(kind,...){list(kind=kind,data=list(...))}
# Keep rejected candidate evidence only as bounded ordinary data, not arbitrary
# host objects. This is not a safe untrusted R deserialization interface.
sl_5e_plain <- function(x,depth=0L){
  sl_5e_need(depth<=64L,'CANDIDATE_SCOPE','record nesting exceeds profile')
  if(is.null(x))return(invisible(TRUE))
  if(is.list(x)){
    a<-attributes(x);sl_5e_need(is.null(a)||identical(names(a),'names'),'CANDIDATE_SCOPE','only plain records and lists')
    if(!is.null(names(x)))sl_5e_need(!anyNA(names(x))&&!anyDuplicated(names(x))&&all(nzchar(names(x))),'CANDIDATE_SCOPE','invalid record names')
    for(v in x)sl_5e_plain(v,depth+1L)
  }else sl_5e_need(typeof(x)%in%c('logical','integer','double','character','raw')&&(is.null(attributes(x))||identical(names(attributes(x)),'names')),'CANDIDATE_SCOPE','only plain primitive payloads')
  invisible(TRUE)
}
sl_5e_candidate <- function(receipt,task){
  sl_5e_need(is.list(receipt)&&identical(names(receipt),c('schema','task','sample','observation','method','status','scientific_admission','dispatch_authorized'))&&identical(receipt$schema,'SimLang-I5D-receipt-v0.1')&&identical(receipt$task,task),'CANDIDATE_IDENTITY','candidate must bind exact task version')
  sl_5e_need(as.double(object.size(receipt))<=8*1024^2,'CANDIDATE_SCOPE','candidate exceeds local evidence profile')
  sl_5e_plain(receipt);invisible(TRUE)
}
sl_5e_disposition <- function(r){
  if(is.null(r))return('Pending')
  if(identical(r$status,'ConditionalPreview'))return('ConditionalPreview')
  if(!identical(r$sample$status,'Available'))return('Blocked')
  z<-vapply(r$method$steps,function(x)x$status,character(1),USE.NAMES=FALSE)
  if('Diagnostic'%in%z)return('Diagnostic')
  if('Unavailable'%in%z)return('Unavailable')
  'Blocked'
}
# Apply one event to previously validated state. Rebuild and ordinary operation
# share this transition. First receipt is checked against fresh I5D execution;
# duplicates compare to immutable verified original, not tolerance chains.
sl_5e_apply <- function(s,e,profile,expected=NULL){
  sl_5a_fields(e,c('kind','data'));d<-e$data
  sl_5e_need(length(s$events)<192L,'HISTORY_SCOPE','event profile exhausted')
  if(identical(e$kind,'register')){
    sl_5a_fields(d,'selectors');sl_5a_seq(d$selectors)
    sl_5e_need(is.null(s$active),'ACTIVE','cannot extend during an active attempt')
    sl_5e_need(length(d$selectors)>0L&&length(d$selectors)<=24L,'COLLECTION_SCOPE','nonempty bounded batch required')
    for(sel in d$selectors){
      sel<-sl_5e_selector_check(sel);h<-s$header
      sl_5e_need(sel$scenario%in%unlist(h$scenarios,use.names=FALSE)&&sel$replicate<=h$replicates,'SELECTOR','outside declared cohort')
      j<-which(vapply(s$units,function(u)identical(u$selector,sel),logical(1),USE.NAMES=FALSE))
      if(length(j))next
      sl_5e_need(length(s$units)<h$config$capacity,'CAPACITY','collection capacity exhausted')
      task<-sl_5d_plan(h$source,h$namespace,h$revision,sel$scenario,sel$replicate,profile)
      a<-sl_5a_register(s$registry,list(task$request));s$registry<-a$registry
      key<-sl_5a_token(task$request$address)
      sl_5e_need(!any(vapply(s$units,function(u)identical(u$key,key),logical(1),USE.NAMES=FALSE)),'IDENTITY','distinct selectors have same address')
      s$units[[length(s$units)+1L]]<-list(selector=sel,key=key,slot=a$slots[[1L]],task=task,accepted=NULL,conflicts=list())
    }
  }else if(identical(e$kind,'begin')){
    sl_5a_fields(d,c('selector','retry'));j<-sl_5e_select_index(s,d$selector)
    sl_5e_need(is.logical(d$retry)&&length(d$retry)==1L&&!is.na(d$retry)&&is.null(attributes(d$retry)),'ATTEMPT','explicit retry flag required')
    sl_5e_need(is.null(s$active),'ACTIVE','single active serial attempt only')
    u<-s$units[[j]];sl_5e_need(!length(u$conflicts),'CONFLICT','conflicted task withheld; reconciliation outside profile')
    sl_5e_need(is.null(u$accepted)||d$retry,'TERMINAL','explicit retry required for recorded outcome')
    a<-as.integer(length(s$attempts)+1L)
    s$attempts[[a]]<-list(id=a,key=u$key,unit=j,status='Running',reason=NULL)
    s$active<-a
  }else if(identical(e$kind,'interrupt')){
    sl_5a_fields(d,c('attempt','reason'));a<-sl_5a_int(d$attempt,1L,192L)
    sl_5e_need(identical(s$active,a),'ATTEMPT','stale or inactive attempt')
    reason<-sl_5a_id(d$reason);s$attempts[[a]]$status<-'Interrupted';s$attempts[[a]]['reason']<-list(reason);s['active']<-list(NULL)
  }else if(identical(e$kind,'finish')){
    sl_5a_fields(d,c('attempt','receipt'));a<-sl_5a_int(d$attempt,1L,192L)
    sl_5e_need(identical(s$active,a),'ATTEMPT','stale or inactive attempt')
    j<-s$attempts[[a]]$unit;u<-s$units[[j]];r<-d$receipt
    sl_5e_candidate(r,u$task)
    if(is.null(u$accepted)){
      # 'expected' is internal only: a fresh result from the frozen executor.
      if(is.null(expected))expected<-sl_5d_execute(s$registry,u$task,profile)
      if(identical(expected,r)){
        u['accepted']<-list(r);status<-'RecordedPreviewReceipt';reason<-NULL
      }else{status<-'Rejected';reason<-'candidate_differs_from_replay'}
    }else if(identical(r,u$accepted)){
      status<-'Duplicate';reason<-NULL
    }else{
      # In this deterministic profile a differing candidate is not verified.
      # Preserve it in the event, retain the original, withhold projection.
      status<-'Conflict';reason<-'candidate_differs_from_immutable_receipt'
      u$conflicts[[length(u$conflicts)+1L]]<-a
    }
    s$units[[j]]<-u;s$attempts[[a]]$status<-status;s$attempts[[a]]['reason']<-list(reason);s['active']<-list(NULL)
  }else sl_5a_fail('EVENT','unsupported event')
  s$events[[length(s$events)+1L]]<-e;s
}
sl_5e_check <- function(s,profile=sl_5e_profile()){
  sl_5a_fields(s,c('schema','header','registry','units','attempts','active','events','scientific_admission','dispatch_authorized'))
  h<-s$header;sl_5a_fields(h,c('source','namespace','revision','config','replicates','scenarios'))
  hh<-sl_5e_header(h$source,h$namespace,h$revision,h$config$capacity,profile)
  sl_5e_need(identical(h,hh),'LEDGER_HEADER','study header differs from source replay')
  sl_5a_seq(s$events);sl_5e_need(length(s$events)<=192L,'HISTORY_SCOPE','too many events')
  z<-sl_5e_base(hh)
  for(e in s$events)z<-sl_5e_apply(z,e,profile)
  sl_5e_need(identical(s,z),'LEDGER_INTEGRITY','cached state differs from event replay');z
}
sl_5e_register <- function(s,selectors,profile=sl_5e_profile())sl_5e_apply(sl_5e_check(s,profile),sl_5e_event('register',selectors=selectors),profile)
sl_5e_begin <- function(s,selector,retry=FALSE,profile=sl_5e_profile())sl_5e_apply(sl_5e_check(s,profile),sl_5e_event('begin',selector=selector,retry=retry),profile)
sl_5e_interrupt <- function(s,attempt,reason,profile=sl_5e_profile())sl_5e_apply(sl_5e_check(s,profile),sl_5e_event('interrupt',attempt=attempt,reason=reason),profile)
sl_5e_submit <- function(s,attempt,receipt,profile=sl_5e_profile())sl_5e_apply(sl_5e_check(s,profile),sl_5e_event('finish',attempt=attempt,receipt=receipt),profile)
# Explicit selected collection only. No implicit full study, no automatic retry,
# no replacement draws, no attempt IDs counted as replicates. Execution error
# produces interruption, not a fabricated scientific outcome.
sl_5e_run <- function(s,selectors,profile=sl_5e_profile()){
  s<-sl_5e_check(s,profile);sl_5a_seq(selectors)
  sl_5e_need(is.null(s$active),'ACTIVE','resolve open attempt explicitly before continuation')
  sl_5e_need(length(selectors)<=24L,'COLLECTION_SCOPE','bounded selection required')
  jj<-vapply(selectors,function(x)sl_5e_select_index(s,x),integer(1),USE.NAMES=FALSE)
  sl_5e_need(!anyDuplicated(jj),'DUPLICATE_SELECTION','duplicate selected task')
  for(j in jj)sl_5e_need(is.null(s$units[[j]]$accepted)&&!length(s$units[[j]]$conflicts),'TERMINAL','selection must be pending')
  sl_5e_need(length(s$events)+2L*length(jj)<=192L,'HISTORY_SCOPE','insufficient event capacity')
  for(j in jj){
    u<-s$units[[j]];s<-sl_5e_apply(s,sl_5e_event('begin',selector=u$selector,retry=FALSE),profile)
    a<-s$active
    r<-tryCatch(sl_5d_execute(s$registry,u$task,profile),error=function(e)e)
    if(inherits(r,'error')){
      reason<-sl_c5_executor_reason(r)
      s<-sl_5e_apply(s,sl_5e_event('interrupt',attempt=a,reason=reason),profile);break
    }
    s<-sl_5e_apply(s,sl_5e_event('finish',attempt=a,receipt=r),profile,expected=r)
  }
  s
}
# Projection deliberately excludes physical attempt order/history. Conflicts
# withhold effective receipt, while audit ledger retains the original.
sl_5e_project_core <- function(s){
  rows<-lapply(s$units,function(u){conflict<-length(u$conflicts)>0L;list(selector=u$selector,key=u$key,slot=u$slot,status=if(conflict)'Conflict'else sl_5e_disposition(u$accepted),receipt=if(conflict)NULL else u$accepted)})
  labels<-c('Pending','ConditionalPreview','Unavailable','Diagnostic','Blocked','Conflict')
  counts<-setNames(lapply(labels,function(k)as.integer(sum(vapply(rows,function(r)identical(r$status,k),logical(1),USE.NAMES=FALSE)))),labels)
  list(schema='SimLang-I5E-projection-v0.1',registered=as.integer(length(rows)),counts=counts,rows=rows,scientific_admission='not_established',full_cohort_registered=length(rows)==length(s$header$scenarios)*as.double(s$header$replicates),dispatch_authorized=FALSE)
}
sl_5e_project <- function(s,profile=sl_5e_profile())sl_5e_project_core(sl_5e_check(s,profile))
# Trusted local RDS checkpoint only: no general wire or untrusted deserialization.
# Save to same-directory temp, read and replay before rename to NEW path.
# Single owner required, no fsync/crash/power-loss or cross-process guarantee.
sl_5e_restore <- function(path,profile=sl_5e_profile()){
  sl_5e_need(is.character(path)&&length(path)==1L&&!is.na(path)&&file.exists(path)&&!dir.exists(path),'CHECKPOINT','trusted local checkpoint file required')
  size<-file.info(path)$size;sl_5e_need(is.finite(size)&&size>0&&size<=64*1024^2,'CHECKPOINT_SCOPE','checkpoint size outside profile')
  s<-readRDS(path);sl_5e_check(s,profile)
}
sl_5e_save <- function(s,path,profile=sl_5e_profile()){
  s<-sl_5e_check(s,profile)
  sl_5e_need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path)&&dir.exists(dirname(path))&&!file.exists(path)&&!dir.exists(path),'CHECKPOINT_EXISTS','new checkpoint path in existing directory required')
  sl_c5_publish_new_local(path,s,'.simlang-i5e-',function(p)sl_5e_restore(p,profile),
      sl_5e_need,'CHECKPOINT_EXISTS','CHECKPOINT_INTEGRITY','CHECKPOINT_PUBLISH')
}

# C5.4 R03: trusted-local single-owner publication only. Caller provides
# schema-specific readback/replay. No overwrite, fsync, atomic durability,
# safe foreign deserialization, or concurrent writer guarantee.
sl_c5_publish_new_local <- function(path,x,prefix,readback,need,exists_code,integrity_code,publish_code){
    need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path)&&
        dir.exists(dirname(path))&&!file.exists(path),exists_code,'new checkpoint file required')
    tmp<-tempfile(prefix,tmpdir=dirname(path))
    on.exit(unlink(tmp),add=TRUE)
    saveRDS(x,tmp,version=3,compress=FALSE)
    need(identical(readback(tmp),x),integrity_code,'checkpoint readback differs')
    need(!file.exists(path)&&isTRUE(file.rename(tmp,path)),publish_code,'checkpoint publication failed')
    invisible(path)
}
# R03 event custody for existing compact W1–W4 ledgers. Keep schema and
# filename policy unchanged; validators and adaptive transition callbacks
# are internal scientific adapters. Structural restore is not replay of science.
sl_c5_event_base <- function(header) {
    n <- header$declared_units
    list(header=header,sequence=0L,tip=sl_w1e4_hash(header),
         status=rep('Pending',n),attempts=integer(n),active=NULL,
         terminal=vector('list',n),orphans=character(),
         scope='trusted_local_structural_integrity_not_scientific_replay',
         dispatch_authorized=FALSE)
}
# Replay structural state only; does not silently rerun completed science.
sl_c5_event_apply_local <- function(s,plan,event,validate=sl_w1g3_compact_check_local) {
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

sl_c5_event_digits_local <- function(header){
    d<-header[['event_digits',exact=TRUE]]
    if(is.null(d))d<-6L
    sl_w1b_need(identical(d,6L)||identical(d,8L),'LEDGER_EVENT_WIDTH','supported filename policy required')
    d
}
sl_c5_event_name_local <- function(header,sequence){
    d<-sl_c5_event_digits_local(header)
    sl_w1b_need(is.integer(sequence)&&!anyNA(sequence)&&all(sequence>=1L&sequence<10^d),
        'LEDGER_EVENT_SEQUENCE','sequence fits filename policy')
    sprintf(paste0('e-%0',d,'d.rds'),sequence)
}
sl_c5_event_scan_local <- function(path,plan,header=sl_w1g3_header(plan),validate=sl_w1g3_compact_check_local,
                              apply=sl_w1g3_apply_local,initial=sl_w1g3_base) {
    need<-sl_w1b_need
    need(dir.exists(path),'LEDGER_PATH','existing trusted checkpoint directory required')
    need(identical(sl_w1g3_read(file.path(path,'header.rds')),header),'LEDGER_HEADER','complete plan or numerical environment differs')
    files<-list.files(path,all.files=TRUE,no..=TRUE)
    d<-sl_c5_event_digits_local(header)
    events<-sort(grep(paste0('^e-[0-9]{',d,'}[.]rds$'),files,value=TRUE),method='radix')
    orphans<-grep('^[.]simlang-w1g3-',files,value=TRUE)
    need(all(files %in% c('header.rds',events,orphans))&&length(events)<=2L*header$max_attempts*header$declared_units&&
        identical(events,sl_c5_event_name_local(header,seq_along(events))),
        'LEDGER_FILES','missing or unexpected checkpoint files')
    s<-initial(header);s$orphans<-orphans
    for(f in events)s<-apply(s,plan,sl_w1g3_read(file.path(path,f)),validate)
    s
}
sl_c5_event_append_local <- function(path,plan,s,kind,slot,attempt,detail,validate=sl_w1g3_compact_check_local,apply=sl_w1g3_apply_local) {
    e<-list(sequence=s$sequence+1L,previous_sha256=s$tip,plan_id=plan$plan_id,kind=kind,slot=slot,attempt=attempt,detail=detail)
    event<-list(record=e,sha256=sl_w1e4_hash(e))
    z<-apply(s,plan,event,validate)
    sl_w1g3_publish(file.path(path,sl_c5_event_name_local(s$header,e$sequence)),event)
    z
}

sl_c5_event_start_local <- function(path,header,initial=sl_c5_event_base){
    sl_w1b_need(is.character(path)&&length(path)==1L&&!is.na(path)&&nzchar(path)&&
        dir.exists(dirname(path))&&!file.exists(path)&&isTRUE(dir.create(path)),
        'LEDGER_PATH','new trusted checkpoint directory required')
    sl_w1g3_publish(file.path(path,'header.rds'),header)
    initial(header)
}

# C5.5 R03: explicit every-100 distinct recorded-unit checkpoint policy.
# The checkpoint anchors a complete event prefix; the ledger files retain
# the actual scientific evidence. No fast snapshot restore or tail repair.
# Scope: canonical ordered fixed cohort, no adaptive or arbitrary ordering.
sl_c5_checkpoint_count_local <- function(s){
    need<-sl_w1b_need
    n<-as.integer(sum(s$status=='Recorded'))
    need(length(s$status)==s$header$declared_units&&
        identical(which(s$status=='Recorded'),seq_len(n)),
        'CHECKPOINT_PREFIX','exact ordered recorded prefix required')
    n
}
sl_c5_checkpoint_record_local <- function(s){
    n<-sl_c5_checkpoint_count_local(s)
    sl_w1b_need(n>0L&&n%%100L==0L&&is.null(s$active),'CHECKPOINT_BOUNDARY','inactive every-100 recorded-unit boundary required')
    list(schema='SimLang-C5-periodic-prefix-v0.1',policy='every_100_recorded_units_r1',
        plan_id=s$header$plan_id,header_sha256=sl_w1e4_hash(s$header),recorded=n,
        sequence=s$sequence,tip=s$tip,
        evidence_sha256=vapply(s$terminal[seq_len(n)],function(x)digest::digest(serialize(x,NULL,version=2),algo='sha256',serialize=FALSE),character(1),USE.NAMES=FALSE),
        scope='trusted_local_anchored_event_prefix_not_scientific_replay',dispatch_authorized=FALSE)
}
sl_c5_checkpoint_path_local <- function(path,n){
    n<-sl_5a_int(n,100L,1000000L)
    sl_w1b_need(n%%100L==0L,'CHECKPOINT_BOUNDARY','registered checkpoint count required')
    file.path(path,sprintf('checkpoint-%06d.rds',n))
}
sl_c5_checkpoint_seal_local <- function(path,s){
    q<-sl_c5_checkpoint_record_local(s);f<-sl_c5_checkpoint_path_local(path,q$recorded)
    sl_c5_publish_new_local(f,q,'.simlang-periodic-',sl_w1g3_read,sl_w1b_need,
        'CHECKPOINT_EXISTS','CHECKPOINT_INTEGRITY','CHECKPOINT_PUBLISH')
    list(recorded=q$recorded,sha256=digest::digest(file=f,algo='sha256',serialize=FALSE))
}
sl_c5_checkpoint_verify_local <- function(path,s,anchor){
    q<-sl_c5_checkpoint_record_local(s)
    sl_5a_fields(anchor,c('recorded','sha256'))
    sl_w1b_need(identical(anchor$recorded,q$recorded)&&sl_w1g3_digest_ok(anchor$sha256),
        'CHECKPOINT_ANCHOR','independently retained exact boundary anchor required')
    f<-sl_c5_checkpoint_path_local(path,q$recorded);n<-file.info(f)$size
    sl_w1b_need(length(n)==1L&&!is.na(n)&&n>0&&n<=1024^2&&!dir.exists(f),'CHECKPOINT_FILE','bounded trusted local checkpoint required')
    bytes<-readBin(f,'raw',n=as.integer(n)+1L)
    sl_w1b_need(length(bytes)==n&&identical(digest::digest(bytes,algo='sha256',serialize=FALSE),anchor$sha256),
        'CHECKPOINT_DIGEST','checkpoint bytes differ from retained anchor')
    sl_w1b_need(identical(readRDS(f),q),'CHECKPOINT_PREFIX','event prefix differs from anchored checkpoint')
    invisible(TRUE)
}

# C5.9 R03: named immutable trusted-local snapshot files. An independent
# byte anchor is required on read. No mutable catalog, foreign import,
# authenticity, concurrency or power-loss guarantee.
sl_c5_seal_path_local <- function(store,label){
    sl_w1b_need(is.character(store)&&length(store)==1L&&!is.na(store)&&dir.exists(store)&&
        is.character(label)&&is.null(attributes(label))&&length(label)==1L&&!is.na(label)&&
        grepl('^[A-Za-z0-9][A-Za-z0-9_-]{0,63}$',label),
        'SEAL_LABEL','existing trusted store and bounded simple snapshot label required')
    file.path(store,paste0(label,'.rds'))
}
sl_c5_seal_bytes_local <- function(path,limit=64*1024^2){
    n<-file.info(path)$size
    sl_w1b_need(length(n)==1L&&!is.na(n)&&n>0&&n<=limit&&!dir.exists(path),
        'SEAL_FILE','bounded retained trusted file required')
    b<-readBin(path,'raw',n=as.integer(n)+1L)
    sl_w1b_need(length(b)==n,'SEAL_FILE','complete retained file required')
    b
}
sl_c5_seal_decode_local <- function(b){
    con<-rawConnection(b,'rb');on.exit(close(con),add=TRUE)
    readRDS(con)
}
sl_c5_seal_write_local <- function(store,label,x,validate){
    f<-sl_c5_seal_path_local(store,label)
    sl_c5_publish_new_local(f,x,'.simlang-seal-',function(p){
        b<-sl_c5_seal_bytes_local(p);q<-sl_c5_seal_decode_local(b);validate(q);q
    },sl_w1b_need,'SEAL_EXISTS','SEAL_ROUNDTRIP','SEAL_PUBLISH')
    list(label=label,sha256=digest::digest(file=f,algo='sha256',serialize=FALSE),snapshot_id=x$identity$snapshot_id)
}
sl_c5_seal_anchor_local <- function(anchor){
    sl_5a_fields(anchor,c('label','sha256','snapshot_id'))
    sl_w1b_need(sl_w1g3_digest_ok(anchor$sha256)&&sl_w1g3_digest_ok(anchor$snapshot_id),
        'SEAL_ANCHOR','independent producer byte and snapshot anchors required')
}
sl_c5_seal_unpack_local <- function(b,anchor,validate){
    sl_c5_seal_anchor_local(anchor)
    sl_w1b_need(identical(digest::digest(b,algo='sha256',serialize=FALSE),anchor$sha256),
        'SEAL_DIGEST','retained bytes differ from producer anchor')
    x<-sl_c5_seal_decode_local(b);validate(x)
    sl_w1b_need(identical(x$identity$snapshot_id,anchor$snapshot_id)&&identical(x$identity$label,anchor$label),
        'SEAL_IDENTITY','retained label and snapshot identity differ')
    x
}
sl_c5_seal_read_local <- function(store,anchor,validate){
    sl_c5_seal_anchor_local(anchor)
    b<-sl_c5_seal_bytes_local(sl_c5_seal_path_local(store,anchor$label))
    sl_c5_seal_unpack_local(b,anchor,validate)
}
# Retain exact event bytes, not merely their digests. Bounded profile
# refuses active attempts and orphan files rather than discarding them.
sl_c5_seal_event_bytes_local <- function(path,s){
    sl_w1b_need(is.null(s$active)&&length(s$orphans)==0L&&s$sequence<=2048L,
        'SEAL_SCOPE','inactive orphan-free prefix of at most 2048 events required')
    names0<-c('header.rds',sl_c5_event_name_local(s$header,seq_len(s$sequence)))
    sl_w1b_need(identical(sort(list.files(path,all.files=TRUE,no..=TRUE)),sort(names0)),
        'SEAL_FILES','complete exact ledger file inventory required')
    size<-file.info(file.path(path,names0))$size
    sl_w1b_need(all(is.finite(size)&size>0&size<=1024^2)&&sum(size)<=32*1024^2,
        'SEAL_SCOPE','bounded retained event bytes required')
    setNames(lapply(names0,function(n)sl_c5_seal_bytes_local(file.path(path,n),1024^2)),names0)
}
sl_c5_seal_event_restore_local <- function(files,header,plan,validate,apply,initial){
    sl_w1b_need(is.list(files)&&length(files)>=1L&&length(files)<=2049L&&
        identical(names(files),c('header.rds',sl_c5_event_name_local(header,seq_len(length(files)-1L))))&&
        all(vapply(files,function(b)is.raw(b)&&length(b)>0L&&length(b)<=1024^2,logical(1)))&&
        sum(lengths(files))<=32*1024^2,'SEAL_FILES','exact complete ordered event bytes required')
    sl_w1b_need(identical(sl_c5_seal_decode_local(files[[1L]]),header),'SEAL_HEADER','exact reconstructed header required')
    s<-initial(header)
    for(b in files[-1L])s<-apply(s,plan,sl_c5_seal_decode_local(b),validate)
    sl_w1b_need(is.null(s$active),'SEAL_SCOPE','inactive sealed prefix required')
    s
}
