# I5E: bounded single-owner serial preview ledger. No scientific admission.
# All external transitions reconstruct the state from its event history.
# Internal helpers assume a previously replayed state; not an R sandbox.
sl_5e_profile <- function()sl_profile('I5D/I5C/I5B/I5A/I4E/I4D/I4C/I4B/I4A/I3F/I3E/I3D/I3C/I3B/I3A/I2/I1/unicode')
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
      reason<-paste0('executor_error:',if(is.character(r$code)&&length(r$code)==1L&&!is.na(r$code))r$code else 'HOST_ERROR')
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
  tmp<-tempfile(pattern='.simlang-i5e-',tmpdir=dirname(path));on.exit(unlink(tmp),add=TRUE)
  saveRDS(s,tmp,version=3,compress=FALSE)
  sl_5e_need(identical(sl_5e_restore(tmp,profile),s),'CHECKPOINT_INTEGRITY','checkpoint roundtrip differs')
  sl_5e_need(!file.exists(path)&&isTRUE(file.rename(tmp,path)),'CHECKPOINT_PUBLISH','checkpoint publication failed');invisible(path)
}
