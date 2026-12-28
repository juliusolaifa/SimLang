# Bounded full-cohort orchestration. No new executor or automatic replacement.
sl_6d_profile<-function()sl_profile('I6C/I6B/I6A/I5E/I5D/I5C/I5B/I5A/I4E/I4D/I4C/I4B/I4A/I3F/I3E/I3D/I3C/I3B/I3A/I2/I1/unicode')
sl_6d_need<-sl_6a_need
sl_6d_roster<-function(h){
  n<-length(h$scenarios)*as.double(h$replicates)
  sl_6d_need(n>=1&&n<=h$config$capacity,'FIXED_COHORT_CAPACITY','complete declared roster must fit frozen allocation capacity')
  out<-list();for(s in h$scenarios)for(r in seq_len(h$replicates))out[[length(out)+1L]]<-sl_5e_selector(s,r)
  out
}
sl_6d_start<-function(source,namespace,revision,procedure,capacity=24L,profile=sl_6d_profile()){
  sl_6c_contract(procedure)
  s<-sl_5e_start(source,namespace,revision,capacity,profile)
  q<-sl_6a_contract(s$header,profile)
  sl_6d_need(isTRUE(q$supported),'STUDY_SCOPE','qualified sample-mean study required')
  roster<-sl_6d_roster(s$header)
  sl_5e_register(s,roster,profile)
}
sl_6d_check<-function(s,profile=sl_6d_profile()){
  s<-sl_5e_check(s,profile);roster<-sl_6d_roster(s$header)
  q<-sl_6a_contract(s$header,profile)
  sl_6d_need(isTRUE(q$supported),'STUDY_SCOPE','qualified sample-mean study required')
  sl_6d_need(identical(lapply(s$units,function(u)u$selector),roster),'FIXED_ROSTER','complete canonical registration required')
  sl_6d_need(length(s$events)>0L&&identical(s$events[[1L]],sl_5e_event('register',selectors=roster))&&sum(vapply(s$events,function(e)identical(e$kind,'register'),logical(1)))==1L,'FIXED_ROSTER','exact single initial registration required')
  s
}
sl_6d_pending<-function(s,profile=sl_6d_profile()){
  s<-sl_6d_check(s,profile)
  lapply(Filter(function(u)is.null(u$accepted)&&!length(u$conflicts),s$units),function(u)u$selector)
}
# A NULL selection means the complete remaining pending roster, not new draws.
# Non-NULL selections permit bounded interruption between tasks.
sl_6d_run<-function(s,selectors=NULL,profile=sl_6d_profile()){
  s<-sl_6d_check(s,profile)
  sl_6d_need(is.null(s$active),'ACTIVE','resolve open attempt explicitly')
  if(is.null(selectors))selectors<-sl_6d_pending(s,profile)
  sl_5e_run(s,selectors,profile)
}
sl_6d_interrupt<-function(s,reason,profile=sl_6d_profile()){
  s<-sl_6d_check(s,profile);sl_6d_need(!is.null(s$active),'ACTIVE','no open attempt')
  sl_5e_interrupt(s,s$active,reason,profile)
}
sl_6d_save<-function(s,path,profile=sl_6d_profile())sl_5e_save(sl_6d_check(s,profile),path,profile)
sl_6d_restore<-function(path,profile=sl_6d_profile())sl_6d_check(sl_5e_restore(path,profile),profile)
sl_6d_result<-function(s,procedure,profile=sl_6d_profile()){
  s<-sl_6d_check(s,profile);sl_6c_contract(procedure)
  a<-sl_6a_admit(s,profile);b<-sl_6b_evaluate(a,s,profile);c<-sl_6c_evaluate(b,s,procedure,profile)
  pending<-a$counts$Pending;admitted<-a$counts$Admitted
  status<-if(pending>0L)'Incomplete'else if(admitted!=a$declared)'CompleteWithNonadmission'else 'CompleteAdmitted'
  list(schema='SimLang-I6D-study-v0.1',status=status,declared=a$declared,registered=a$registered,admitted=admitted,counts=a$counts,uncertainty=c,scope='bounded_fixed_normal_mean_serial',dispatch_authorized=FALSE)
}
sl_6d_result_check<-function(view,s,profile=sl_6d_profile()){
  z<-sl_6d_result(s,view$uncertainty$contract$id,profile)
  sl_6d_need(identical(view,z),'STUDY_RESULT_INTEGRITY','stale or changed scientific study result');z
}
