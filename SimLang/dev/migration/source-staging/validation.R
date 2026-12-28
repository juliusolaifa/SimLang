# I3E: stage and purpose-specific gate over explicitly admitted evidence.
# Admission is a caller premise, not an analytical proof checker or an executor.
sl_e_bases <- c('mechanical','analytical','declared_assumption','empirical','qualified_capability')
sl_e_dimensions <- c('structure','typing_access','applicability','mathematical_assumption','evidence','execution_capability')
sl_e_requirement <- function(id,scope,contract,predicate,dimension,stage,purposes,required=TRUE,bases=list('mechanical'),dependencies=list(),guards=list(),handler=NULL) {
  id<-sl_i3_id(id);scope<-sl_i3_id(scope);contract<-sl_key_check(contract);predicate<-sl_i3_canonical(predicate)
  if(is.null(predicate))sl_e_fail('PREDICATE','explicit predicate required')
  dimension<-sl_e_choice(dimension,sl_e_dimensions,'DIMENSION');stage<-sl_e_stage(stage);purposes<-sl_e_ids(purposes);bases<-sl_e_ids(bases);dependencies<-sl_e_ids(dependencies);sl_e_seq(guards)
  if(!length(purposes)||!length(bases)||!all(unlist(bases,use.names=FALSE) %in% sl_e_bases))sl_e_fail('REQUIREMENT','purpose and admitted evidence basis required')
  if(length(guards)&&dimension %in% c('structure','typing_access'))sl_e_fail('STATIC_GUARD','static structure/type/access obligations cannot be skipped by a runtime guard')
  sl_i3_canonical(list(id=id,scope=scope,contract=contract,predicate=predicate,dimension=dimension,stage=stage,purposes=purposes,required=sl_e_flag(required),bases=bases,dependencies=dependencies,guards=guards,handler=if(is.null(handler))NULL else sl_i3_id(handler)))
}
sl_e_requirement_check <- function(r) {sl_i3_fields(r,c('id','scope','contract','predicate','dimension','stage','purposes','required','bases','dependencies','guards','handler'));do.call(sl_e_requirement,r)}
sl_e_evidence <- function(id,requirement,stage,basis,kind,status,provenance,admitted=FALSE) {
  r<-sl_e_requirement_check(requirement);kind<-sl_e_choice(kind,c('predicate','applicability'),'EVIDENCE_KIND')
  status<-sl_e_choice(status,if(kind=='predicate')c('satisfied','violated','unresolved','unsupported')else c('active','inactive','unknown'),'EVIDENCE_STATUS')
  if(kind=='applicability'&&!length(r$guards))sl_e_fail('APPLICABILITY','unconditional requirement does not accept guard evidence')
  sl_i3_canonical(list(id=sl_i3_id(id),requirement=r,stage=sl_e_stage(stage),basis=sl_e_choice(basis,sl_e_bases,'BASIS'),kind=kind,status=status,provenance=sl_i3_id(provenance),admitted=sl_e_flag(admitted)))
}
sl_e_evidence_check <- function(e) {sl_i3_fields(e,c('id','requirement','stage','basis','kind','status','provenance','admitted'));do.call(sl_e_evidence,e)}
sl_e_gate <- function(scope,purpose,stage,requirements,evidence=list(),available_dependencies=list(),handlers=list()) {
  scope<-sl_i3_id(scope);purpose<-sl_i3_id(purpose);stage<-sl_e_stage(stage);now<-match(stage,sl_e_stages);available_dependencies<-sl_e_ids(available_dependencies);handlers<-sl_e_ids(handlers)
  sl_e_seq(requirements);sl_e_seq(evidence);rs<-list();es<-list()
  for(r in requirements){r<-sl_e_requirement_check(r);if(r$scope!=scope)sl_e_fail('REQUIREMENT_SCOPE','requirement outside gate scope');if(r$id %in% names(rs))sl_e_fail('DUPLICATE_REQUIREMENT','duplicate obligation identity');rs[[r$id]]<-r}
  for(e in evidence){e<-sl_e_evidence_check(e);r<-e$requirement;if(!r$id %in% names(rs)||!identical(r,rs[[r$id]]))sl_e_fail('EVIDENCE_SCOPE','evidence does not match exact obligation');if(e$id %in% names(es))sl_e_fail('DUPLICATE_EVIDENCE','duplicate evidence identity');es[[e$id]]<-e}
  rs<-sl_i3_canonical(rs);es<-sl_i3_canonical(es)
  records<-list();block<-character();withheld<-character();deferred<-character();conditional<-FALSE;conflicts<-character()
  for(id in sort(as.character(names(rs)),method='radix')) {
    r<-rs[[id]];if(!purpose %in% unlist(r$purposes,use.names=FALSE))next
    due<-match(r$stage,sl_e_stages);all_e<-Filter(function(e)e$requirement$id==id,es)
    # Only evidence at/after the scheduled stage and available at this gate;
    # evidence bases are a set of acceptable premises, not an ordinal hierarchy.
    usable<-Filter(function(e)e$admitted&&e$basis %in% unlist(r$bases,use.names=FALSE)&&match(e$stage,sl_e_stages)>=due&&match(e$stage,sl_e_stages)<=now,all_e)
    chosen<-list();reason<-NULL;status<-'unresolved';app<-if(length(r$guards))'unknown'else'active'
    if(due>now) {
      if(!is.null(r$handler)&&r$handler %in% unlist(handlers,use.names=FALSE)){status<-'deferred';deferred<-c(deferred,id)}else reason<-'no_scheduled_handler'
    } else {
      ae<-Filter(function(e)e$kind=='applicability',usable);pe<-Filter(function(e)e$kind=='predicate',usable)
      av<-unique(vapply(ae,function(e)e$status,character(1)));pv<-unique(vapply(pe,function(e)e$status,character(1)))
      if(all(c('active','inactive') %in% av)){status<-'unresolved';reason<-'applicability_conflict';conflicts<-c(conflicts,id);chosen<-ae} else if(all(c('satisfied','violated') %in% pv)){status<-'unresolved';reason<-'predicate_conflict';conflicts<-c(conflicts,id);chosen<-pe} else {
        if(length(r$guards)){if('active' %in% av)app<-'active' else if('inactive' %in% av)app<-'inactive'}
        chosen<-Filter(function(e)e$status==app,ae)
        if(app=='inactive'){status<-'inapplicable';reason<-'supported_inactivity'} else if(app=='unknown')reason<-'unknown_applicability' else if(!all(unlist(r$dependencies,use.names=FALSE) %in% unlist(available_dependencies,use.names=FALSE)))reason<-'dependency_unavailable' else {
          status<-if('violated' %in% pv)'violated'else if('satisfied' %in% pv)'satisfied'else if('unsupported' %in% pv)'unsupported'else'unresolved'
          chosen<-c(chosen,Filter(function(e)e$status==status,pe));if(status=='unresolved')reason<-'no_conclusive_admitted_evidence'
        }
      }
    }
    cond<-any(vapply(chosen,function(e)e$basis=='declared_assumption',logical(1)))
    ok<-status %in% c('satisfied','inapplicable','deferred')
    if(!ok){withheld<-c(withheld,id);if(r$required)block<-c(block,id)}
    if(ok&&cond)conditional<-TRUE
    records[[id]]<-list(requirement=r,status=status,applicability=app,reason=reason,conditional=cond,used_evidence=as.list(sort(as.character(names(chosen)),method='radix')),retained_evidence=unname(all_e))
  }
  sl_i3_canonical(list(schema='SimLang-I3E-gate-v0.1',scope=scope,purpose=purpose,stage=stage,status=if(length(block))'blocked'else if(conditional)'conditional_pass'else'pass_relative_to_admitted_evidence',blockers=as.list(block),withheld=as.list(withheld),deferred=as.list(deferred),conflicts=as.list(conflicts),records=records,all_evidence=es,runnable=FALSE,dispatch_authorized=FALSE))
}
# Preserve I3C obligations and proposed statuses; no automatic admission, even
# for exact operands or type premises. Caller selects the stage and evidence policy.
sl_e_import_expression <- function(x,scope,contract,occurrence,stage,purposes,bases,dependencies=list(),handler=NULL) {
  if(!identical(x$schema,'SimLang-I3C-expression-v0.1')||!identical(x$runnable,FALSE))sl_e_fail('EXPRESSION_SCHEMA','I3C static candidate required')
  req<-list();candidate<-list()
  for(j in seq_along(x$obligations)){o<-x$obligations[[j]];id<-sl_i3_path(occurrence,as.character(j),o$code)
    # These are I3C deferred mathematical obligations, not the already checked
    # static type/access judgments. Preserve binder/branch guards verbatim.
    r<-sl_e_requirement(id,scope,contract,list(code=o$code,details=o$details,span=o$span,expression=x$syntax),'mathematical_assumption',stage,purposes,TRUE,bases,dependencies,o$guards,handler)
    req[[j]]<-r;candidate[[j]]<-list(requirement=id,status=o$status,basis=o$details$basis,admitted=FALSE)
  }
  sl_i3_canonical(list(schema='SimLang-I3E-expression-bridge-v0.1',requirements=req,reported_candidates=candidate,capabilities=x$capabilities,operations=x$operations,runnable=FALSE))
}
